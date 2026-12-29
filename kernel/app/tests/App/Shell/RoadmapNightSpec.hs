{- | A whole night of roadmap mode as one story: each step runs the real
commands on the world the step before it left, so what one writes the next must
be able to use. The night is played once, and each example reads a copy of the
world as its step left it.

The items: @lower@, @upper@ on it, @ship@ which deploys, @after-ship@ once that is live.
-}
module App.Shell.RoadmapNightSpec (spec) where

import App.Testlib.ChiefWorld (
    answersIn,
    byMode,
    switchedOff,
    switchedOn,
    watchedAWhile,
 )
import App.Testlib.ItemDrafts (
    agentNotes,
    blockedBy,
    lowerBranch,
    lowerHead,
    lowerTop,
    newerHead,
 )
import App.Testlib.Night
import App.Testlib.World hiding (Merged)
import Control.Monad (void, (<=<))
import Data.Aeson (Value (Null))
import Data.Foldable (for_, traverse_)
import Data.Functor ((<&>))
import Data.IORef (IORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Notes.Api (NoteEvent (Instructed))
import Facts.Questions.Api (
    Decider (ByProof),
    Proof (foundIn),
    ProofSource (InstructedLine),
 )
import Facts.Roadmap.Api (
    ItemId,
    Obstacle (NotApproved),
    RoadmapEvent (PrSeen),
    Seen (Merged, SeenUnmerged),
    UnmergedPr (CanMerge),
 )
import Facts.Roadmap.Testlib.Fixtures (draft, itemId, lower, upper)
import Numeric.Natural (Natural)
import Processes.Chief.Api (OpenFacts (..), Stage (UpForMerge))
import Processes.Chief.Effects.Sessions (SessionState (Dead, Idle))
import Processes.Chief.Logic.Pull (Opinion (..))
import Processes.Chief.Testlib.PullGen (approvable, approval)
import Run.Event (Envelope (..), Event (OfNote))
import Shared.Stored.Id (runIdText)
import Shared.Stored.Reply (Reply (Chose))
import Shared.Stored.StepArtifact (Branch (..), Sha (..), shaText)
import Shared.Stored.Words (tshow)
import Shared.Testlib.Doubles.Github (
    Entry (..),
    Pull (..),
    Tracker (..),
    isWithin,
 )
import Test.Hspec (
    Spec,
    SpecWith,
    beforeAll,
    describe,
    it,
    shouldBe,
    shouldContain,
    shouldReturn,
    shouldSatisfy,
 )

-- | The night's steps, in order. A new one takes an arm in 'play', one in 'readyAfter' and its example.
data Step
    = Add
    | Take
    | On
    | Start
    | Answer
    | Stack
    | Merge
    | Handover
    | Deploy
    | Off
    deriving stock (Bounded, Enum, Eq, Show)

spec :: Spec
spec = describe "a night of roadmap mode, played once" $ beforeAll (played play [minBound ..]) $ do
    after Add "two architects' runs hold the items each added, and chief's none" $ \world -> do
        for_
            [(architectOne, ["lower", "upper"]), (architectTwo, ["ship", "after-ship"])]
            $ \((session, top), items) ->
                (itemsIn <$> bySession world session top (called world ["roadmap"]))
                    `shouldReturn` items
        (itemsIn <$> called world ["roadmap"]) `shouldReturn` []

    after Take "chief's one list has the items of both, each with its draft PR" $ \world -> do
        (itemsIn <$> called world ["roadmap"])
            `shouldReturn` ["lower", "upper", "ship", "after-ship"]
        tracker <- trackerNow world
        [ (branch, pull.draft)
          | APullRequest pull <- Map.elems tracker.entries
          , let Branch branch = pull.head
          ]
            `shouldBe` [ ("roadmap-lower", True)
                       , ("epic-upper", True)
                       , ("roadmap-ship", True)
                       , ("roadmap-after-ship", True)
                       ]

    after On "chief's next step reads the guide of the mode" $ \world -> do
        next <- called world ["next"]
        next `shouldContain` ["  mode: autonomous", "    read references/autonomous.md"]

    after Start "each ready item has an agent at work in a run of its own" $ \world -> do
        listed <- called world ["roadmap"]
        filter (Text.isSuffixOf ": building") listed
            `shouldBe` ["lower: building", "ship: building"]

    after Answer "the asker's run holds chief's answer, on the line of the mode" $ \world -> do
        asker <- agentNotes <$> sessionOf world lower
        mode <- instructionsIn world
        answers <- answersIn world asker
        [(reply, proof.foundIn) | (reply, ByProof proof) <- answers]
            `shouldBe` map ((Chose "A",) . InstructedLine) mode
        mode `shouldSatisfy` ((== 1) . length)

    after Stack "upper's agent works on the branch of lower, not merged yet" $ \world -> do
        listed <- called world ["roadmap"]
        filter (Text.isSuffixOf ": building") listed
            `shouldBe` ["upper: building", "ship: building"]
        tip <- tipOf world upperEpic
        tracker <- trackerNow world
        isWithin lowerHead tip tracker `shouldBe` True

    after Merge "each merge is an act of chief, with its item and the mode" $ \world ->
        mergesListed world
            `shouldReturn` [ [shaText upperWhole, "upper", "autonomous mode"]
                           , [shaText newerHead, "lower", "autonomous mode"]
                           ]

    it "Handover: a fresh chief is told the mode, its guide and the same roadmap" $ \night -> do
        old <- worldAfter Merge night
        fresh <- worldAfter Handover night
        next <- called fresh ["next"]
        next `shouldContain` ["  mode: autonomous", "    read references/autonomous.md"]
        listed <- called old ["roadmap"]
        called fresh ["roadmap"] `shouldReturn` listed

    after Deploy "ship is live, merged by the fresh chief" $ \world -> do
        listed <- called world ["roadmap"]
        listed `shouldContain` ["ship: merged", "  it is live"]
        (take 1 <$> mergesListed world)
            `shouldReturn` [[shaText shipHead, "ship", "autonomous mode"]]

    after Off "the question chief answered at night is the user's again" $ \world -> do
        next <- called world ["next"]
        next `shouldSatisfy` all (not . Text.isInfixOf "autonomous")
        session <- sessionOf world (itemId "after-ship")
        qid <- asksWhichStore world session (topOf "roadmap-after-ship")

        refused <- state world ("answer" : byMode qid)
        unanswered <- answersIn world (agentNotes session)
        watched <- watchedAWhile world

        refused `complainsOf` "no second-opinion agent has handed back on it"
        unanswered `shouldBe` []
        Text.unlines watched.out `shouldSay` "which store?"
        succeeds world ["answer", qid <> " B", "--said", "B"]
        (map fst <$> answersIn world (agentNotes session)) `shouldReturn` [Chose "B"]

    it "an approved lower merges first, and upper builds on it once it is left open" $ \night -> do
        world <- worldAfter Answer night
        itemFinished world lower lowerTop (readiedWith world (pullUrl 1))
        gained world lowerBranch lowerHead
        pullStands world 1 (approvedAt lowerHead)
        sees world lower lowerHead (SeenUnmerged CanMerge)
        next <- called world ["next"]
        readyItems world `shouldReturn` []
        Text.unlines next `shouldSay` "merge first: lower"

        succeeds
            world
            ["chief", "roadmap", "leave-open", "lower", "the user looks first"]

        readyItems world `shouldReturn` upperOnBranch
        modeSwitched world
        readyItems world `shouldReturn` upperOnBranch

    describe
        "the mode switched the other way leaves the same roadmap and the same ready items"
        $ for_ [minBound ..]
        $ \step ->
            after step "" $ \world -> do
                items <- readyItems world
                listed <- called world ["roadmap"]

                modeSwitched world

                items `shouldBe` readyAfter step
                readyItems world `shouldReturn` items
                called world ["roadmap"] `shouldReturn` listed

-- | What chief and the agents do in this step.
play :: Step -> IORef World -> IO ()
play step world = case step of
    Add -> do
        architect
            architectOne
            [("lower", "engineer", []), ("upper", "10x-engineer", ["--after", "lower"])]
        architect
            architectTwo
            [ ("ship", "engineer", ["--until", "live"])
            , ("after-ship", "engineer", ["--after", "ship"])
            ]
    Take -> do
        for_ [architectOne, architectTwo] $ \(session, _) -> do
            run <- runOfArchitect session
            succeeds world ["roadmap", "take", run]
        traverse_ (itemDrafted world) ["lower", "upper", "ship", "after-ship"]
    On -> void (switchedOn world)
    Start -> do
        traverse_ (itemStarted world ["--flow", "engineer"]) ["lower", "ship"]
        for_ ["lower", "ship"] $ \item ->
            watchedUntil world $ \case
                PrSeen seen _ _ (SeenUnmerged now) -> (seen, now) == (itemId item, draft)
                _ -> False
    Answer -> do
        session <- sessionOf world lower
        qid <- asksWhichStore world session lowerTop
        succeeds world ("answer" : byMode qid)
    Stack -> do
        itemFinished world lower lowerTop (readiedWith world (pullUrl 1))
        gained world lowerBranch lowerHead
        pullStands world 1 (UpForMerge approvable {opinions = []})
        sees world lower lowerHead (blockedBy NotApproved)
        readyItems world `shouldReturn` upperOnBranch
        itemStarted world ["--flow", "10x"] "upper"
    Merge -> do
        draftHead <- tipOf world upperEpic
        -- A 10x flow has no @ready@ step, so its lead goes to its last one.
        itemFinished world upper (topOf "epic-upper") $
            succeeds world ["override", "gaps", "the", "epic", "is", "merged"]
        gained world upperEpic upperHead
        -- The user approved upper's plan, its empty draft, and lower after one more fix.
        pullStands world 2 (approvedAt draftHead)
        gained world lowerBranch newerHead
        pullStands world 1 (approvedAt newerHead)
        sees world lower newerHead (SeenUnmerged CanMerge)

        early <- chiefMerges world 2 [] upperOnMain
        early `complainsOf` "it merges after lower, not merged yet"
        shouldSucceedCleanly =<< chiefMerges world 1 [] lowerOnMain
        sees world lower newerHead Merged
        behind <- chiefMerges world 2 [] upperOnMain
        behind `complainsOf` "its branch lacks the final head of lower"

        tookIn world upperEpic newerHead upperWhole
        unjudged <- chiefMerges world 2 [] upperOnMain
        unjudged `complainsOf` "its head changed since the approval"
        let judged = ["--judged", shaText upperWhole, "it does what the plan says"]
        shouldSucceedCleanly =<< chiefMerges world 2 judged upperOnMain
        sees world upper upperWhole Merged
    Handover -> do
        succeeds world ["record", "instructed", "goal", "play the night"]
        chief <- runOf world
        succeeds world userHandover
        sessionIs world "s1" Dead
        exported world "STATE_SESSION" "chief-2"
        takenOverBy world "chief-2" Null chief
        sessionIs world "chief-2" Idle
    Deploy -> do
        let ship = itemId "ship"
        itemFinished world ship (topOf "roadmap-ship") (readiedWith world (pullUrl 3))
        gained world (Branch "roadmap-ship") shipHead
        pullStands world 3 (approvedAt shipHead)
        sees world ship shipHead (SeenUnmerged CanMerge)
        shouldSucceedCleanly =<< chiefMerges world 3 [] shipOnMain
        sees world ship shipHead Merged
        readyItems world `shouldReturn` []

        succeeds world ["chief", "roadmap", "deploy", "ship", "requested"]
        -- The mode's line is the first: the goal came at the handover.
        orders <- instructionsIn world
        for_ (take 1 orders) $ \mode ->
            succeeds world $
                ["chief", "admin", "--order", tshow mode]
                    <> ["/deploy web. Roadmap deploy of ship."]
        readyItems world `shouldReturn` []
        succeeds world ["chief", "roadmap", "deploy", "ship", "live"]
    Off -> do
        switchedOff world
        itemStarted world ["--flow", "engineer"] "after-ship"
  where
    architect (session, top) items = do
        addWorktree world top
        bySession world session top $ do
            run <-
                startedIn world ["--flow", "architect", "--notes", Text.pack (notesOf session)]
            brief <- briefStored world top (notesOf session) run
            for_ items $ \(item, role, needs) ->
                succeeds world (replacing "--role" role (adding item brief) <> needs)
    runOfArchitect session =
        loggedIn world (notesOf session) >>= \case
            line : _ -> pure (runIdText line.run)
            [] -> fail (session <> " opened no run")
    notesOf = agentNotes . Text.pack

-- | The items ready once this step is done, each with what its start builds on.
readyAfter :: Step -> [(Text, Text)]
readyAfter = \case
    Add -> []
    Take -> [("lower", "on main"), ("ship", "on main")]
    On -> [("lower", "on main"), ("ship", "on main")]
    Start -> []
    Answer -> []
    Stack -> []
    Merge -> []
    Handover -> []
    Deploy -> [("after-ship", "on main")]
    Off -> []

-- | Upper is ready on the open branch of the item it needs.
upperOnBranch :: [(Text, Text)]
upperOnBranch = [("upper", "on the branches of lower")]

-- | Chief's watch saw the item's PR so, at this head.
sees :: IORef World -> ItemId -> Sha -> Seen -> IO ()
sees world item at' now = watchedUntil world $ \case
    PrSeen seen _ sha how -> (seen, sha, how) == (item, at', now)
    _ -> False

-- | The agent of this session, in this worktree, asks the night's one question: its id.
asksWhichStore :: IORef World -> Text -> FilePath -> IO Text
asksWhichStore world session top =
    bySession world (Text.unpack session) top $
        askedQId world ["--kind", "Design", "which", "store?"]

-- | The numbers of chief's lines with the user's instructions, the mode's first.
instructionsIn :: IORef World -> IO [Natural]
instructionsIn world =
    logged world <&> \lines' ->
        [line.seq | line@Envelope {event = OfNote (Instructed _ _)} <- lines']

-- | Up for merge with nothing in the way, the user's approval on this commit.
approvedAt :: Sha -> Stage
approvedAt sha = UpForMerge approvable {opinions = [approval {commit = Just sha}]}

tipOf :: IORef World -> Branch -> IO Sha
tipOf world branch =
    maybe (fail "no such branch") pure . lookup branch . (.refs)
        =<< trackerNow world

-- | The head, the item and the decider of each merge among chief's acts, the last merge first.
mergesListed :: IORef World -> IO [[Text]]
mergesListed world = do
    listed <- called world ["chief", "acts"]
    pure [drop 3 cells | cells@("merged" : _) <- map (Text.splitOn "\t") listed]

-- | Where a start places the worktree of this branch.
topOf :: FilePath -> FilePath
topOf = ("/work/.claude/worktrees/chief-" <>)

upperEpic :: Branch
upperEpic = Branch "epic-upper"

-- | What the agents pushed; 'upperWhole' has the last of lower in it.
upperHead, upperWhole, shipHead :: Sha
upperHead = Sha (Text.replicate 40 "6")
upperWhole = Sha (Text.replicate 40 "7")
shipHead = Sha (Text.replicate 40 "8")

-- | The commits the merges make on @main@.
lowerOnMain, upperOnMain, shipOnMain :: Sha
lowerOnMain = Sha (Text.replicate 40 "a")
upperOnMain = Sha (Text.replicate 40 "c")
shipOnMain = Sha (Text.replicate 40 "d")

-- | An example on a copy of the world this step left.
after :: Step -> String -> (IORef World -> IO ()) -> SpecWith (Night Step)
after step says example =
    it (show step <> (if null says then "" else ": " <> says)) $
        example <=< worldAfter step

-- | The autonomous mode on where it was off, and off where it was on.
modeSwitched :: IORef World -> IO ()
modeSwitched world = do
    next <- called world ["next"]
    if "  mode: autonomous" `elem` next
        then switchedOff world
        else void (switchedOn world)

-- | An architect's session and its worktree.
architectOne, architectTwo :: (String, FilePath)
architectOne = ("architect-1", "/architect-1")
architectTwo = ("architect-2", "/architect-2")

-- | The items of a listing, in its order: each starts a line that is not indented.
itemsIn :: [Text] -> [Text]
itemsIn listed =
    [ item
    | line <- listed
    , not (" " `Text.isPrefixOf` line)
    , (item, rest) <- [Text.breakOn ":" line]
    , not (Text.null rest)
    ]
