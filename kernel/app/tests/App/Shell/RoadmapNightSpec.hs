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
 )
import App.Testlib.ItemDrafts (agentNotes, lowerTop)
import App.Testlib.Night
import App.Testlib.World
import Control.Monad (void, (<=<))
import Data.Foldable (for_, traverse_)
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
    RoadmapEvent (PrSeen),
    Seen (SeenUnmerged),
 )
import Facts.Roadmap.Testlib.Fixtures (draft, itemId, lower)
import Run.Event (Envelope (..), Event (OfNote))
import Shared.Stored.Id (runIdText)
import Shared.Stored.Reply (Reply (Chose))
import Shared.Stored.StepArtifact (Branch (..))
import Shared.Testlib.Doubles.Github (Entry (..), Pull (..), Tracker (..))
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
data Step = Add | Take | On | Start | Answer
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
        chiefs <- logged world
        let mode = [line.seq | line@Envelope {event = OfNote (Instructed _ _)} <- chiefs]
        answers <- answersIn world asker
        [(reply, proof.foundIn) | (reply, ByProof proof) <- answers]
            `shouldBe` map ((Chose "A",) . InstructedLine) mode
        mode `shouldSatisfy` ((== 1) . length)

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
        session <- Text.unpack <$> sessionOf world lower
        qid <-
            bySession world session lowerTop $
                askedQId world ["--kind", "Design", "which", "store?"]
        succeeds world ("answer" : byMode qid)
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
