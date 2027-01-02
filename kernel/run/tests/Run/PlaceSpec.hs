-- | Where a run may work: at most one live run per worktree, whatever starts, takes over, moves or ends.
module Run.PlaceSpec (spec) where

import Control.Monad (when)
import Data.Bifunctor (first)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Text qualified as Text
import Engine.Run.Stored.Child (Stop (..), StopCause (Gave), StopReason (..))
import Engine.Run.Stored.Principal (Link (..), Parent (..), Principal (..))
import Engine.Testlib.ChildGen (genPrincipal)
import Hedgehog (
    Gen,
    PropertyT,
    annotateShow,
    assert,
    cover,
    discard,
    failure,
    forAll,
    (===),
 )
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Run.Lifecycle (Standing (..))
import Run.Place
import Run.Testlib.SessionGen qualified as SessionGen
import Shared.Stored.Artifact (AbsPath, absPathText)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Testlib.IdGen (genRunId)
import Shared.Testlib.PathGen (genAbsPath)
import Shared.Testlib.Spelled (absolutePath, runId)
import Shared.Testlib.TaskGen (genShape)
import System.FilePath (takeDirectory, takeFileName, (</>))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)
import Text.Printf (printf)

spec :: Spec
spec = describe "Run.Place" $ do
    describe "relocate" $ do
        it "keeps a live run at the worktree it is at" $
            relocate r1 RunActive w1 w1 [Held r1 "/n1"] `shouldBe` Stays
        it "moves a live run to a worktree no live run holds" $
            relocate r1 RunActive w1 w2 [] `shouldBe` Moves
        it "refuses a worktree another live run holds, naming it" $
            relocate r1 RunActive w1 w2 [Held r2 "/n2"]
                `shouldBe` Refused (HeldBy (Held r2 "/n2"))
        it "refuses a stopped run, naming it and its stop, wherever it goes" $
            [relocate r1 (RunStopped stop) w1 top [] | top <- [w1, w2]]
                `shouldBe` replicate 2 (Refused (Stopped r1 stop))
        it "refuses a finished run, wherever it goes" $
            [relocate r1 RunFinished w1 top [] | top <- [w1, w2]]
                `shouldBe` replicate 2 (Refused Finished)
    describe "heldBy" $
        it "names another live run, never the run itself" $
            (heldBy r1 [Held r1 "/n1"], heldBy r2 [Held r1 "/n1"])
                `shouldBe` (Nothing, Just (Held r1 "/n1"))
    describe "place" $ do
        it "starts any run at a worktree no live run holds" . hedgehog $ do
            principal <- forAll genPrincipal
            place principal Nothing === Here
        it "gives a parent's child its own worktree where the parent holds this one"
            . hedgehog
            $ do
                (parent, shape, plan) <-
                    forAll ((,,) <$> genParent <*> genShape <*> Gen.enumBounded)
                place (ByRole parent shape plan) (Just (Held parent.run "/n")) === Own
        it "gives a caller's child its own worktree, whoever holds this one" . hedgehog $ do
            (shape, held) <- forAll ((,) <$> genShape <*> genHeld)
            place (ByCaller shape) (Just held) === Own
        it "refuses a parent's child where another run holds the worktree, naming it"
            . hedgehog
            $ do
                (parent, shape, plan) <-
                    forAll ((,,) <$> genParent <*> genShape <*> Gen.enumBounded)
                held <- forAll (Gen.filter ((/= parent.run) . (.run)) genHeld)
                place (ByRole parent shape plan) (Just held) === Refuse held
        it "refuses the user's run where a live run holds the worktree, naming it"
            . hedgehog
            $ do
                (shape, held) <- forAll ((,) <$> genShape <*> genHeld)
                place (ByUser shape) (Just held) === Refuse held
    describe "childWorktree" $ do
        it "puts a minted id's worktree in the state home's worktrees" $
            childWorktree (StateHome (absolutePath "/home/u/.local/state/state")) r1
                `shouldBe` Just (absolutePath "/home/u/.local/state/state/worktrees/00000001")
        it "places none for an id that would leave the worktrees dir" $
            map (childWorktree home . runId) ["..", ".", "a/b"]
                `shouldBe` [Nothing, Nothing, Nothing]
        it "keeps each run's worktree in the state home's worktrees, its own name"
            . hedgehog
            $ do
                (at, run) <- forAll ((,) <$> genAbsPath <*> genRunId)
                for_ (childWorktree (StateHome at) run) $ \path -> do
                    takeDirectory (absPathText path) === absPathText at </> "worktrees"
                    takeFileName (absPathText path) === Text.unpack (runIdText run)
        it "gives distinct runs distinct worktrees" . hedgehog $ do
            (a, b) <- forAll ((,) <$> genRunId <*> genRunId)
            when (a /= b) $
                case (childWorktree home a, childWorktree home b) of
                    (Just pa, Just pb) -> assert (pa /= pb)
                    _ -> pure ()
    describe "ownWorktreeGoes" $ do
        it "keeps a live run's worktree, whatever its lead did" $
            map (`ownWorktreeGoes` RunActive) [minBound .. maxBound]
                `shouldBe` [False, False, False]
        it
            "keeps an over run's worktree while its lead works on, to hand back from there"
            $ map (ownWorktreeGoes LeadWorks) [RunFinished, RunStopped stop]
                `shouldBe` [False, False]
        it "removes an over run's worktree once its lead hands back or ends" $
            [ ownWorktreeGoes lead standing
            | lead <- [LeadHandsBack, LeadEnded]
            , standing <- [RunFinished, RunStopped stop]
            ]
                `shouldBe` [True, True, True, True]
    describe "relayWorktreeGoes" $ do
        it "keeps a live run's relay worktree, removes an over run's" $
            map relayWorktreeGoes [RunActive, RunFinished, RunStopped stop]
                `shouldBe` [False, True, True]
        it "removes the relay worktree exactly when the run works in no worktree"
            . hedgehog
            $ do
                standing <- forAll SessionGen.genStanding
                relayWorktreeGoes standing === isJust (ended r1 standing)
        it
            "removes the relay worktree no later than the run's own, whatever its lead did"
            . hedgehog
            $ do
                (lead, standing) <- forAll ((,) <$> Gen.enumBounded <*> SessionGen.genStanding)
                when (ownWorktreeGoes lead standing) $ assert (relayWorktreeGoes standing)
    describe "successorDir" $ do
        it "moves a run out of a bridge only, to another worktree of its repo"
            . hedgehog
            $ do
                (run, to) <- forAll ((,) <$> genRunWorktree <*> genRunWorktree)
                let sameRepo = maybe True ((== to.common) . Just) run.common
                leavesBridge (RunWorktree bridge run.common) to
                    === (to.at /= bridge && sameRepo)
                leavesBridge (RunWorktree repoTop run.common) to === False
        it "tells a repo's main checkout from its other worktrees" $
            map (isMainCheckout . (`RunWorktree` Just repoCommon)) [repoTop, bridge]
                `shouldBe` [True, False]
        it "starts a 10x run's successor in the relay worktree of the bridge's repo" $
            successorDir r1 tenX (Moved bridge) (Just (Repo repoTop repoCommon))
                `shouldBe` AtRelay repoTop (absolutePath "/r/.claude/worktrees/relay-00000001")
        it "starts an engineer run's successor in its worktree of the bridge's repo" $
            successorDir r1 engineer (Moved bridge) (Just (Repo repoTop repoCommon))
                `shouldBe` AtRunWorktree engineer.at
        it "starts no successor in a run's worktree that is the bridge itself" $
            successorDir
                r1
                (RunWorktree bridge (Just repoCommon))
                (Moved bridge)
                (Just (Repo repoTop repoCommon))
                `shouldBe` AtRelay repoTop (absolutePath "/r/.claude/worktrees/relay-00000001")
        it
            "starts the successor of a run launched inside a top there, but an engineer run's in its worktree of that repo"
            $ [ successorDir r1 worktree (Inside repoTop) (Just (Repo repoTop repoCommon))
              | worktree <- [tenX, engineer, RunWorktree bridge (Just repoCommon)]
              ]
                `shouldBe` [AtOrigin repoTop, AtRunWorktree engineer.at, AtOrigin repoTop]
        it
            "starts the successor inside a top where neither the run nor the top names a repo"
            $ successorDir r1 (RunWorktree w1 Nothing) (Inside repoTop) Nothing
                `shouldBe` AtOrigin repoTop
        it
            "starts the successor of a run whose worktree is of another repo, or of none, where a launch at the top would"
            . hedgehog
            $ do
                (run, top) <- forAll ((,) <$> genRunId <*> genLaunchDir)
                launch <- forAll (genLaunch top)
                common <- forAll genCommonDir
                worktree <-
                    forAll (Gen.filter ((/= Just common) . (.common)) genRunWorktree)
                let started from =
                        let origin = originAt (Just userHome) from (Just top)
                         in successorDir run worktree origin ((`Repo` common) <$> originRepo origin)
                coverLaunch top launch
                started launch === started (Launch top top)
        it "starts the successor where the lead was launched while that stands"
            . hedgehog
            $ do
                (run, worktree, dir) <-
                    forAll ((,,) <$> genRunId <*> genRunWorktree <*> genLastingTop)
                home' <- forAll (Gen.element [Nothing, Just userHome, Just dir])
                let origin = originAt home' (Launch dir dir) (Just dir)
                repo <- forAll (genRepoOf origin)
                successorDir run worktree origin repo === AtOrigin dir
        it
            "starts a successor at the origin's top, the run's worktree or its relay worktree, a bridge only by the fallback"
            . hedgehog
            $ do
                (run, worktree, origin) <-
                    forAll ((,,) <$> genRunId <*> genRunWorktree <*> genOrigin)
                repo <- forAll (genRepoOf origin)
                let decided = successorDir run worktree origin repo
                annotateShow decided
                case decided of
                    AtOrigin dir -> assert (origin `elem` [Standing dir, Inside dir])
                    AtRunWorktree dir -> dir === worktree.at
                    AtRelay root dir ->
                        Just (root, dir)
                            === ((\found -> (found.root,) <$> relayWorktree found.root run) =<< repo)
                -- A bridge only by the fallback: no launch dir, or no repo it names.
                assert (origin == NoOrigin || isNothing repo || dirOf decided `notElem` bridges)
        it
            "starts the successor of a run whose worktree is apart from the moved launch's repo in the relay worktree"
            . hedgehog
            $ do
                (run, origin) <- forAll ((,) <$> genRunId <*> genMoved)
                repo <- forAll (maybe Gen.discard genFoundRepo (originRepo origin))
                worktree <-
                    forAll (Gen.filter ((/= Just repo.common) . (.common)) genRunWorktree)
                dir <- maybe discard pure (relayWorktree repo.root run)
                successorDir run worktree origin (Just repo) === AtRelay repo.root dir
        it
            "never makes a relay worktree for a run whose worktree is one of the launch's repo"
            . hedgehog
            $ do
                (run, origin) <- forAll ((,) <$> genRunId <*> genOrigin)
                repo <- forAll (genRepoOf origin)
                at <- forAll genSideWorktree
                let worktree = RunWorktree at ((.common) <$> repo)
                case successorDir run worktree origin repo of
                    AtRelay _ dir -> annotateShow dir >> failure
                    _ -> pure ()
    describe "originAt" $ do
        it "moves a launch at a remote-control session's worktree, standing or gone" $
            [launchedAt bridge top | top <- [Just bridge, Nothing]]
                `shouldBe` [Moved bridge, Moved bridge]
        it "stands at a worktree's top, and is moved where git finds none" $
            [launchedAt w1 top | top <- [Just w1, Nothing]]
                `shouldBe` [Standing w1, Moved w1]
        it "is inside the top it was launched below, one of Claude Code's worktrees too" $
            [launchedAt (under top) (Just top) | top <- [repoTop, side]]
                `shouldBe` [Inside repoTop, Inside side]
        it "is inside, never standing at, a top it was launched at by a link" $
            originAt (Just userHome) (Launch w1 repoTop) (Just repoTop)
                `shouldBe` Inside repoTop
        it
            "moves a launch below a bridge, by a link to one, or below a repo of its own in one"
            $ [ launchedAt (under bridge) (Just bridge)
              , originAt (Just userHome) (Launch w1 bridge) (Just bridge)
              , launchedAt (under (under bridge)) (Just (under bridge))
              ]
                `shouldBe` [Moved (under bridge), Moved bridge, Moved (under (under bridge))]
        it "stands at a repo of its own in a bridge" $
            launchedAt (under bridge) (Just (under bridge))
                `shouldBe` Standing (under bridge)
        it "moves a launch in a removed worktree, where git finds the repo around it" $
            [launchedAt dir (Just repoTop) | dir <- [side, under side]]
                `shouldBe` [Moved side, Moved (under side)]
        it "stands at $HOME as a repo, and is moved below it or by a link to it" $
            [ originAt (Just userHome) launch (Just userHome)
            | launch <-
                [ Launch userHome userHome
                , Launch (under userHome) (under userHome)
                , Launch w1 userHome
                ]
            ]
                `shouldBe` [Standing userHome, Moved (under userHome), Moved userHome]
    describe "launchSplit" $ do
        it
            "follows links in all of a folder, but only in the repo of one in Claude Code's worktrees"
            $ map launchSplit [w1, under side]
                `shouldBe` [(w1, ""), (repoTop, ".claude/worktrees/feat/sub")]
        it "splits at the nearest of Claude Code's worktrees" $
            launchSplit (absolutePath "/r/.claude/worktrees/a/.claude/worktrees/b")
                `shouldBe` (absolutePath "/r/.claude/worktrees/a", ".claude/worktrees/b")
        it "gives two parts that join to the folder again" . hedgehog $ do
            launch <- forAll (genLaunch =<< genLaunchDir)
            uncurry launchJoined (launchSplit launch.settled) === absPathText launch.settled
    describe "originRepo"
        $ it
            "names the top an origin is inside, or the repo of a moved one in Claude Code's worktrees dir, none elsewhere"
        $ map
            originRepo
            [ Moved bridge
            , Moved (under side)
            , Moved w1
            , Inside w1
            , Standing side
            , NoOrigin
            ]
            `shouldBe` [Just repoTop, Just repoTop, Nothing, Just w1, Nothing, Nothing]
    describe "relayWorktree" $ do
        it
            "puts a run's relay worktree in the repo's Claude Code worktrees, named after the run"
            $ relayWorktree repoTop r1
                `shouldBe` Just (absolutePath "/r/.claude/worktrees/relay-00000001")
        it "places none for an id that would leave the worktrees dir" $
            map (relayWorktree repoTop . runId) ["..", "a/b"]
                `shouldBe` [Nothing, Nothing]
    describe "launchRelayWorktree" $ do
        it
            "names the relay worktree of the repo of a bridge or a folder below, none for a launch out of Claude Code's worktrees"
            $ [launchRelayWorktree dir r1 | dir <- [bridge, under bridge, w1]]
                `shouldBe` [relayDir, relayDir, Nothing]
        it
            "names the relay worktree a successor started in, whatever git finds at the launch dir since"
            . hedgehog
            $ do
                (run, worktree, top) <-
                    forAll ((,,) <$> genRunId <*> genRunWorktree <*> genLaunchDir)
                launch <- forAll (genLaunch top)
                found <- forAll (Gen.element [Just top, Nothing])
                let origin = originAt (Just userHome) launch found
                repo <- forAll (genRepoOf origin)
                coverLaunch top launch
                case successorDir run worktree origin repo of
                    AtRelay _ dir -> launchRelayWorktree launch.settled run === Just dir
                    AtOrigin _ -> pure ()
                    AtRunWorktree _ -> pure ()
    it
        "keeps at most one live run per worktree over any starts, take-overs, moves and ends"
        . hedgehog
        $ do
            ops <- forAll (Gen.list (Range.linear 0 40) genOp)
            let placed = foldl' applied Map.empty (zip [0 ..] ops)
            annotateShow placed
            assert
                ( all
                    (\w -> length [() | (RunActive, at) <- Map.elems placed, at == w] <= 1)
                    worktrees
                )

-- | A start of a new run, a take-over or move of one, or its end.
data Op = Start Int | Take Int Int | End Int
    deriving stock (Show)

genOp :: Gen Op
genOp =
    Gen.choice
        [ Start <$> index
        , Take <$> Gen.int (Range.linear 0 40) <*> index
        , End <$> Gen.int (Range.linear 0 40)
        ]
  where
    index = Gen.int (Range.linear 0 (length worktrees - 1))

-- | Each op as the shell decides it: a start by 'heldBy', a take-over or move by 'relocate'.
applied ::
    Map RunId (Standing, AbsPath) -> (Int, Op) -> Map RunId (Standing, AbsPath)
applied placed (n, op) = case op of
    Start w -> started (idOf n) (worktrees !! w)
    Take k w -> taken (idOf k) (worktrees !! w)
    End k -> Map.adjust (first (const RunFinished)) (idOf k) placed
  where
    started run top = case heldBy run (heldAt top) of
        Nothing -> Map.insert run (RunActive, top) placed
        Just _ -> placed
    taken run top = case Map.lookup run placed of
        Nothing -> placed
        Just (alive, at) -> case relocate run alive at top (heldAt top) of
            Stays -> placed
            Moves -> Map.insert run (alive, top) placed
            Refused _ -> placed
    heldAt w = [Held run "/notes" | (run, (RunActive, at)) <- Map.toList placed, at == w]

stop :: Stop StopCause
stop = Stop (Gave Failed) "no access"

idOf :: Int -> RunId
idOf n = runId (Text.pack (printf "%08x" n))

worktrees :: [AbsPath]
worktrees = map absolutePath ["/w0", "/w1", "/w2"]

r1, r2 :: RunId
r1 = idOf 1
r2 = idOf 2

home :: StateHome
home = StateHome (absolutePath "/state")

genHeld :: Gen Held
genHeld = Held <$> genRunId <*> pure "/notes"

genParent :: Gen Parent
genParent = (`Parent` Direct) <$> genRunId

w1, w2 :: AbsPath
w1 = absolutePath "/w1"
w2 = absolutePath "/w2"

bridge, side, repoTop, userHome :: AbsPath
side = absolutePath "/r/.claude/worktrees/feat"
userHome = absolutePath "/home/u"
bridge = absolutePath "/r/.claude/worktrees/bridge-cse_1"
repoTop = absolutePath "/r"

repoCommon :: CommonDir
repoCommon = CommonDir "/r/.git"

-- | A 10x run's worktree, @~/.10x/<run>@, a repo of its own; an engineer run's, a worktree of the repo.
tenX, engineer :: RunWorktree
tenX =
    RunWorktree
        (absolutePath "/home/u/.10x/fix-2026-12-17")
        (Just (CommonDir "/home/u/.10x/fix-2026-12-17/.git"))
engineer = RunWorktree side (Just repoCommon)

relayDir :: Maybe AbsPath
relayDir = Just (absolutePath "/r/.claude/worktrees/relay-00000001")

-- | A folder below this one.
under :: AbsPath -> AbsPath
under dir = absolutePath (absPathText dir </> "sub")

-- | The origin of a launch at a folder no link is in, by the top git finds.
launchedAt :: AbsPath -> Maybe AbsPath -> Origin
launchedAt dir = originAt (Just userHome) (Launch dir dir)

-- | A directory a lead may be launched in: a bridge, another of Claude Code's worktrees, or any.
genLaunchDir :: Gen AbsPath
genLaunchDir = Gen.choice [genWorktreeDir, genAbsPath]

-- | A worktree in Claude Code's worktrees dir of a repo, a bridge or another.
genWorktreeDir :: Gen AbsPath
genWorktreeDir = Gen.choice [Gen.element bridges, genSideWorktree]

-- | A top a successor may start at: any but a bridge.
genLastingTop :: Gen AbsPath
genLastingTop = Gen.choice [genSideWorktree, genAbsPath]

genSideWorktree :: Gen AbsPath
genSideWorktree = Gen.element (claudeWorktrees ["feat", "relay-00000001", "bridge"])

bridges :: [AbsPath]
bridges = claudeWorktrees ["bridge-cse_1", "bridge-"]

-- | The worktrees of these names in Claude Code's worktrees dir of each repo.
claudeWorktrees :: [FilePath] -> [AbsPath]
claudeWorktrees names =
    [ absolutePath (top </> ".claude" </> "worktrees" </> name)
    | top <- ["/r", "/", "/home/u/r"]
    , name <- names
    ]

-- | A launch in this top: at it, below it, or by a link to either.
genLaunch :: AbsPath -> Gen Launch
genLaunch top = do
    settled <- Gen.element [top, under top, under (under top)]
    typed <- Gen.element [settled, absolutePath "/link"]
    pure Launch {typed, settled}

-- | Each way to launch in the top is generated, in a bridge too.
coverLaunch :: (Monad m) => AbsPath -> Launch -> PropertyT m ()
coverLaunch top launch = do
    cover 5 "at the top" (launch.typed == top)
    cover
        10
        "below the top"
        (launch.typed == launch.settled && launch.settled /= top)
    cover 10 "by a link" (launch.typed /= launch.settled)
    cover 10 "in a bridge" (top `elem` bridges)

genOrigin :: Gen Origin
genOrigin = Gen.choice [pure NoOrigin, genStanding, genInside, genMoved]
  where
    genStanding = (\top -> launchedAt top (Just top)) <$> genLastingTop
    genInside = (\top -> launchedAt (under top) (Just top)) <$> genLastingTop

{- | An origin no successor starts at: in a bridge, standing or not, or in a
worktree since removed, where git finds none or the repo around it.
-}
genMoved :: Gen Origin
genMoved = Gen.choice [inBridge, inRemoved, launchedAt <$> genAbsPath <*> pure Nothing]
  where
    inBridge = do
        top <- Gen.element bridges
        launch <- genLaunch top
        originAt (Just userHome) launch <$> Gen.element [Just top, Nothing]
    inRemoved = do
        launch <- genLaunch =<< genSideWorktree
        originAt (Just userHome) launch <$> Gen.element [Just w1, Nothing]

-- | What git finds of the repo an origin names, if it names one: none, as for no worktree top there.
genRepoOf :: Origin -> Gen (Maybe Repo)
genRepoOf = maybe (pure Nothing) (Gen.maybe . genFoundRepo) . originRepo

genFoundRepo :: AbsPath -> Gen Repo
genFoundRepo top = Repo top <$> genCommonDir

genCommonDir :: Gen CommonDir
genCommonDir =
    Gen.element (map CommonDir ["/r/.git", "/home/u/r/.git", "/home/u/.10x/a/.git"])

genRunWorktree :: Gen RunWorktree
genRunWorktree =
    RunWorktree
        <$> Gen.choice [genWorktreeDir, genAbsPath]
        <*> Gen.maybe genCommonDir

dirOf :: SuccessorDir -> AbsPath
dirOf = \case
    AtOrigin dir -> dir
    AtRunWorktree dir -> dir
    AtRelay _ dir -> dir
