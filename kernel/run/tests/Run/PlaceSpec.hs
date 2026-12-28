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
import Hedgehog (Gen, annotateShow, assert, discard, failure, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Run.Lifecycle (Standing (..))
import Run.Place
import Run.Testlib.SessionGen qualified as SessionGen
import Shared.Stored.Artifact (AbsPath, absPath, absPathText)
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
        it "starts a 10x run's successor in the relay worktree of the bridge's repo" $
            successorDir r1 tenX (Bridge bridge) (Just (Repo repoTop repoCommon))
                `shouldBe` AtRelay repoTop (absolutePath "/r/.claude/worktrees/relay-00000001")
        it "starts an engineer run's successor in its worktree of the bridge's repo" $
            successorDir r1 engineer (Bridge bridge) (Just (Repo repoTop repoCommon))
                `shouldBe` AtRunWorktree engineer.at
        it "starts no successor in a run's worktree that is the bridge itself" $
            successorDir
                r1
                (RunWorktree bridge (Just repoCommon))
                (Bridge bridge)
                (Just (Repo repoTop repoCommon))
                `shouldBe` AtRelay repoTop (absolutePath "/r/.claude/worktrees/relay-00000001")
        it "starts the successor where the lead was launched while that stands"
            . hedgehog
            $ do
                (run, worktree, dir) <-
                    forAll ((,,) <$> genRunId <*> genRunWorktree <*> genLaunchDir)
                repo <- forAll (genRepo dir)
                case originAt dir (Just dir) of
                    Bridge _ -> pure ()
                    origin -> successorDir run worktree origin repo === AtOrigin dir
        it
            "starts a successor at a standing origin, the run's worktree or its relay worktree, a bridge only by the fallback"
            . hedgehog
            $ do
                (run, worktree, origin) <-
                    forAll ((,,) <$> genRunId <*> genRunWorktree <*> genOrigin)
                repo <- forAll (genRepoOf origin)
                let decided = successorDir run worktree origin repo
                annotateShow decided
                case decided of
                    AtOrigin dir -> origin === Standing dir
                    AtRunWorktree dir -> dir === worktree.at
                    AtRelay root dir ->
                        Just (root, dir)
                            === ((\found -> (found.root,) <$> relayWorktree found.root run) =<< repo)
                -- A bridge only by the fallback: no launch dir, or no repo it names.
                assert (origin == NoOrigin || isNothing repo || not (isBridge (dirOf decided)))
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
                at <- forAll (Gen.filter (not . isBridge) genWorktreeDir)
                let worktree = RunWorktree at ((.common) <$> repo)
                case successorDir run worktree origin repo of
                    AtRelay _ dir -> annotateShow dir >> failure
                    _ -> pure ()
    describe "originAt" $ do
        it "names a remote-control session's worktree a bridge, standing or gone" $
            [originAt bridge top | top <- [Just bridge, Nothing]]
                `shouldBe` [Bridge bridge, Bridge bridge]
        it "names another worktree standing at its top, else gone" $
            [originAt w1 top | top <- [Just w1, Just w2, Nothing]]
                `shouldBe` [Standing w1, Gone w1, Gone w1]
    describe "originRepo"
        $ it
            "names the repo a moved origin in Claude Code's worktrees dir is in, none elsewhere"
        $ map
            originRepo
            [ Bridge bridge
            , Gone (absolutePath "/r/.claude/worktrees/feat")
            , Gone w1
            , Standing bridge
            , NoOrigin
            ]
            `shouldBe` [Just repoTop, Just repoTop, Nothing, Nothing, Nothing]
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
            "names the relay worktree of a bridge's repo, none for a launch out of Claude Code's worktrees"
            $ [launchRelayWorktree dir r1 | dir <- [bridge, w1]]
                `shouldBe` [Just (absolutePath "/r/.claude/worktrees/relay-00000001"), Nothing]
        it
            "names the relay worktree a successor started in, whatever git finds at the launch dir since"
            . hedgehog
            $ do
                (run, worktree, origin) <-
                    forAll ((,,) <$> genRunId <*> genRunWorktree <*> genOrigin)
                repo <- forAll (genRepoOf origin)
                case successorDir run worktree origin repo of
                    AtRelay _ dir -> (launchDir origin >>= (`launchRelayWorktree` run)) === Just dir
                    _ -> pure ()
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

bridge, repoTop :: AbsPath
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
engineer = RunWorktree (absolutePath "/r/.claude/worktrees/feat") (Just repoCommon)

-- | A directory a lead may be launched in: a bridge, another of Claude Code's worktrees, or any.
genLaunchDir :: Gen AbsPath
genLaunchDir = Gen.choice [genWorktreeDir, genAbsPath]

-- | A worktree in Claude Code's worktrees dir of a repo, a bridge or another.
genWorktreeDir :: Gen AbsPath
genWorktreeDir =
    Gen.mapMaybe absPath $
        (\top name -> absPathText top </> ".claude" </> "worktrees" </> name)
            <$> Gen.element [repoTop, absolutePath "/", absolutePath "/home/u/r"]
            <*> Gen.element ["bridge-cse_1", "bridge-", "feat", "relay-00000001", "bridge"]

genOrigin :: Gen Origin
genOrigin = Gen.choice [pure NoOrigin, genStanding, genMoved]
  where
    genStanding = Gen.mapMaybe standing ((\dir -> originAt dir (Just dir)) <$> genLaunchDir)
    standing = \case
        origin@(Standing _) -> Just origin
        _ -> Nothing

-- | An origin no successor starts at: a bridge, standing or not, or one gone.
genMoved :: Gen Origin
genMoved = originAt <$> genLaunchDir <*> Gen.element [Nothing, Just w1]

-- | What git finds of the repo a launch dir names, if it names one: none, as for no worktree top there.
genRepo :: AbsPath -> Gen (Maybe Repo)
genRepo = maybe (pure Nothing) (Gen.maybe . genFoundRepo) . originRepo . Gone

-- | 'genRepo' of the launch dir an origin names: none where it names no dir.
genRepoOf :: Origin -> Gen (Maybe Repo)
genRepoOf = maybe (pure Nothing) genRepo . launchDir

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

-- | The launch dir an origin names, if any.
launchDir :: Origin -> Maybe AbsPath
launchDir = \case
    NoOrigin -> Nothing
    Standing dir -> Just dir
    Bridge dir -> Just dir
    Gone dir -> Just dir

dirOf :: SuccessorDir -> AbsPath
dirOf = \case
    AtOrigin dir -> dir
    AtRunWorktree dir -> dir
    AtRelay _ dir -> dir

isBridge :: AbsPath -> Bool
isBridge dir = originAt dir Nothing == Bridge dir
