-- | A run handed over and taken over on the built @state@ binary: its successor gets the packet, then the step.
module App.E2E.TakeoverSpec (spec) where

import App.E2E.Drive
import App.E2E.Harness
import App.Testlib.World (fixLines, longNote, nextAt, pageLines)
import Control.Monad (void)
import Data.Aeson (Value (Null))
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Graph (placeName)
import Engine.Graph.Stored.AgentRole (roleText)
import Engine.Graph.Stored.StateName (stateNameText)
import Run.Role (graphOf)
import Shared.Show (utf8Bytes)
import Shared.Stored.FlowName (FlowName (..), flowText)
import System.FilePath ((</>))
import Test.Hspec (
    Spec,
    SpecWith,
    describe,
    it,
    shouldBe,
    shouldContain,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = stateSpec $ \bin hookBin -> do
    describe "a successor that runs the command each page ends with" $
        for_ [(flow, hooks) | flow <- [minBound ..], hooks <- [minBound ..]] $
            uncurry (reachesNextStep bin hookBin)

    describe "a page of a takeover down a real pipe" $ do
        it "is refused once by state next, whose fix prints it" $ \repo -> do
            run <- handedOver bin repo
            _ <- called bin repo ["init", "--resume", Text.unpack run]

            piped <- shellLine bin repo "set -o pipefail; state next | cat"
            let fixes = fixLines piped.err
            (piped.code, piped.out, fixes) `shouldBe` (2, [], [nextAt repo.work])

            page <- succeeded =<< shellLine bin repo (Text.concat fixes)
            pageLines page `shouldBe` ["page 2 of 3"]

        it "is printed again by state next after a piped init" $ \repo -> do
            run <- handedOver bin repo

            piped <-
                succeeded =<< shellLine bin repo ("state init --resume " <> run <> " | cat")
            page <- called bin repo ["next"]

            map pageLines [piped, page] `shouldBe` [["page 1 of 3"], ["page 1 of 3"]]

    describe "a child lead respawned with its predecessor's brief" $
        for_ childRunForks $ \(flow, place, role, child) ->
            it
                ( "takes its "
                    <> Text.unpack (flowText child)
                    <> " run over from a "
                    <> Text.unpack (flowText flow)
                    <> " run's "
                    <> Text.unpack (stateNameText (placeName place))
                )
                $ \repo -> do
                    let (reach, task) = reachingFork (graphOf flow) place
                        brief = map Text.unpack $ ["brief", roleText role] <> task
                        from = initLineRunsIn child repo
                        notes = repo.root </> "child"
                    _ <- flowRun bin repo (Text.unpack (flowText flow))
                    for_ reach (called bin repo . map Text.unpack)
                    line <- briefedLine bin repo brief notes
                    let lead = succeeded =<< shellLine bin from line
                    (run, own) <- startedApart repo notes =<< lead
                    before' <- called bin own ["next"]
                    _ <- called bin own contextHandover

                    taken <- lead
                    step <- called bin own ["next"]

                    take 2 taken `shouldBe` ["resumed " <> run, "run " <> run]
                    taken `shouldContain` ["  1. go on"]
                    drop (length taken - 2) taken
                        `shouldBe` ["run " <> run, nextAt own.work]
                    step `shouldBe` before'

-- | Which hooks a harness fails to fire.
data HooksOff = EveryHook | BindHook | NoHook
    deriving stock (Bounded, Enum)

{- | A run of this flow, handed over and taken over with these hooks off, gives
its successor every page in order, then the step its predecessor stood at. With
no hook off its session is also compacted between two pages.
-}
reachesNextStep :: FilePath -> FilePath -> FlowName -> HooksOff -> SpecWith Repo
reachesNextStep bin hookBin flow off =
    it (Text.unpack (flowText flow) <> ", " <> offText) $ \repo -> do
        let old = inSession "s0" repo
            new = inSession "s1" repo
            firing name event = case off of
                EveryHook -> pure []
                BindHook -> hooked hookBin new name event
                NoHook -> hooked hookBin new name event
            resumed run = called bin old ["init", "--resume", Text.unpack run]
            shell line = do
                firing "route" (ranIn new Null line) `shouldReturn` []
                printed <- succeeded =<< shellLine bin new line
                case off of
                    EveryHook -> pure ()
                    BindHook -> pure ()
                    NoHook ->
                        firing "bind" (ranShellIn "s1" new Null (Text.unpack line) printed)
                            `shouldReturn` []
                pure printed
        run <- startedIn bin old (startOf repo flow)
        -- With no bind, only a takeover of its own tells the run which session led.
        _ <- case off of
            NoHook -> resumedBy "s0" bin hookBin old run
            EveryHook -> resumed run
            BindHook -> resumed run
        step <- called bin old ["next"]
        handOver bin old

        void $ firing "resume" (sessionIn "s1" "startup" new)
        first <- shell ("state init --resume " <> run)
        second <- shell (last first)
        case off of
            EveryHook -> pure ()
            BindHook -> pure ()
            NoHook -> do
                told <- Text.concat <$> firing "resume" (sessionIn "s1" "compact" new)
                for_ ["page 3 is due: run state next", "state resume " <> run] $ \line ->
                    told `shouldSatisfy` (line `Text.isInfixOf`)
        printed <- (first :) <$> followedPages shell second

        map pageLines printed
            `shouldBe` [["page 1 of 3"], ["page 2 of 3"], ["page 3 of 3"], []]
        filter ((> 25000) . utf8Bytes . Text.unlines) printed `shouldBe` []
        drop 3 printed `shouldBe` [step]
  where
    offText = case off of
        EveryHook -> "every hook off"
        BindHook -> "only the bind hook off"
        NoHook -> "no hook off, compacted between two pages"
    inSession session = case off of
        EveryHook -> id
        BindHook -> exporting "STATE_SESSION" session
        NoHook -> exporting "STATE_SESSION" session

{- | The flags that start a run of this flow, with the goal a handover needs. A
new flow has no row until it is named here.
-}
startOf :: Repo -> FlowName -> [String]
startOf repo flow =
    [ "--notes"
    , repo.notes
    , "--flow"
    , Text.unpack (flowText flow)
    , "--goal"
    , "ship it"
    ]
        <> target
  where
    target = case flow of
        EngineerFlow -> []
        TenXFlow -> []
        ArchitectFlow -> []
        UpgraderFlow -> []
        FleetFlow -> []
        ReviewFlow -> ["--base", "main"]
        PrReviewFlow -> ["--pr", prUrlString]

-- | An engineer run handed over ('handOver'): its id.
handedOver :: FilePath -> Repo -> IO Text
handedOver bin repo = do
    run <- startedIn bin repo (startOf repo EngineerFlow)
    run <$ handOver bin repo

-- | The run here handed over with a core note that makes its packet three pages long.
handOver :: FilePath -> Repo -> IO ()
handOver bin repo =
    for_ [map Text.unpack longNote, contextHandover] (called bin repo)
