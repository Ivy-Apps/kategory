-- | A run handed over and taken over on the built @state@ binary: its successor gets the packet, then the step.
module App.E2E.TakeoverSpec (spec) where

import App.E2E.Drive
import App.E2E.Harness
import App.Testlib.World (nextAt)
import Data.Foldable (for_)
import Data.Text qualified as Text
import Engine.Graph.Flow (roleText)
import Engine.Graph.Graph (placeName)
import Engine.Graph.Step (stateNameText)
import Run.Role (graphOf)
import Shared.Stored.FlowName (flowText)
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, shouldBe, shouldContain, shouldSatisfy)

spec :: Spec
spec = stateSpec $ \bin _hookBin ->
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
                    _ <- called bin own contextHandover

                    taken <- lead
                    step <- called bin own ["next"]

                    take 2 taken `shouldBe` ["resumed " <> run, "run " <> run]
                    taken `shouldContain` ["  1. go on"]
                    drop (length taken - 2) taken
                        `shouldBe` ["run " <> run, nextAt own.work]
                    step `shouldSatisfy` (not . any ("page " `Text.isPrefixOf`))
