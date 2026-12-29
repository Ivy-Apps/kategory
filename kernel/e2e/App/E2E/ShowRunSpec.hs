-- | @state show <run>@ and its parts on the built @state@ binary and its real store.
module App.E2E.ShowRunSpec (spec) where

import App.E2E.Harness
import App.Testlib.World (nextPage)
import Data.Text qualified as Text
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = stateSpec $ \bin _ -> describe "show <run>" $ do
    it "prints a run's summary, and a part's pages up to the last" $ \repo -> do
        run <- startedRun bin repo
        _ <-
            called
                bin
                repo
                [ "note"
                , "--topic"
                , "traps"
                , "--tier"
                , "useful"
                , concat (replicate 6000 "0123456789")
                ]

        summary <- called bin repo ["show", Text.unpack run]
        let follow argv = case argv of
                [] -> pure []
                _ -> do
                    page <- called bin repo (map Text.unpack argv)
                    (page :) <$> follow (nextPage page)
        pages <- follow ["show", run, "notes"]

        summary `shouldSatisfy` elem ("notes (1): state show " <> run <> " notes")
        length pages `shouldSatisfy` (> 1)
        map last (drop (length pages - 1) pages) `shouldBe` ["this is the last page"]
