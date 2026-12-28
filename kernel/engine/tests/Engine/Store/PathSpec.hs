-- | Where the run store is, from the environment.
module Engine.Store.PathSpec (spec) where

import Engine.Store.Path (runStore)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "the agent-to-run binding" $ do
    describe "the store" $ do
        it "keeps the run store beside the bindings, in one file" $
            [ runStore (Just "/xdg") (Just "/home/me")
            , runStore Nothing (Just "/home/me")
            , runStore Nothing Nothing
            ]
                `shouldBe` [ Just "/xdg/state/kernel-v2.db"
                           , Just "/home/me/.local/state/state/kernel-v2.db"
                           , Nothing
                           ]
