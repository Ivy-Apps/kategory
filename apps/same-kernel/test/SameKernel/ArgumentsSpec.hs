module SameKernel.ArgumentsSpec (spec) where

import SameKernel.Arguments
import SameKernel.Sandbox (Kernel (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
    describe "the arguments" $ do
        it "are two kernels, and the case to show in front" $ do
            read' ["/old", "/new"] `shouldBe` Just (Nothing, "/old", "/new")
            read' ["--show", "refold", "/old", "/new"]
                `shouldBe` Just (Just "refold", "/old", "/new")

        it "are refused in any other shape" $
            map
                read'
                [[], ["/old"], ["/a", "/b", "/c"], ["old", "/new"], ["--show", "/old", "/new"]]
                `shouldBe` replicate 5 Nothing

    describe "the store" $ do
        it "is in XDG_STATE_HOME, else below HOME" $ do
            storePath (Just "/x") (Just "/h") `shouldBe` Just "/x/state/kernel-v2.db"
            storePath Nothing (Just "/h")
                `shouldBe` Just "/h/.local/state/state/kernel-v2.db"

        it "is not looked for by an empty or a relative path" $ do
            storePath (Just "") (Just "/h") `shouldBe` storePath Nothing (Just "/h")
            storePath (Just "x") (Just "h") `shouldBe` Nothing
  where
    read' words' = do
        Arguments {only, old = Kernel old, new = Kernel new} <- parseArguments words'
        pure (only, old, new)
