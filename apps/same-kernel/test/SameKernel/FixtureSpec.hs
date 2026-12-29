module SameKernel.FixtureSpec (spec) where

import SameKernel.Fixture (Fixture (..), Tools (..), makeFixture)
import System.Directory (createDirectory)
import System.Environment (getEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "the fixture" $ do
    it "has the same HEAD wherever it is made" $
        withSystemTempDirectory "fixture" $ \work -> do
            tools <- Tools <$> getEnv "SAME_KERNEL_TOOLS"
            let headIn name = do
                    createDirectory (work </> name)
                    (.headCommit) <$> makeFixture tools (work </> name)

            one <- headIn "one"
            two <- headIn "two"

            (length one, two) `shouldBe` (40, one)
