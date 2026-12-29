-- | What the specs that run the real @state@ share.
module Harness (aCase, makeStore, ran, theKernel, withFixture) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import SameKernel.Fixture (Fixture, Tools (..), makeFixture)
import SameKernel.Sandbox
import SameKernel.Store (keepStore)
import System.Environment (getEnv)
import System.FilePath (takeDirectory)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (shouldBe)

aCase :: NonEmpty String -> Case
aCase argv =
    Case
        { name = "a case"
        , start = EmptyHome
        , clock =
            UTCTime (fromGregorian 2026 1 2) (secondsToDiffTime 11045)
        , argv
        , stdin = ""
        , stubs = []
        }

ran :: Fixture -> Case -> (Ran -> IO a) -> IO (Either NoAnswer a)
ran fixture this use = do
    kernel <- theKernel
    withRan 60 fixture kernel this use

-- | A new store of the real @state@, with one run of this goal.
makeStore :: Fixture -> String -> FilePath -> IO ()
makeStore fixture goal file = do
    made <- ran fixture (aCase ("sh" :| ["-c", script])) $ \left ->
        left.exit <$ keepStore left file
    made `shouldBe` Right 0
  where
    script =
        "state init --notes /tmp/notes --goal "
            <> goal
            <> " && state record fuel.set Low"

-- | The folder of the @state@ under test: @STATE_BIN@ is its @bin/state@.
theKernel :: IO Kernel
theKernel = Kernel . takeDirectory . takeDirectory <$> getEnv "STATE_BIN"

withFixture :: (Fixture -> IO ()) -> IO ()
withFixture use = withSystemTempDirectory "fixture" $ \folder -> do
    tools <- Tools <$> getEnv "SAME_KERNEL_TOOLS"
    use =<< makeFixture tools folder
