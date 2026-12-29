-- | The case sandbox around the real @state@.
module SandboxSpec (spec) where

import Data.ByteString qualified as ByteString
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import SameKernel.Fixture (Fixture, Tools (..), makeFixture)
import SameKernel.Sandbox
import System.Directory (copyFile)
import System.Environment (getEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, around, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "the case sandbox" . around withFixture $ do
    it "gives equal output and an equal store for the same init" $ \fixture -> do
        let run = ran fixture init' $ \left ->
                (,) (left.exit, left.stdout, left.stderr)
                    <$> ByteString.readFile (storeOf left)

        one <- run
        two <- run

        fmap (\((exit, _, _), _) -> exit) one `shouldBe` Right 0
        fmap fst two `shouldBe` fmap fst one
        -- As a Bool: a red run would print the whole file.
        (two == one) `shouldBe` True

    it "starts a command from a store file" $ \fixture ->
        withSystemTempDirectory "store" $ \work -> do
            let database = work </> "store.db"
                stored =
                    Stored
                        { database
                        , worktree = "/repo"
                        , session = "s"
                        , bindings = Map.empty
                        }
                runsFrom start =
                    ran
                        fixture
                        (aCase ("state" :| ["report", "runs"])) {start}
                        (pure . (.stdout))
            _ <- ran fixture init' $ \left -> copyFile (storeOf left) database

            empty <- runsFrom EmptyHome
            full <- runsFrom (StoreFile stored)

            full `shouldSatisfy` (/= empty)

    it "gives a command its directory, bindings, clock, stdin and stubs" $
        \fixture -> withSystemTempDirectory "store" $ \work -> do
            ByteString.writeFile (work </> "store.db") ""
            let stored =
                    Stored
                        { database = work </> "store.db"
                        , worktree = "/work/tree"
                        , session = "s"
                        , bindings = Map.singleton "run" "bound\n"
                        }
                script =
                    "pwd; cat /st/state/bindings/$STATE_SESSION/run; date +%FT%T; cat - /notes/plan.md"
                asked =
                    (aCase ("sh" :| ["-c", script]))
                        { start = StoreFile stored
                        , stdin = "in\n"
                        , stubs = ["/notes/plan.md"]
                        }

            told <- ran fixture asked (pure . (.stdout))

            told
                `shouldBe` Right
                    "/work/tree\nbound\n2026-01-02T03:04:05\nin\nstub\n"

    it "gives no answer for a missing program" $ \fixture -> do
        answer <- ran fixture (aCase ("missing" :| [])) (pure . (.exit))

        answer `shouldSatisfy` \case
            Left (NotStarted _) -> True
            _ -> False

    it "gives no answer for a command that hangs" $ \fixture -> do
        kernel <- theKernel
        let hangs = aCase ("sleep" :| ["60"])

        answer <- withRan 1 fixture kernel hangs (pure . (.exit))

        answer `shouldBe` Left TimedOut
  where
    init' = aCase ("state" :| ["init", "--notes", "/tmp/notes", "--goal", "g"])

storeOf :: Ran -> FilePath
storeOf left = left.home </> "state/kernel-v2.db"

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

-- | The folder of the @state@ under test: @STATE_BIN@ is its @bin/state@.
theKernel :: IO Kernel
theKernel = Kernel . takeDirectory . takeDirectory <$> getEnv "STATE_BIN"

withFixture :: (Fixture -> IO ()) -> IO ()
withFixture use = withSystemTempDirectory "fixture" $ \folder -> do
    tools <- Tools <$> getEnv "SAME_KERNEL_TOOLS"
    use =<< makeFixture tools folder
