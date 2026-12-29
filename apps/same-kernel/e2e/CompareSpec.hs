-- | The whole command, on a store of the real @state@.
module CompareSpec (spec) where

import Control.Exception (evaluate)
import Data.List (isInfixOf, isPrefixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import Harness (aCase, ran, theKernel, withFixture)
import SameKernel.Sandbox
import SameKernel.Store (keepStore)
import System.Directory
import System.Environment (getEnv, getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (hGetContents, hGetLine)
import System.IO.Temp (withSystemTempDirectory)
import System.Process
import System.Timeout (timeout)
import Test.Hspec (
    Spec,
    around,
    describe,
    it,
    shouldBe,
    shouldNotContain,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "same-kernel" . around withHome $ do
    it "says same for a kernel and itself, and no text of the store" $ \home -> do
        Kernel kernel <- theKernel

        (exit, out, err) <- sameKernel home [kernel, kernel]

        (exit, takeWhile (/= ':') out) `shouldBe` (ExitSuccess, "same")
        out `shouldSatisfy` isInfixOf "1 of 1 write commands wrote their event"
        (out <> err) `shouldNotContain` secret

    it "names the case whose output has another word" $ \home -> do
        Kernel kernel <- theKernel
        faulty <- planted home "[ \"$1\" != show ] || echo word"

        (exit, out, _) <- sameKernel home [kernel, faulty]

        exit `shouldBe` ExitFailure 1
        lines out `shouldSatisfy` elem "different: newest run 1 / show: stdout"
        out `shouldNotContain` "/ next:"

    it "names the case that wrote another row, and shows it on request" $ \home -> do
        Kernel kernel <- theKernel
        faulty <-
            planted home "[ \"$2\" != fuel.set ] || set -- record fuel.set Balanced"

        (exit, out, _) <- sameKernel home [kernel, faulty]
        (_, one, _) <-
            sameKernel home ["--show", "before fuel.set / write", kernel, faulty]

        exit `shouldBe` ExitFailure 1
        [ line | line <- lines out, "different: before fuel.set / write" `isPrefixOf` line
          ]
            `shouldSatisfy` any (isInfixOf "table events")
        out `shouldNotContain` "balanced"
        one `shouldSatisfy` isInfixOf "balanced"

    it "gives no verdict without two kernels, a store or a kernel that starts" $ \home -> do
        Kernel kernel <- theKernel
        createDirectory (home </> "empty")

        (words', _, _) <- sameKernel home [kernel]
        (store, _, _) <- sameKernel (home </> "empty") [kernel, kernel]
        (missing, _, _) <- sameKernel home [kernel, home </> "empty"]

        [words', store, missing] `shouldBe` replicate 3 (ExitFailure 2)

    it "leaves no process and no copy when it is killed" $ \home -> do
        Kernel kernel <- theKernel
        run <- command home [kernel, kernel]
        withCreateProcess run {std_err = CreatePipe, std_out = NoStream} $
            \_ _ errors process -> case errors of
                Nothing -> fail "no stderr"
                Just err -> do
                    _ <- hGetLine err
                    Just pid <- getPid process
                    callProcess "kill" ["-KILL", show pid]
                    -- It ends when the last process that holds it has.
                    ended <- timeout 20_000_000 (evaluate . length =<< hGetContents err)
                    ended `shouldSatisfy` isJust

        left <- listDirectory "/dev/shm"
        filter ("same-kernel" `isPrefixOf`) left `shouldBe` []

sameKernel :: FilePath -> [String] -> IO (ExitCode, String, String)
sameKernel home arguments = do
    run <- command home arguments
    readCreateProcessWithExitCode run ""

command :: FilePath -> [String] -> IO CreateProcess
command home arguments = do
    program <- getEnv "SAME_KERNEL_BIN"
    inherited <- getEnvironment
    pure
        (proc program arguments)
            { env =
                Just (("XDG_STATE_HOME", home) : filter ((/= "XDG_STATE_HOME") . fst) inherited)
            }

-- | The real kernel, behind a script that runs this line first.
planted :: FilePath -> String -> IO FilePath
planted home line = do
    Kernel kernel <- theKernel
    let bin = home </> "planted/bin"
        script = "#!/bin/sh\n" <> line <> "\nexec " <> kernel </> "bin/state" <> " \"$@\"\n"
    createDirectoryIfMissing True bin
    createFileLink (kernel </> "bin/state-hook") (bin </> "state-hook")
    writeFile (bin </> "state") script
    setPermissions (bin </> "state") . setOwnerExecutable True
        =<< getPermissions (bin </> "state")
    pure (takeDirectory bin)

secret :: String
secret = "zebra"

-- | A state home whose store holds one run.
withHome :: (FilePath -> IO ()) -> IO ()
withHome use = withFixture $ \fixture ->
    withSystemTempDirectory "home" $ \home -> do
        createDirectory (home </> "state")
        let script =
                "state init --notes /tmp/notes --goal "
                    <> secret
                    <> " && state record fuel.set Low"
        made <- ran fixture (aCase ("sh" :| ["-c", script])) $ \left ->
            left.exit <$ keepStore left (storeIn home)
        made `shouldBe` Right 0
        use home
