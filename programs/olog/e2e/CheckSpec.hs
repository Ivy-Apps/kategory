-- | The built @olog@: @header@ and @check@, their output and exit codes.
module CheckSpec (spec) where

import System.Directory (getCurrentDirectory)
import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (proc, readCreateProcessWithExitCode)
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldContain)

spec :: Spec
spec = describe "olog" $ do
    bin <- runIO (getEnv "OLOG_BIN")
    root <- runIO getCurrentDirectory
    let olog args = readCreateProcessWithExitCode (proc bin args) ""

    it "checks the header it prints, with no findings" $
        withSystemTempDirectory "olog" $ \dir -> do
            (_, printed, _) <- olog ["header"]
            writeFile (dir </> "olog.d2") printed
            (code, out, _) <- olog ["check", dir </> "olog.d2"]
            (code, lines out)
                `shouldBe` ( ExitSuccess
                           ,
                               [ "boxes 0, arrows 0"
                               , "## A3 arrow sentences"
                               , "## T1/T2/T7 labels"
                               , "## duplicate labels"
                               , "## F1 parallel path pairs up to length 4"
                               ]
                           )

    it "reports a lab olog's findings and exits 0" $ do
        (code, out, _) <-
            olog ["check", root </> "test/fixtures/08b-levels.d2"]
        code `shouldBe` ExitSuccess
        out `shouldContain` "- an idea is specified by a set of requirements"

    it "refuses an unsupported line with its file and line, exit 1" $
        withSystemTempDirectory "olog" $ \dir -> do
            (_, printed, _) <- olog ["header"]
            let file = dir </> "olog.d2"
            writeFile file (printed <> "\na: {\n")
            (code, out, err) <- olog ["check", file]
            (code, out, takeWhile (/= ' ') err)
                `shouldBe` (ExitFailure 1, "", file <> ":65:")

    it "exits 1 on a missing file" $ do
        (code, _, err) <- olog ["check", "/nonexistent/olog.d2"]
        (code, take 6 err) `shouldBe` (ExitFailure 1, "olog: ")

    it "exits 2 on a usage error" $ do
        codes <-
            mapM
                (fmap (\(code, _, _) -> code) . olog)
                [[], ["draw"], ["check"], ["check", "a", "b"]]
        codes `shouldBe` replicate 4 (ExitFailure 2)

    it "exits 0 on --help" $ do
        (code, out, _) <- olog ["--help"]
        (code, take 6 out) `shouldBe` (ExitSuccess, "Usage:")
