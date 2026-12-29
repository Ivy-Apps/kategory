-- | The built @olog@: @check@, its output and exit codes.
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
        title = "title: \"Why?\" {class: title}\n"
        -- A temp dir holding these two files.
        withFiles statements equations act =
            withSystemTempDirectory "olog" $ \dir -> do
                writeFile (dir </> "olog.d2") statements
                writeFile (dir </> "equations.tex") equations
                act dir
        -- Refused, with the file and line named.
        refusedAt place dir = do
            (code, out, err) <- olog ["check", dir]
            (code, out, takeWhile (/= ' ') err)
                `shouldBe` (ExitFailure 1, "", dir </> place)

    it "checks an olog with only a title, with no findings" $
        withFiles title "x" $ \dir -> do
            (code, out, _) <- olog ["check", dir]
            (code, lines out)
                `shouldBe` ( ExitSuccess
                           ,
                               [ "boxes 0, arrows 0"
                               , "## arrow sentences"
                               , "## labels"
                               , "## duplicate labels"
                               , "## parallel path pairs up to length 4"
                               ]
                           )

    it "reports a lab olog's findings and exits 0" $ do
        (code, out, _) <-
            olog ["check", root </> "test/fixtures/08b-levels"]
        code `shouldBe` ExitSuccess
        out `shouldContain` "- a set of requirements specifies an idea"

    it "refuses an unsupported line with its file and line, exit 1" $
        withFiles (title <> "\na: {\n") "x" (refusedAt "olog.d2:3:")

    it "refuses a character that leaves the math block, exit 1" $
        withFiles title "x =\n|||\n" (refusedAt "equations.tex:2:")

    it "exits 1 on a missing folder" $ do
        (code, _, err) <- olog ["check", "/nonexistent"]
        (code, take 6 err) `shouldBe` (ExitFailure 1, "olog: ")

    it "exits 2 on a usage error" $ do
        codes <-
            traverse
                (fmap (\(code, _, _) -> code) . olog)
                [[], ["draw"], ["check"], ["check", "a", "b"]]
        codes `shouldBe` replicate 4 (ExitFailure 2)

    it "exits 0 on --help" $ do
        (code, out, _) <- olog ["--help"]
        (code, take 6 out) `shouldBe` (ExitSuccess, "Usage:")
