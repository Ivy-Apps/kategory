{- | The built @adr-check@ (@$ADR_CHECK_BIN@) on plain directories: it reads
every file with no git, as a flake check's source has no @.git@.
-}
module App.E2E.Upgrader.AdrCheckSpec (spec) where

import App.E2E.Effects.TempRepo (writeIn)
import Data.Foldable (traverse_)
import Data.Text (Text)
import Flows.Upgrader.Testlib.Fixtures (currentAdrs)
import System.Directory (createDirectoryLink, createFileLink)
import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)

spec :: Spec
spec = describe "adr-check" $ do
    bin <- runIO (getEnv "ADR_CHECK_BIN")
    let checkTree files args = inTree files $ \root ->
            readCreateProcessWithExitCode (proc bin (args root)) ""
    it "prints nothing and exits 0 on a tree whose ADRs are current" $ do
        result <- checkTree clean pure
        result `shouldBe` (ExitSuccess, "", "")
    it "prints a line per problem and exits 1 on a stale tree" $ do
        result <- checkTree stale pure
        result `shouldBe` (ExitFailure 1, staleReport, "")
    it "reads the current directory when given no DIR" $
        inTree stale $ \root -> do
            result <- readCreateProcessWithExitCode (proc bin []) {cwd = Just root} ""
            result `shouldBe` (ExitFailure 1, staleReport, "")
    it "skips the paths kategory excludes, such as the scanner's own specs" $ do
        result <-
            checkTree
                (("programs/agents/kernel/test/upgrader/Spec.hs", "-- see ADR 0042\n") : clean)
                pure
        result `shouldBe` (ExitSuccess, "", "")
    it "reads nothing in .git or behind a symlink" $
        withSystemTempDirectory "adr-check-e2e" $ \outside ->
            inTree ((".git/notes.md", dangling) : clean) $ \root -> do
                writeIn outside ("linked/notes.md", dangling)
                createDirectoryLink (outside </> "linked") (root </> "linked")
                createFileLink (outside </> "linked/notes.md") (root </> "notes.md")
                result <- readCreateProcessWithExitCode (proc bin [root]) ""
                result `shouldBe` (ExitSuccess, "", "")
    it "prints its usage and exits 2 when given more than one DIR" $ do
        result <- checkTree clean (\root -> [root, root])
        result `shouldBe` (ExitFailure 2, "", "usage: adr-check [DIR]\n")

-- | The action on a temp directory holding these files, by path and content.
inTree :: [(FilePath, Text)] -> (FilePath -> IO a) -> IO a
inTree files act = withSystemTempDirectory "adr-check-e2e" $ \root ->
    traverse_ (writeIn root) files *> act root

-- | Current ADRs, and a reference to one.
clean :: [(FilePath, Text)]
clean = ("README.md", "# Readme\n\nSee ADR 0001.\n") : currentAdrs

-- | A reference to an ADR no tree here has.
dangling :: Text
dangling = "See ADR 0042.\n"

-- | A dangling reference, a Status line and an ADR its index lacks.
stale :: [(FilePath, Text)]
stale =
    [
        ( "docs/adr/0000-index.md"
        , "- [Record decisions](0001-record-decisions.md)\n\nNext number: 0004.\n"
        )
    ,
        ( "docs/adr/0001-record-decisions.md"
        , "# Record decisions\n\nStatus: Accepted\n"
        )
    , ("docs/adr/0003-use-nix.md", "# Use Nix\n")
    , ("README.md", "# Readme\nSee ADR 0002.\n")
    ]

-- | What adr-check prints for 'stale'.
staleReport :: String
staleReport =
    unlines
        [ "README.md:2: no such ADR: ADR 0002"
        , "docs/adr/0001-record-decisions.md:3: a Status line: an ADR states only its current decision"
        , "docs/adr/0003-use-nix.md: not in its directory's index, ADR 0000"
        ]
