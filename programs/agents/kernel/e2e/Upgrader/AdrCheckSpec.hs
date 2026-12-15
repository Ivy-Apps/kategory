{- | The built @adr-check@ (@$ADR_CHECK_BIN@) on plain directories: it reads
every file with no git, as a flake check's source has no @.git@.
-}
module Upgrader.AdrCheckSpec (spec) where

import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)

spec :: Spec
spec = describe "adr-check" $ do
    bin <- runIO (getEnv "ADR_CHECK_BIN")
    let checkTree files args =
            withSystemTempDirectory "adr-check-e2e" $ \root -> do
                traverse_ (write root) files
                readCreateProcessWithExitCode (proc bin (args root)) ""
    it "prints nothing and exits 0 on a tree whose ADRs are current" $ do
        result <- checkTree clean pure
        result `shouldBe` (ExitSuccess, "", "")
    it "prints a line per problem and exits 1 on a stale tree" $ do
        result <- checkTree stale pure
        result
            `shouldBe` ( ExitFailure 1
                       , unlines
                            [ "README.md:2: no such ADR: ADR 0002"
                            , "docs/adr/0001-record-decisions.md:3: a Status line: an ADR states only its current decision"
                            , "docs/adr/0003-use-nix.md: not in its directory's index, ADR 0000"
                            ]
                       , ""
                       )
    it "reads the current directory when given no DIR" $
        withSystemTempDirectory "adr-check-e2e" $ \root -> do
            traverse_ (write root) stale
            (code, _, _) <-
                readCreateProcessWithExitCode (proc bin []) {cwd = Just root} ""
            code `shouldBe` ExitFailure 1
    it "skips the paths kategory excludes, such as the scanner's own specs" $ do
        result <-
            checkTree
                (("programs/agents/kernel/test/upgrader/Spec.hs", "-- see ADR 0042\n") : clean)
                pure
        result `shouldBe` (ExitSuccess, "", "")
    it "prints its usage and exits 2 when given more than one DIR" $ do
        result <- checkTree clean (\root -> [root, root])
        result `shouldBe` (ExitFailure 2, "", "usage: adr-check [DIR]\n")

-- | An index naming its one ADR, and a reference to it.
clean :: [(FilePath, Text)]
clean =
    [ ("docs/adr/0000-index.md", "- [Record decisions](0001-record-decisions.md)\n")
    ,
        ( "docs/adr/0001-record-decisions.md"
        , "# Record decisions\n\nWe record decisions.\n"
        )
    , ("README.md", "# Readme\n\nSee ADR 0001.\n")
    ]

-- | A dangling reference, a Status line and an ADR its index lacks.
stale :: [(FilePath, Text)]
stale =
    [ ("docs/adr/0000-index.md", "- [Record decisions](0001-record-decisions.md)\n")
    ,
        ( "docs/adr/0001-record-decisions.md"
        , "# Record decisions\n\nStatus: Accepted\n"
        )
    , ("docs/adr/0003-use-nix.md", "# Use Nix\n")
    , ("README.md", "# Readme\nSee ADR 0002.\n")
    ]

write :: FilePath -> (FilePath, Text) -> IO ()
write root (path, content) = do
    createDirectoryIfMissing True (takeDirectory (root </> path))
    ByteString.writeFile (root </> path) (encodeUtf8 content)
