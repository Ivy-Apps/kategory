{- | The built @upgrader-detect@ (@$UPGRADER_DETECT_BIN@) on real git trees,
with no GIT_* variable of the caller's and a HOME of its own.
-}
module Upgrader.E2ESpec (spec) where

import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.List (isPrefixOf)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.Environment (getEnv, getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldSatisfy)
import Upgrader.Detect (detect)
import Upgrader.Fixtures (frozenTree, pathOf, rendered, treeOf)

spec :: Spec
spec = describe "upgrader-detect" $ do
    bin <- runIO (getEnv "UPGRADER_DETECT_BIN")
    it "prints the report of the tracked files, and exits 0 below standard" $
        withSystemTempDirectory "upgrader-e2e" $ \root -> do
            (env, repo) <- trackedRepo root
            -- Untracked: the report reads git's tree, not the work tree.
            write repo ("VISION.md", "# Vision\n")
            result <- readCreateProcessWithExitCode (proc bin [repo]) {env = Just env} ""
            result
                `shouldBe` (ExitSuccess, Text.unpack (rendered (detect (treeOf tracked))), "")
    it "prints the same report from a directory below the root" $
        withSystemTempDirectory "upgrader-e2e" $ \root -> do
            (env, repo) <- trackedRepo root
            result <-
                readCreateProcessWithExitCode
                    (proc bin [repo </> "docs" </> "adr"]) {env = Just env}
                    ""
            result
                `shouldBe` (ExitSuccess, Text.unpack (rendered (detect (treeOf tracked))), "")
    it "reads the current directory when given no DIR" $
        withSystemTempDirectory "upgrader-e2e" $ \root -> do
            (env, repo) <- trackedRepo root
            result <-
                readCreateProcessWithExitCode
                    (proc bin []) {env = Just env, cwd = Just repo}
                    ""
            result
                `shouldBe` (ExitSuccess, Text.unpack (rendered (detect (treeOf tracked))), "")
    it "leaves a tracked file deleted from the work tree unread, and exits 0" $
        withSystemTempDirectory "upgrader-e2e" $ \root -> do
            (env, repo) <- trackedRepo root
            removeFile (repo </> "CLAUDE.md")
            result <- readCreateProcessWithExitCode (proc bin [repo]) {env = Just env} ""
            let deleted =
                    frozenTree
                        [ (pathOf path, content)
                        | (path, text) <- tracked
                        , let content = case path of
                                "CLAUDE.md" -> Nothing
                                _ -> Just (encodeUtf8 text)
                        ]
            result `shouldBe` (ExitSuccess, Text.unpack (rendered (detect deleted)), "")
    it "prints its usage and exits 2 when given more than one DIR" $
        withSystemTempDirectory "upgrader-e2e" $ \root -> do
            (env, repo) <- trackedRepo root
            (code, out, err) <-
                readCreateProcessWithExitCode (proc bin [repo, repo]) {env = Just env} ""
            (code, out, lines err)
                `shouldBe` (ExitFailure 2, "", ["usage: upgrader-detect [DIR]"])
    it "exits 1 with one line of its own when git fails" $
        withSystemTempDirectory "upgrader-e2e" $ \root -> do
            env <- isolated root
            (code, out, err) <-
                readCreateProcessWithExitCode
                    (proc bin [root </> "missing"]) {env = Just env}
                    ""
            (code, out, length (lines err)) `shouldBe` (ExitFailure 1, "", 1)
            err `shouldSatisfy` isPrefixOf "upgrader-detect: "

{- | A repo below standard whose Line-read files the shell must read, and a
path git would quote without @-z@.
-}
tracked :: [(FilePath, Text)]
tracked =
    [ ("AGENTS.md", "# Rules\n")
    , ("CLAUDE.md", "@AGENTS.md\n")
    , ("Justfile", "check:\n    true\n")
    ,
        ( ".github/workflows/check.yml"
        , "jobs:\n  check:\n    steps:\n      - run: just check\n"
        )
    , ("docs/adr/0001-caf\233.md", "# Decision\n")
    ]

-- | The isolated environment and a repo at @ROOT/repo@ that tracks 'tracked'.
trackedRepo :: FilePath -> IO ([(String, String)], FilePath)
trackedRepo root = do
    env <- isolated root
    let repo = root </> "repo"
    traverse_ (write repo) tracked
    git env repo ["init", "-q"]
    git env repo ["add", "--all"]
    pure (env, repo)

write :: FilePath -> (FilePath, Text) -> IO ()
write repo (path, content) = do
    createDirectoryIfMissing True (takeDirectory (repo </> path))
    ByteString.writeFile (repo </> path) (encodeUtf8 content)

-- | The caller's environment without its GIT_* variables, HOME in the test's.
isolated :: FilePath -> IO [(String, String)]
isolated root = do
    inherited <- getEnvironment
    pure $
        [ ("HOME", root)
        , ("XDG_CONFIG_HOME", root </> ".config")
        , ("GIT_CONFIG_NOSYSTEM", "1")
        ]
            <> [ kv
               | kv@(name, _) <- inherited
               , not ("GIT_" `isPrefixOf` name)
               , name `notElem` ["HOME", "XDG_CONFIG_HOME"]
               ]

git :: [(String, String)] -> FilePath -> [String] -> IO ()
git env repo args = do
    result <-
        readCreateProcessWithExitCode
            (proc "git" ("-C" : repo : args)) {env = Just env}
            ""
    case result of
        (ExitSuccess, _, _) -> pure ()
        failed -> fail ("git " <> unwords args <> ": " <> show failed)
