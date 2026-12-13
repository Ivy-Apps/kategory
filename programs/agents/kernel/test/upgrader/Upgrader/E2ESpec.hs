{- | The built @upgrader-detect@ (@$UPGRADER_DETECT_BIN@) on real git trees,
and the built @upgrader-scrub@ (@$UPGRADER_SCRUB_BIN@) on bodies, with the
real gitleaks of the test's PATH and a fake @gh@ first on it. Each runs with
no GIT_* variable of the caller's and a HOME of its own.
-}
module Upgrader.E2ESpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.List (isPrefixOf)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import System.Directory (
    createDirectoryIfMissing,
    getPermissions,
    removeFile,
    setOwnerExecutable,
    setPermissions,
 )
import System.Environment (getEnv, getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (..), hClose, withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (
    CreateProcess (..),
    StdStream (..),
    createPipe,
    createProcess,
    proc,
    readCreateProcessWithExitCode,
    waitForProcess,
 )
import Test.Hspec (
    Expectation,
    Spec,
    describe,
    it,
    runIO,
    shouldBe,
    shouldSatisfy,
 )
import Upgrader.Detect (detect)
import Upgrader.Fixtures (frozenTree, pathOf, rendered, treeOf)
import Upgrader.ScrubGen (token)

spec :: Spec
spec = do
    detectSpec
    scrubSpec

scrubSpec :: Spec
scrubSpec = describe "upgrader-scrub" $ do
    bin <- runIO (getEnv "UPGRADER_SCRUB_BIN")
    let run root args input = do
            env <- scrubEnv root
            scrubIn ReadStdout bin env root args input
    it "redacts each hit, prints a line per hit, and exits 1" $
        withSystemTempDirectory "upgrader-e2e" $ \root -> do
            let denyFile = root </> "deny.txt"
            ByteString.writeFile denyFile (encodeUtf8 ("# a comment\n" <> denyWord <> "\n"))
            result <- run root (repoArgs <> ["--deny-file", denyFile]) (encodeUtf8 dirty)
            result
                `shouldBe` ( ExitFailure 1
                           , Text.unlines
                                [ "Upgrade notes"
                                , "See [redacted:abs-path] and mail [redacted:email]."
                                , "Server [redacted:ip] runs [redacted:private-repo] beside "
                                    <> publicRepo
                                    <> ", codename [redacted:deny-list]."
                                ]
                           ,
                               [ hitAt "abs-path" dirty path
                               , hitAt "email" dirty email
                               , hitAt "ip" dirty ip
                               , hitAt "private-repo" dirty privateRepo
                               , hitAt "deny-list" dirty denyWord
                               ]
                           )
    it "leaves a clean body as it is, and exits 0" $
        withSystemTempDirectory "upgrader-e2e" $ \root -> do
            let clean = "Bump " <> publicRepo <> " in " <> target <> ".\nNo other change.\n"
            result <- run root repoArgs (encodeUtf8 clean)
            result `shouldBe` (ExitSuccess, clean, [])
    it "redacts a secret the real gitleaks finds, at its code-point column" $
        withSystemTempDirectory "upgrader-e2e" $ \root -> do
            -- A GitHub token's shape, built here: the repo is public. Encoded,
            -- so gitleaks reports it decoded and only its columns place it:
            -- bytes, one too high past line 1.
            let encoded = base64 (encodeUtf8 ("ghp_" <> token 36 7))
                canary =
                    Text.unlines
                        ["Résumé der Änderungen ✓", "naïve café: " <> encoded <> " im Text", "Schluss"]
            (code, out, err) <- run root repoArgs (encodeUtf8 canary)
            (code, err) `shouldBe` (ExitFailure 1, [hitAt "secret" canary encoded])
            out `shouldBe` Text.replace encoded "[redacted:secret]" canary
            out `shouldSatisfy` (not . Text.isInfixOf encoded)
    it "exits 2 with one line of its own when stdout cannot be written" $
        withSystemTempDirectory "upgrader-e2e" $ \root -> do
            env <- scrubEnv root
            failsWithOneLine
                =<< scrubIn ClosedStdout bin env root repoArgs (encodeUtf8 dirty)
    it "exits 2 with one line of its own when stdin is not UTF-8" $
        withSystemTempDirectory "upgrader-e2e" $ \root -> do
            failsWithOneLine =<< run root repoArgs "bad \xff byte\n"
    it "exits 2 with one line of its own when the deny file is missing" $
        withSystemTempDirectory "upgrader-e2e" $ \root -> do
            failsWithOneLine
                =<< run root (repoArgs <> ["--deny-file", root </> "missing"]) "fine\n"
    it "exits 2 when gh cannot answer, and prints none of the body" $
        withSystemTempDirectory "upgrader-e2e" $ \root -> do
            failsWithOneLine
                =<< run root repoArgs (encodeUtf8 ("See " <> unanswered <> ".\n"))
    it "prints its usage and exits 2 without --repo" $
        withSystemTempDirectory "upgrader-e2e" $ \root -> do
            result <- run root [] "fine\n"
            result `shouldBe` (ExitFailure 2, "", [scrubUsage])
  where
    repoArgs = ["--repo", Text.unpack target]
    dirty =
        Text.unlines
            [ "Upgrade notes"
            , "See " <> path <> " and mail " <> email <> "."
            , "Server "
                <> ip
                <> " runs "
                <> privateRepo
                <> " beside "
                <> publicRepo
                <> ", codename "
                <> denyWord
                <> "."
            ]
    -- Every name and address built here: the repo is public.
    path = "/" <> Text.intercalate "/" ["srv", "zqapp", "notes.txt"]
    email = "zqdev" <> "@" <> Text.intercalate "." ["zqcorp", "org"]
    ip = Text.intercalate "." ["10", "1", "2", "3"]
    privateRepo = Text.intercalate "/" ["zqcorp", "billing"]
    publicRepo = Text.intercalate "/" ["zqfree", "tools"]
    unanswered = Text.intercalate "/" ["zqcorp", "flaky"]
    target = Text.intercalate "/" ["zqowner", "app"]
    denyWord = "zq" <> "codename"
    scrubUsage = "usage: upgrader-scrub --repo <owner/name> [--deny-file <path>] < body"
    {- The fake gh: PRIVATE for 'privateRepo', exit 4 (no auth) for
    'unanswered', not found for any other. It fails when GH_DEBUG reaches it,
    which 'scrubEnv' sets. -}
    scrubEnv root = do
        let dir = root </> "bin"
            gh = dir </> "gh"
        createDirectoryIfMissing True dir
        writeFile gh $
            unlines
                [ "#!/bin/sh"
                , "[ -z \"${GH_DEBUG+x}\" ] || { echo 'GH_DEBUG reached gh' >&2; exit 9; }"
                , "case \"$3\" in"
                , "  github.com/"
                    <> Text.unpack privateRepo
                    <> ") echo '{\"visibility\":\"PRIVATE\"}' ;;"
                , "  github.com/"
                    <> Text.unpack unanswered
                    <> ") echo 'gh auth login' >&2; exit 4 ;;"
                , "  *) echo 'GraphQL: Could not resolve to a Repository with the name x' >&2; exit 1 ;;"
                , "esac"
                ]
        getPermissions gh >>= setPermissions gh . setOwnerExecutable True
        env <- isolated root
        pure $
            ("GH_DEBUG", "1")
                : [ if name == "PATH" then (name, dir <> ":" <> value) else kv
                  | kv@(name, value) <- env
                  , name /= "GH_DEBUG"
                  ]

-- | Exit 2, nothing on stdout, and one stderr line of its own.
failsWithOneLine :: (ExitCode, Text, [Text]) -> Expectation
failsWithOneLine (code, out, err) = do
    (code, out, length err) `shouldBe` (ExitFailure 2, "", 1)
    err `shouldSatisfy` all ("upgrader-scrub: " `Text.isPrefixOf`)

-- | @<class>\\t<line>:<col>@ of the first NEEDLE in BODY, 1-based code points.
hitAt :: Text -> Text -> Text -> Text
hitAt cls body needle = case [ (n, Text.length before + 1)
                             | (n, line) <- zip [1 :: Int ..] (Text.lines body)
                             , let (before, after) = Text.breakOn needle line
                             , not (Text.null after)
                             ] of
    (line, column) : _ -> cls <> "\t" <> Text.pack (show line) <> ":" <> Text.pack (show column)
    [] -> error ("no " <> Text.unpack needle <> " in the body")

{- | What the test does with the exe's stdout: reads it, or closes its read
end before the exe starts, so every write to it fails.
-}
data Stdout = ReadStdout | ClosedStdout

{- | The exe on INPUT as its stdin, a file so stdin is no terminal: its exit
code, stdout (empty when closed) and stderr lines.
-}
scrubIn ::
    Stdout ->
    FilePath ->
    [(String, String)] ->
    FilePath ->
    [String] ->
    ByteString ->
    IO (ExitCode, Text, [Text])
scrubIn stdoutMode bin env root args input = do
    let file = root </> "stdin"
    ByteString.writeFile file input
    withBinaryFile file ReadMode $ \inHandle -> do
        (outRead, outWrite) <- createPipe
        readOut <- case stdoutMode of
            ReadStdout -> pure (ByteString.hGetContents outRead)
            ClosedStdout -> hClose outRead >> pure (pure "")
        (errRead, errWrite) <- createPipe
        (_, _, _, process) <-
            createProcess
                (proc bin args)
                    { env = Just env
                    , std_in = UseHandle inHandle
                    , std_out = UseHandle outWrite
                    , std_err = UseHandle errWrite
                    , close_fds = True
                    }
        -- One pipe after the other: stderr holds a few short lines.
        out <- readOut
        err <- ByteString.hGetContents errRead
        code <- waitForProcess process
        pure (code, decodeUtf8 out, Text.lines (decodeUtf8 err))

-- | Standard base64 with padding (RFC 4648 section 4).
base64 :: ByteString -> Text
base64 bytes = case ByteString.unpack (ByteString.take 3 bytes) of
    [] -> ""
    group ->
        let n =
                foldl (\acc b -> acc * 256 + fromIntegral b) 0 (take 3 (group <> [0, 0])) :: Int
            sextets = [(n `div` (64 ^ k)) `mod` 64 | k <- [3, 2, 1, 0 :: Int]]
            chars = take (length group + 1) (map (alphabet !!) sextets)
         in Text.pack (chars <> replicate (3 - length group) '=')
                <> base64 (ByteString.drop 3 bytes)
  where
    alphabet = ['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> "+/"

detectSpec :: Spec
detectSpec = describe "upgrader-detect" $ do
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
