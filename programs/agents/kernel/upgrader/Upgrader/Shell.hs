{- | The effects of the upgrader's commands.

@upgrader-detect [DIR]@: git's list of the tracked files, the reads of the
files a marker looks into, and the printed report. Exit 0 whatever the
verdict; 1 with one line of our own when git fails.

@upgrader-scrub --repo <owner/name> [--deny-file <path>] < body@: reads every
local fact (the body, the deny file, the user and host, gitleaks' finds, gh's
answer for each repository), then hands them to the pure 'scrub'.

@adr-check [DIR]@: every file below DIR but 'adrCheckSkips', read with no
git (a flake check's source has no @.git@), through the pure 'checkAdrs'.
Prints one line per problem; exit 0 with none, 1 with any.
-}
module Upgrader.Shell (runDetect, runScrub, runAdrCheck) where

import Control.Concurrent (forkIOWithUnmask, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Exception (
    IOException,
    SomeAsyncException,
    SomeException,
    bracket,
    displayException,
    evaluate,
    fromException,
    throwIO,
    try,
 )
import Control.Monad ((>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Either (rights)
import Data.Foldable (traverse_)
import Data.List (isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', decodeUtf8Lenient, encodeUtf8)
import Data.Text.IO qualified as TextIO
import GHC.Foreign qualified as Foreign
import GHC.IO.Encoding (
    getFileSystemEncoding,
    setFileSystemEncoding,
    setLocaleEncoding,
 )
import System.Directory (doesDirectoryExist, listDirectory, pathIsSymbolicLink)
import System.Environment (getArgs, getEnvironment)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (
    hClose,
    hFlush,
    hIsTerminalDevice,
    hSetEncoding,
    stderr,
    stdin,
    stdout,
    utf8,
 )
import System.IO qualified as IO
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Unistd (getSystemID, nodeName)
import System.Posix.User (getEffectiveUserName)
import System.Process (
    CreateProcess (..),
    StdStream (..),
    createPipe,
    createProcess,
    proc,
    waitForProcess,
 )
import Upgrader.Adr (checkAdrs, renderProblem)
import Upgrader.Detect (detect, render, wantsContent)
import Upgrader.Detect.Item (adrDirs)
import Upgrader.Detect.Marker (RepoPath, Tree, repoPath, toFilePath, treeFrom)
import Upgrader.Scrub (
    Context (..),
    DenyWord,
    HostName (..),
    RepoName,
    Scrubbed (..),
    Span,
    UserName (..),
    Visibility,
    ghAnswer,
    parseDenyFile,
    parseRepoName,
    renderHit,
    repoCandidates,
    repoNameText,
    scrub,
 )
import Upgrader.Scrub.Gitleaks (gitleaksArgs, gitleaksSpans)

runDetect :: IO ()
runDetect = do
    setUtf8
    dirArg "upgrader-detect" >>= detectIn

runAdrCheck :: IO ()
runAdrCheck = do
    setUtf8
    dirArg "adr-check" >>= adrCheckIn

-- | The command's one optional DIR, @.@ by default; exit 2 with its usage on more.
dirArg :: Text -> IO FilePath
dirArg command =
    getArgs >>= \case
        [] -> pure "."
        [dir] -> pure dir
        _ -> exitWithLine 2 ("usage: " <> command <> " [DIR]")

adrCheckIn :: FilePath -> IO ()
adrCheckIn dir = do
    paths <- filesBelow dir
    files <-
        traverse
            ( \path ->
                (path,) . decodeUtf8Lenient <$> ByteString.readFile (dir </> toFilePath path)
            )
            (filter (not . skipped) paths)
    case checkAdrs adrDirs files of
        [] -> pure ()
        problems -> do
            traverse_ (TextIO.putStrLn . renderProblem) problems
            exitWith (ExitFailure 1)
  where
    skipped path = any (`isPrefixOf` toFilePath path) adrCheckSkips

{- | Kategory's text that names ADRs it does not mean, by path prefix. Never
in 'checkAdrs': @upgrader-detect@ runs that on any repository.
-}
adrCheckSkips :: [FilePath]
adrCheckSkips =
    [ -- The scanner's own specs, the detect specs and the frozen kategory
      -- tree at e9bf949, whose ADRs and references are of their day.
      "programs/agents/kernel/test/upgrader/"
    , -- The upgrader's E2E specs: ADR paths of the temp repos they build.
      "programs/agents/kernel/e2e/Upgrader/"
    , -- The ADR format's own examples: ADRs of an imagined repository.
      "programs/agents/skills/custom/domain-modeling/ADR-FORMAT.md"
    , "programs/agents/skills/custom/domain-modeling/SKILL.md"
    , -- The ADR the upgrader prescribes to another repository.
      "programs/agents/skills/custom/upgrader/SKILL.md"
    , -- Rule-glob test data: made-up ADR paths a glob must match or not.
      "programs/agents/ctx/test_rule_match.py"
    ]

{- | Every file below DIR, as a path relative to it, but in @.git@. A symlink
is not followed: what it points at in the tree is read at its own path.
-}
filesBelow :: FilePath -> IO [RepoPath]
filesBelow root = mapMaybe repoPath <$> go ""
  where
    go rel = do
        names <- listDirectory (root </> rel)
        concat <$> traverse (visit . joined rel) (filter (/= ".git") names)
    joined "" name = name
    joined rel name = rel </> name
    visit rel = do
        link <- pathIsSymbolicLink (root </> rel)
        directory <- doesDirectoryExist (root </> rel)
        case (link, directory) of
            (True, _) -> pure []
            (False, True) -> go rel
            (False, False) -> pure [rel]

{- | Exit 0 when the body was clean, 1 when something was redacted, 2 on any
error: POSIX @diff@'s codes. An error never exits 1, so a caller cannot take a
failed scrub for a redacted body.
-}
runScrub :: IO ()
runScrub = do
    setUtf8
    -- A body typed at a terminal is a mistake (clig.dev): say how to call it.
    terminal <- hIsTerminalDevice stdin
    args <- getArgs
    case (terminal, parseScrubArgs args) of
        (False, Just opts) ->
            tryScrub opts >>= \case
                Left failure -> exitWithLine 2 ("upgrader-scrub: " <> failure)
                Right result -> case result.hits of
                    [] -> pure ()
                    hits -> do
                        traverse_ (TextIO.hPutStrLn stderr . renderHit) hits
                        exitWith (ExitFailure 1)
        _ -> exitWithLine 2 scrubUsage

scrubUsage :: Text
scrubUsage = "usage: upgrader-scrub --repo <owner/name> [--deny-file <path>] < body"

data ScrubArgs = ScrubArgs {repo :: RepoName, denyFile :: Maybe FilePath}

-- | The flags in any order, each at most once; @--repo@ is required.
parseScrubArgs :: [String] -> Maybe ScrubArgs
parseScrubArgs = go Nothing Nothing
  where
    go repo denyFile = \case
        [] -> (`ScrubArgs` denyFile) <$> repo
        "--repo" : name : more
            | Nothing <- repo ->
                parseRepoName (Text.pack name) >>= \r -> go (Just r) denyFile more
        "--deny-file" : path : more
            | Nothing <- denyFile -> go repo (Just path) more
        _ -> Nothing

{- | 'scrubBody', its result forced, then its body written to stdout and
flushed. 'scrub' throws on a shell bug, and that must exit 2 before any of
the body reaches stdout; a failed write must exit 2 too, never 1. Any
exception is one line of ours; cancellation still propagates.
-}
tryScrub :: ScrubArgs -> IO (Either Text Scrubbed)
tryScrub opts =
    try @SomeException (scrubBody opts >>= traverse (forced >=> written)) >>= \case
        Right result -> pure result
        Left e
            | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
            | otherwise ->
                pure
                    (Left (fromMaybe "" (listToMaybe (Text.lines (Text.pack (displayException e))))))
  where
    -- Strict Text: evaluating the whole stderr text forces every hit.
    forced result = do
        _ <- evaluate result.body
        _ <- evaluate (Text.unlines (map renderHit result.hits))
        pure result
    written result = do
        ByteString.putStr (encodeUtf8 result.body)
        hFlush stdout
        pure result

{- | Every fact first, in this order: the body and deny file (the input), the
user and host, gitleaks' finds, then gh's answer for each repository outside
a secret, so no secret reaches gh.
-}
scrubBody :: ScrubArgs -> IO (Either Text Scrubbed)
scrubBody opts = do
    input <- decodeUtf8' <$> ByteString.getContents
    deny <- traverse readDenyFile opts.denyFile
    case (input, sequenceA deny) of
        (Left _, _) -> pure (Left "stdin is not UTF-8")
        (_, Left failure) -> pure (Left failure)
        (Right body, Right denyWords) -> do
            user <- UserName . Text.pack <$> getEffectiveUserName
            host <- HostName . Text.pack . nodeName <$> getSystemID
            runGitleaks body >>= \case
                Left failure -> pure (Left failure)
                Right secrets -> do
                    answers <-
                        traverse
                            (\name -> fmap (name,) <$> askGh name)
                            (Set.toList (repoCandidates secrets body))
                    pure $ case sequenceA answers of
                        Left failure -> Left failure
                        Right visibility ->
                            Right
                                ( scrub
                                    Context
                                        { user
                                        , host
                                        , target = opts.repo
                                        , deny = fromMaybe [] denyWords
                                        , visibility = Map.fromList visibility
                                        , secrets
                                        }
                                    body
                                )

readDenyFile :: FilePath -> IO (Either Text [DenyWord])
readDenyFile path =
    try @IOException (ByteString.readFile path) >>= \case
        Left e ->
            pure (Left ("cannot read the deny file: " <> Text.pack (displayException e)))
        Right bytes -> pure $ case decodeUtf8' bytes of
            Left _ -> Left ("the deny file " <> Text.pack path <> " is not UTF-8")
            Right text -> Right (parseDenyFile text)

{- | gitleaks on the body, in an empty directory so no @.gitleaks.toml@ of the
caller's applies, and with no config of the environment's either.
-}
runGitleaks :: Text -> IO (Either Text [Span])
runGitleaks body = withSystemTempDirectory "upgrader-scrub" $ \dir -> do
    env <- environmentWithout ["GITLEAKS_CONFIG", "GITLEAKS_CONFIG_TOML"]
    (exit, report, _) <-
        readProcessBytes
            (proc "gitleaks" gitleaksArgs) {cwd = Just dir, env = Just env}
            (encodeUtf8 body)
    -- Its stderr is left out: a log line might quote the body.
    pure (gitleaksSpans body exit report)

{- | @gh repo view github.com/<owner/name> --json visibility@. The host is
named so a @GH_HOST@ of an enterprise server cannot answer for github.com;
@GH_DEBUG@ is unset so its log stays off stderr.
-}
askGh :: RepoName -> IO (Either Text Visibility)
askGh name = do
    env <- environmentWithout ["GH_DEBUG"]
    (exit, out, err) <-
        readProcessBytes
            ( proc
                "gh"
                [ "repo"
                , "view"
                , "github.com/" <> Text.unpack (repoNameText name)
                , "--json"
                , "visibility"
                ]
            )
                { env = Just env
                }
            ""
    pure (ghAnswer exit out err)

environmentWithout :: [String] -> IO [(String, String)]
environmentWithout names =
    filter ((`notElem` names) . fst) <$> getEnvironment

{- | Runs the process with INPUT on its stdin, and returns its exit code,
stdout and stderr. Writer and stderr reader run beside the stdout reader, so
no full pipe stalls the process; both are awaited and their failures
rethrown, and killed when this fails first.
-}
readProcessBytes ::
    CreateProcess -> ByteString -> IO (ExitCode, ByteString, ByteString)
readProcessBytes process input = do
    (inRead, inWrite) <- createPipe
    (outRead, outWrite) <- createPipe
    (errRead, errWrite) <- createPipe
    (_, _, _, handle) <-
        createProcess
            process
                { std_in = UseHandle inRead
                , std_out = UseHandle outWrite
                , std_err = UseHandle errWrite
                , -- Else the child holds its stdin's write end too, and
                  -- never reads to its end.
                  close_fds = True
                }
    beside (ByteString.hPut inWrite input >> hClose inWrite) $ \awaitWritten ->
        beside (ByteString.hGetContents errRead) $ \awaitErr -> do
            out <- ByteString.hGetContents outRead
            awaitWritten
            errBytes <- awaitErr
            exit <- waitForProcess handle
            pure (exit, out, errBytes)

{- | Runs ACTION on a thread of its own while USE runs, which gets the wait
for ACTION's result, its failure rethrown. The thread never outlives USE.
-}
beside :: IO a -> (IO a -> IO b) -> IO b
beside action use =
    bracket
        ( do
            result <- newEmptyMVar
            thread <-
                forkIOWithUnmask
                    (\unmask -> try @SomeException (unmask action) >>= putMVar result)
            pure (thread, result)
        )
        (killThread . fst)
        (\(_, result) -> use (either throwIO pure =<< readMVar result))

detectIn :: FilePath -> IO ()
detectIn dir =
    readTree dir >>= \case
        Left failure -> exitWithLine 1 failure
        Right tree -> Lazy.putStr (render (detect tree))

setUtf8 :: IO ()
setUtf8 = do
    setLocaleEncoding utf8
    -- ROUNDTRIP keeps a path's bytes that are not UTF-8 (PEP 383), as in the
    -- kernel's runArgvIO.
    setFileSystemEncoding =<< IO.mkTextEncoding "UTF-8//ROUNDTRIP"
    traverse_ (`hSetEncoding` utf8) [stdout, stderr]

exitWithLine :: Int -> Text -> IO a
exitWithLine code line = TextIO.hPutStrLn stderr line >> exitWith (ExitFailure code)

{- | The tree of DIR's whole work tree, so a DIR below its root reports the
same as the root: @ls-files@ lists only the paths under DIR, relative to it.
-}
readTree :: FilePath -> IO (Either Text Tree)
readTree dir =
    workTreeRoot dir >>= \case
        Left failure -> pure (Left failure)
        Right root ->
            trackedFiles root
                >>= traverse (\paths -> treeFrom paths <$> readWanted root paths)

-- | @git -C DIR rev-parse --show-toplevel@, its one line without the newline.
workTreeRoot :: FilePath -> IO (Either Text FilePath)
workTreeRoot dir =
    git dir ["rev-parse", "--show-toplevel"]
        >>= traverse (\out -> decodePath (fromMaybe out (ByteString.stripSuffix "\n" out)))

{- | @git -C ROOT ls-files -z@: NUL-separated, so git quotes no path, each
decoded as the file system's encoding decodes a path.
-}
trackedFiles :: FilePath -> IO (Either Text [RepoPath])
trackedFiles root =
    git root ["ls-files", "-z"]
        >>= traverse (fmap (mapMaybe repoPath) . traverse decodePath . ByteString.split 0)

-- | @git -C DIR ARGS@: its stdout, or one line of ours when it fails.
git :: FilePath -> [String] -> IO (Either Text ByteString)
git dir args = do
    (outRead, outWrite) <- createPipe
    (errRead, errWrite) <- createPipe
    (_, _, _, process) <-
        createProcess
            (proc "git" ("-C" : dir : args))
                { std_out = UseHandle outWrite
                , std_err = UseHandle errWrite
                }
    -- One pipe after the other: git writes to stderr only when it fails,
    -- and then before any output.
    out <- ByteString.hGetContents outRead
    err <- ByteString.hGetContents errRead
    waitForProcess process >>= \case
        ExitSuccess -> pure (Right out)
        ExitFailure code -> pure (Left (gitFailure dir args code err))

decodePath :: ByteString -> IO FilePath
decodePath bytes = do
    encoding <- getFileSystemEncoding
    ByteString.useAsCStringLen bytes (Foreign.peekCStringLen encoding)

-- | One line of our own: git's stderr can run to several.
gitFailure :: FilePath -> [String] -> Int -> ByteString -> Text
gitFailure dir args code err =
    "upgrader-detect: git "
        <> Text.pack (unwords (take 1 args))
        <> " failed in "
        <> Text.pack dir
        <> " (exit "
        <> Text.pack (show code)
        <> ")"
        <> case Text.lines (decodeUtf8Lenient err) of
            reason : _ -> ": " <> reason
            [] -> ""

{- | The files some marker looks into. One that cannot be read, such as a
tracked file deleted from the work tree, a dangling symlink or a submodule's
directory, is left unread: it has no content to match.
-}
readWanted :: FilePath -> [RepoPath] -> IO [(RepoPath, ByteString)]
readWanted dir paths =
    rights <$> traverse readOne (filter wantsContent paths)
  where
    readOne path =
        fmap (path,)
            <$> try @IOException (ByteString.readFile (dir </> toFilePath path))
