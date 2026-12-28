{- | The effects of @rules-check@, which holds a Deslop rule set to its word.

@rules-check faults DIR@: plants each fault of @DIR/deslop/faults.yaml@ in a
temp tree of its own, and runs the rules of @DIR/deslop/rules@ on it.

@rules-check alive DIR@: asks Deslop whether each pattern of those rules names
a module, on a copy of the files git lists below DIR.

@rules-check samples BASE@: compares the frozen event samples of the commit BASE
with those of HEAD, in the repository of the working directory.

Exit 0 when the set is sound, 1 with a line per problem, 2 when it could not
run: git or deslop is missing, BASE is no commit, or a file does not parse.
-}
module App.RulesCheck.Shell (runRulesCheck) where

import App.Cli (decodePath, exitWithLine, readProcessBytes, setUtf8)
import App.RulesCheck.Alive (aliveProblems, askingBook, questions)
import App.RulesCheck.Book (Book (..), DeslopRun, Rule (..), parseRun)
import App.RulesCheck.Faults (
    FaultSet (..),
    TreePath (toFilePath),
    faultProblems,
    planted,
    unplanted,
 )
import App.RulesCheck.Samples (
    Golden (..),
    droppedVersions,
    goldenIn,
    goneLines,
    samplesIn,
    skippedLines,
 )
import Control.Exception (IOException, displayException, try)
import Control.Monad (filterM)
import Control.Monad.Trans.State.Strict (StateT (..), evalStateT)
import Data.Aeson (FromJSON)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Char (isControl)
import Data.Foldable (for_, traverse_)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Text.IO qualified as TextIO
import Data.Yaml qualified as Yaml
import System.Directory (
    createDirectoryIfMissing,
    doesFileExist,
    listDirectory,
 )
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (splitDirectories, takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (proc)

runRulesCheck :: IO ()
runRulesCheck = do
    setUtf8
    getArgs >>= \case
        ["faults", dir] -> report (checkFaults dir)
        ["alive", dir] -> report (checkAlive dir)
        ["samples", base] -> report (checkSamples base)
        _ -> exitWithLine 2 "usage: rules-check (faults | alive) DIR | samples BASE"

-- | Prints the problems a check found, or why it could not run.
report :: IO [Text] -> IO ()
report check =
    try @IOException check >>= \case
        Left failure -> exitWithLine 2 . printable . Text.pack . displayException $ failure
        Right [] -> pure ()
        Right problems -> do
            traverse_ printLine problems
            exitWith (ExitFailure 1)

printLine :: Text -> IO ()
printLine = TextIO.putStrLn . printable

{- | Each line behind our name, a control character escaped: the text can come
from a pull request, and no line of it may read as a GitHub workflow command.
The runner takes @::command::@ at the start of a line, and its older form
@##[command]@ anywhere in one, so that form is broken up.
-}
printable :: Text -> Text
printable =
    Text.intercalate "\n"
        . map (("rules-check: " <>) . Text.replace "##[" "##\\[" . Text.concatMap escaped)
        . Text.lines
  where
    escaped char
        | isControl char = Text.pack . drop 1 . init . show $ char
        | otherwise = Text.singleton char

checkFaults :: FilePath -> IO [Text]
checkFaults dir = do
    rules <- readRules dir
    set <- readYaml (dir </> "deslop/faults.yaml")
    clean <- checkTree (unplanted set)
    runs <-
        traverse (\fault -> (fault,) <$> checkTree (planted set fault)) set.faults
    pure (faultProblems (map (.id) rules) clean runs)
  where
    checkTree :: Map TreePath Text -> IO DeslopRun
    checkTree files = deslopOn $ \root -> do
        for_ (Map.toList files) $ \(path, text) ->
            writeBelow root path.toFilePath (encodeUtf8 text)
        config <- filterM (doesFileExist . (dir </>)) ["deslop/nix.yaml"]
        books <- ruleFiles dir
        traverse_ (copyBelow dir root) (config <> books)

checkAlive :: FilePath -> IO [Text]
checkAlive dir = do
    asked <- questions <$> readRules dir
    files <- filterM (doesFileExist . (dir </>)) =<< listedFiles dir
    run <- deslopOn $ \root -> do
        traverse_
            (copyBelow dir root)
            (filter (notElem "deslop" . splitDirectories) files)
        writeBelow root "deslop/rules/alive.yaml" . Yaml.encode . askingBook $ asked
    pure (aliveProblems asked run)

checkSamples :: String -> IO [Text]
checkSamples base = do
    commit <-
        git
            "."
            ["rev-parse", "--verify", "--end-of-options", base <> "^{commit}"]
            ""
    old <- goldenAt . Text.unpack . Text.strip . decodeUtf8Lenient $ commit
    new <- goldenAt "HEAD"
    changelog <-
        maybe (refused "HEAD: there is no golden/CHANGELOG.md") pure new.changelog
    dropped <- parsed "HEAD" . droppedVersions . decodeUtf8Lenient $ changelog
    oldSamples <- parsed base (samplesIn old)
    newSamples <- parsed "HEAD" (samplesIn new)
    traverse_ printLine (skippedLines dropped oldSamples newSamples)
    pure (goneLines dropped oldSamples newSamples)
  where
    goldenAt commit = do
        files <- git "." ["ls-tree", "-r", "-z", "--full-tree", commit] ""
        let ids = goldenIn . map treeFile . nulSeparated $ files
        blobsOf =<< parsed commit ids
    -- @mode type id\<TAB>path@. No --format: git quotes a path in one, despite -z.
    treeFile entry =
        let (object, path) = Char8.break (== '\t') entry
         in ( decodeUtf8Lenient (ByteString.drop 1 path)
            , BlobId (Char8.takeWhileEnd (/= ' ') object)
            )
    parsed commit = either (refused . ((commit <> ": ") <>) . Text.unpack) pure

-- | The name git gives a blob, in hex.
newtype BlobId = BlobId {hex :: ByteString}

-- | Each blob in place of its id, read by one git: a commit holds hundreds.
blobsOf :: (Traversable t) => t BlobId -> IO (t ByteString)
blobsOf ids = do
    out <-
        git "." ["cat-file", "--batch=%(objectsize)"] (foldMap ((<> "\n") . (.hex)) ids)
    maybe (refused "git cat-file: a blob is missing") pure $
        evalStateT (traverse (const (StateT nextBlob)) ids) out

{- | The first blob of git's answer, and the rest. A blob stands between its size
and a newline; a missing one has its id and a word there instead.
-}
nextBlob :: ByteString -> Maybe (ByteString, ByteString)
nextBlob out = do
    (size, afterSize) <- Char8.readInt out
    ('\n', body) <- Char8.uncons afterSize
    pure (ByteString.drop 1 <$> ByteString.splitAt size body)

readRules :: FilePath -> IO [Rule]
readRules dir =
    foldMap (.rules) <$> (traverse (readYaml @Book . (dir </>)) =<< ruleFiles dir)

-- | The rule books of DIR, as paths below it: each file, whatever its name, as Deslop does.
ruleFiles :: FilePath -> IO [FilePath]
ruleFiles dir =
    map ("deslop/rules" </>) . sort <$> listDirectory (dir </> "deslop/rules")

{- | A warning fails too: on a key given twice the last one wins, so a rule
could lose what it forbids in silence.
-}
readYaml :: (FromJSON a) => FilePath -> IO a
readYaml path =
    Yaml.decodeFileWithWarnings path >>= \case
        Left failure -> unread (Yaml.prettyPrintParseException failure)
        Right ([], value) -> pure value
        Right (warnings, _) -> unread (show warnings)
  where
    unread why = refused (path <> ": " <> why)

{- | What git tracks or would add below DIR, as paths below it: Deslop skips an
ignored file, so a leftover must not make a pattern look alive.
-}
listedFiles :: FilePath -> IO [FilePath]
listedFiles dir =
    traverse decodePath . nulSeparated
        =<< git
            dir
            [ "ls-files"
            , "-z"
            , "--cached"
            , "--others"
            , "--exclude-standard"
            , "--deduplicate"
            ]
            ""

nulSeparated :: ByteString -> [ByteString]
nulSeparated = filter (not . ByteString.null) . ByteString.split 0

-- | @git -C DIR ARGS@ with INPUT on its stdin: its stdout. A failure throws.
git :: FilePath -> [String] -> ByteString -> IO ByteString
git dir args input = do
    (exit, out, err) <- readProcessBytes (proc "git" ("-C" : dir : args)) input
    case exit of
        ExitSuccess -> pure out
        ExitFailure _ ->
            refused . unwords $
                ["git"] <> take 1 args <> ["failed:", Text.unpack (decodeUtf8Lenient err)]

-- | Ends the check as one that could not run.
refused :: String -> IO a
refused = ioError . userError

-- | Deslop's run on a temp tree that FILL writes.
deslopOn :: (FilePath -> IO ()) -> IO DeslopRun
deslopOn fill = withSystemTempDirectory "rules-check" $ \root -> do
    fill root
    (_, out, err) <- readProcessBytes (proc "deslop" ["check", root]) ""
    pure (parseRun (decodeUtf8Lenient out) (decodeUtf8Lenient err))

copyBelow :: FilePath -> FilePath -> FilePath -> IO ()
copyBelow from to path = writeBelow to path =<< ByteString.readFile (from </> path)

writeBelow :: FilePath -> FilePath -> ByteString -> IO ()
writeBelow root path bytes = do
    createDirectoryIfMissing True . takeDirectory $ root </> path
    ByteString.writeFile (root </> path) bytes
