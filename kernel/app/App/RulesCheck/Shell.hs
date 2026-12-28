{- | The effects of @rules-check@, which holds a Deslop rule set to its word.

@rules-check faults DIR@: plants each fault of @DIR/deslop/faults.yaml@ in a
temp tree of its own, and runs the rules of @DIR/deslop/rules@ on it.

@rules-check alive DIR@: asks Deslop whether each pattern of those rules names
a module, on a copy of the files git lists below DIR.

Exit 0 when the set is sound, 1 with a line per problem, 2 when it could not
run: git or deslop is missing, or a file does not parse.
-}
module App.RulesCheck.Shell (runRulesCheck) where

import App.RulesCheck.Alive (aliveProblems, askingBook, questions)
import App.RulesCheck.Book (Book (..), DeslopRun, Rule (..), parseRun)
import App.RulesCheck.Faults (
    FaultSet (..),
    TreePath (toFilePath),
    faultProblems,
    planted,
    unplanted,
 )
import App.Upgrader.Cli (decodePath, exitWithLine, readProcessBytes, setUtf8)
import Control.Exception (IOException, displayException, try)
import Control.Monad (filterM)
import Data.Aeson (FromJSON)
import Data.ByteString qualified as ByteString
import Data.Char (isControl)
import Data.Foldable (for_, traverse_)
import Data.List (isSuffixOf, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Text.IO qualified as TextIO
import Data.Yaml qualified as Yaml
import System.Directory (
    copyFile,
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
        _ -> exitWithLine 2 "usage: rules-check (faults | alive) DIR"

-- | Prints the problems a check found, or why it could not run.
report :: IO [Text] -> IO ()
report check =
    try @IOException check >>= \case
        Left failure -> exitWithLine 2 (printable (Text.pack (displayException failure)))
        Right [] -> pure ()
        Right problems -> do
            traverse_ (TextIO.putStrLn . printable) problems
            exitWith (ExitFailure 1)

{- | Each line behind our name, a control character escaped: the text can come
from a pull request, and no line of it may read as a GitHub workflow command.
-}
printable :: Text -> Text
printable =
    Text.intercalate "\n"
        . map (("rules-check: " <>) . Text.concatMap escaped)
        . Text.lines
  where
    escaped char
        | isControl char = Text.pack (drop 1 (init (show char)))
        | otherwise = Text.singleton char

checkFaults :: FilePath -> IO [Text]
checkFaults dir = do
    rules <- readRules dir
    set <- readYaml (dir </> "deslop/faults.yaml")
    clean <- checkTree (unplanted set)
    runs <-
        traverse (\fault -> (fault,) <$> checkTree (planted set fault)) set.faults
    pure (faultProblems (Set.fromList (map (.id) rules)) clean runs)
  where
    checkTree :: Map TreePath Text -> IO DeslopRun
    checkTree files = inTempTree $ \root -> do
        for_ (Map.toList files) $ \(path, text) ->
            writeBelow root path.toFilePath (encodeUtf8 text)
        config <- filterM (doesFileExist . (dir </>)) ["deslop/nix.yaml"]
        books <- ruleFiles dir
        traverse_ (copyBelow dir root) (config <> books)
        deslop root

checkAlive :: FilePath -> IO [Text]
checkAlive dir = do
    asked <- questions <$> readRules dir
    files <- filterM (doesFileExist . (dir </>)) =<< listedFiles dir
    aliveProblems asked
        <$> inTempTree
            ( \root -> do
                traverse_
                    (copyBelow dir root)
                    (filter (notElem "deslop" . splitDirectories) files)
                writeBelow root "deslop/rules/alive.yaml" (Yaml.encode (askingBook asked))
                deslop root
            )

readRules :: FilePath -> IO [Rule]
readRules dir =
    foldMap (.rules) <$> (traverse (readYaml @Book . (dir </>)) =<< ruleFiles dir)

-- | The rule books of DIR, as paths below it.
ruleFiles :: FilePath -> IO [FilePath]
ruleFiles dir =
    map ("deslop/rules" </>) . sort . filter (".yaml" `isSuffixOf`)
        <$> listDirectory (dir </> "deslop/rules")

{- | A warning fails too: on a key given twice the last one wins, so a rule
could lose what it forbids in silence.
-}
readYaml :: (FromJSON a) => FilePath -> IO a
readYaml path =
    Yaml.decodeFileWithWarnings path >>= \case
        Left failure -> refused (Yaml.prettyPrintParseException failure)
        Right ([], value) -> pure value
        Right (warnings, _) -> refused (show warnings)
  where
    refused why = ioError (userError (path <> ": " <> why))

{- | What git tracks or would add below DIR, as paths below it: Deslop skips an
ignored file, so a leftover must not make a pattern look alive.
-}
listedFiles :: FilePath -> IO [FilePath]
listedFiles dir = do
    (exit, out, err) <- readProcessBytes (proc "git" ("-C" : dir : args)) ""
    case exit of
        ExitSuccess ->
            traverse decodePath (filter (not . ByteString.null) (ByteString.split 0 out))
        ExitFailure _ ->
            ioError (userError ("git ls-files: " <> Text.unpack (decodeUtf8Lenient err)))
  where
    args =
        [ "ls-files"
        , "-z"
        , "--cached"
        , "--others"
        , "--exclude-standard"
        , "--deduplicate"
        ]

deslop :: FilePath -> IO DeslopRun
deslop root = do
    (_, out, err) <- readProcessBytes (proc "deslop" ["check", root]) ""
    pure (parseRun (decodeUtf8Lenient out) (decodeUtf8Lenient err))

inTempTree :: (FilePath -> IO a) -> IO a
inTempTree = withSystemTempDirectory "rules-check"

copyBelow :: FilePath -> FilePath -> FilePath -> IO ()
copyBelow from to path = do
    createDirectoryIfMissing True (takeDirectory (to </> path))
    copyFile (from </> path) (to </> path)

writeBelow :: FilePath -> FilePath -> ByteString.ByteString -> IO ()
writeBelow root path bytes = do
    createDirectoryIfMissing True (takeDirectory (root </> path))
    ByteString.writeFile (root </> path) bytes
