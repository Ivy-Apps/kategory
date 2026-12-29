{- | The @agent-context@ command. Exit codes, as @diff@'s: 0 the same, 1 a
difference or a finding, 2 an error.
-}
module Main (main) where

import AgentContext.Canonical (StorePath (..))
import AgentContext.Delivery qualified as Delivery
import AgentContext.Drift (driftText, match)
import AgentContext.Expected qualified as Expected
import AgentContext.Lock (Lock)
import AgentContext.Lock qualified as Lock
import AgentContext.Manifest (Manifest)
import AgentContext.Manifest qualified as Manifest
import AgentContext.Print qualified as Print
import AgentContext.Record qualified as Record
import AgentContext.Report (render, report)
import Control.Arrow ((&&&))
import Control.Exception (
    SomeAsyncException (..),
    SomeException (..),
    catch,
    displayException,
    fromException,
    throwIO,
 )
import Control.Monad (join)
import Data.Bifunctor (first)
import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty, nonEmpty, some1)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import Data.Text.IO qualified as Text
import Options.Applicative
import System.Directory (doesDirectoryExist, listDirectory)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (Handle, hFlush, hSetEncoding, stderr, stdout, utf8)
import System.IO.Error (tryIOError)

main :: IO ()
main = do
    hSetEncoding stdout utf8
    hSetEncoding stderr utf8
    -- Flushed here: a lock cut short by a full disk must not exit 0.
    exitWith =<< (run <* hFlush stdout) `catch` failed
  where
    -- The help text ends the parser with an exit code, and is flushed too.
    run = join (customExecParser (prefs showHelpOnEmpty) cli) `catch` pure

{- | GHC exits 1 on an exception, which here means a difference. An interrupt
passes on.
-}
failed :: SomeException -> IO ExitCode
failed e@(SomeException inner)
    | Just (SomeAsyncException _) <- fromException e = throwIO e
    | otherwise = refused (Text.pack (displayException inner))

refused :: Text -> IO a
refused why = do
    -- The exit code holds even when the reason cannot be written.
    _ <- tryIOError (Text.hPutStrLn stderr ("agent-context: " <> why))
    exitWith (ExitFailure 2)

cli :: ParserInfo (IO ExitCode)
cli =
    info
        (commands <**> helper)
        ( progDesc "Fingerprint and compare the texts each agent receives"
            <> failureCode 2
        )

commands :: Parser (IO ExitCode)
commands =
    hsubparser
        ( subcommand
            "lock"
            "Print the lock of a manifest's texts, and on stderr each\
            \ installed file that is not its texts"
            (lock <$> file "MANIFEST")
            <> subcommand
                "diff"
                "Print what changed between two locks. An empty OLD has no texts"
                (diff <$> file "OLD" <*> file "NEW")
            <> subcommand
                "split"
                "Print each text that did not arrive as often as it should in a\
                \ captured request, each that has no place there, and each name\
                \ with no capture. EXPECTED says where a client may differ"
                (split <$> file "MANIFEST" <*> file "EXPECTED" <*> some (file "CAPTURE"))
            <> subcommand
                "record"
                "Print the lock of the client's own texts and tools in one\
                \ flavor's captured requests"
                (record <$> file "MANIFEST" <*> some1 (file "CAPTURE"))
            <> subcommand
                "drift"
                "Print how the committed records of a client differ from the ones\
                \ built now, a file per flavor in each dir, in the name of CHECK"
                ( drift
                    <$> strArgument (metavar "CHECK")
                    <*> file "COMMITTED_DIR"
                    <*> file "BUILT_DIR"
                )
            <> subcommand
                "print"
                "Print a captured request whole, each part under its owner"
                (print' <$> file "MANIFEST" <*> file "CAPTURE")
        )
  where
    file = strArgument . metavar
    subcommand name about parser =
        command name (info parser (progDesc about <> failureCode 2))

lock :: FilePath -> IO ExitCode
lock file = do
    manifest <- readManifest file
    stores <- Map.traverseWithKey readStore (Manifest.storePathsNamed manifest)
    (built, findings) <-
        orRefuse file (first Manifest.refusalText (Manifest.build manifest stores))
    ByteString.putStr (Lock.write built)
    found stderr (map Manifest.findingText findings)
  where
    readStore (StorePath path) place =
        (place,) . first (Text.pack . displayException)
            <$> tryIOError (stored (Text.unpack path))
    stored path =
        doesDirectoryExist path >>= \case
            True ->
                Manifest.Folder
                    <$> (traverse ByteString.readFile =<< filesIn path)
            False -> Manifest.File <$> ByteString.readFile path

diff :: FilePath -> FilePath -> IO ExitCode
diff oldFile newFile = do
    (old, new) <- readLocks oldFile newFile
    case nonEmpty (report old new) of
        Nothing -> pure ExitSuccess
        Just entries -> ExitFailure 1 <$ Text.putStr (render entries)

drift :: Text -> FilePath -> FilePath -> IO ExitCode
drift check committedDir builtDir = do
    files <- match <$> filesIn committedDir <*> filesIn builtDir
    records <- traverse (traverse (uncurry readLocks)) files
    found stdout . Map.elems . Map.mapMaybeWithKey (driftText check) $ records

-- | The paths of a folder's files, by name.
filesIn :: FilePath -> IO (Map FilePath FilePath)
filesIn dir = Map.fromList . map (id &&& (dir </>)) <$> listDirectory dir

-- | The old lock and the new one. An empty old file has no texts.
readLocks :: FilePath -> FilePath -> IO (Lock, Lock)
readLocks oldFile newFile = do
    oldBytes <- ByteString.readFile oldFile
    old <-
        if ByteString.null oldBytes then pure Lock.empty else lockIn oldFile oldBytes
    new <- lockIn newFile =<< ByteString.readFile newFile
    pure (old, new)
  where
    lockIn :: FilePath -> ByteString.ByteString -> IO Lock
    lockIn file = orRefuse file . first Lock.refusalText . Lock.parse

split :: FilePath -> FilePath -> [FilePath] -> IO ExitCode
split manifestFile expectedFile files = do
    manifest <- readManifest manifestFile
    expected <-
        orRefuse expectedFile . Expected.parse =<< ByteString.readFile expectedFile
    (captured, problems) <-
        unzip <$> traverse (problemsIn manifest expected.deviations) files
    let names = Map.fromListWith (<>) captured
    found stdout $
        concat problems
            <> map Expected.problemText (Expected.nameProblems expected manifest names)
  where
    problemsIn manifest deviations file = do
        (flavor, name, result) <- readSplit manifest deviations file
        pure
            ( (flavor, Set.singleton name)
            , map (Delivery.problemText flavor name) result.problems
            )

record :: FilePath -> NonEmpty FilePath -> IO ExitCode
record manifestFile files = do
    manifest <- readManifest manifestFile
    built <- Record.build <$> traverse (readSplit manifest mempty) files
    ByteString.putStr . Lock.write
        =<< either (refused . Record.refusalText) pure built
    pure ExitSuccess

print' :: FilePath -> FilePath -> IO ExitCode
print' manifestFile file = do
    manifest <- readManifest manifestFile
    (flavor, name, result) <- readSplit manifest mempty file
    Text.putStr (Print.render flavor name result)
    pure ExitSuccess

-- | Prints a line each, and gives the exit code for them.
found :: Handle -> [Text] -> IO ExitCode
found handle ls = do
    traverse_ (Text.hPutStrLn handle) ls
    pure (if null ls then ExitSuccess else ExitFailure 1)

readSplit ::
    Manifest Text ->
    Map Lock.Name Expected.Deviation ->
    FilePath ->
    IO (Lock.Flavor, Lock.Name, Delivery.Split)
readSplit manifest deviations file = do
    bytes <- ByteString.readFile file
    orRefuse file . first Delivery.refusalText $ do
        capture <- Delivery.parse bytes
        (capture.flavor,capture.name,) <$> Delivery.split manifest deviations capture

-- | The manifest with every file it names read.
readManifest :: FilePath -> IO (Manifest Text)
readManifest file =
    traverse readText
        =<< orRefuse file . first Manifest.refusalText . Manifest.parse
        =<< ByteString.readFile file
  where
    readText path =
        orRefuse path . first (const "not UTF-8") . decodeUtf8'
            =<< ByteString.readFile path

-- | Ends the program with exit code 2 on a refusal, naming the file.
orRefuse :: FilePath -> Either Text a -> IO a
orRefuse file = either (refused . ((Text.pack file <> ": ") <>)) pure
