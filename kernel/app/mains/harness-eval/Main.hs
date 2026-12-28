{- | The @harness-eval@ command. @report@ compares an eval run with the baseline
on main, or saves it as the new baseline. @check@ proves with no model that each
case of a suite grades its own acts as it lists them.

Exit 0 when it compared, saved or found no problem, 1 when a file is missing or
broken or a case has a problem, 2 on bad usage, 3 when the runs cannot be compared or the run is not fit to be saved.
-}
module Main (main) where

import Control.Applicative (optional, (<|>))
import Control.Exception (bracketOnError, displayException, tryJust)
import Control.Monad (filterM, guard, unless, when)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Options.Applicative qualified as Optparse
import Processes.Evals.Api
import System.Directory (
    doesDirectoryExist,
    doesFileExist,
    listDirectory,
    removeFile,
    renameFile,
 )
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (
    dropTrailingPathSeparator,
    takeDirectory,
    takeFileName,
    (</>),
 )
import System.IO (
    Handle,
    hClose,
    openBinaryTempFileWithDefaultPermissions,
    stderr,
    stdout,
 )
import System.IO.Error (isDoesNotExistError, tryIOError)

main :: IO ()
main =
    Optparse.execParser command >>= runExceptT >>= \case
        Right text -> put stdout text
        Left (Refused text) -> put stdout text *> exitWith (ExitFailure 3)
        Left (BadUsage text) -> put stderr text *> exitWith (ExitFailure 2)
        Left (Broken text) -> put stderr text *> exitWith (ExitFailure 1)

data Report = Report
    { suite :: FilePath
    , run :: FilePath
    , baseline :: FilePath
    , action :: Action
    }

data Action
    = Save
    | -- | With the run of the branch's start, once a first comparison asked for it.
      Compare (Maybe FilePath)

-- | Why the command did not do what it was asked.
data Stop = Broken Text | BadUsage Text | Refused Text

command :: Optparse.ParserInfo (ExceptT Stop IO Text)
command =
    Optparse.info
        ( Optparse.hsubparser (reportCommand <> checkCommand)
            Optparse.<**> Optparse.helper
        )
        ( Optparse.progDesc "Judge an eval run, or check the cases of a suite"
            <> Optparse.failureCode 2
        )
  where
    reportCommand =
        Optparse.command "report" . Optparse.info (answer <$> reportOptions) $
            Optparse.progDesc "Compare a run with the baseline, or save it as the baseline"
    checkCommand =
        Optparse.command "check" . Optparse.info (check <$> suiteFolder) $
            Optparse.progDesc
                "Grade each act a case lists, and name each one graded otherwise"
    suiteFolder =
        Optparse.strArgument
            (Optparse.metavar "DIR" <> Optparse.help "The suite's folder of cases")

reportOptions :: Optparse.Parser Report
reportOptions =
    Report
        <$> path "suite" "DIR" "The suite's folder of cases, named as the run's suite"
        <*> path "run" "DIR" "The run's folder, which holds its run.json"
        <*> path "baseline" "FILE" "The baseline to compare with, or to write"
        <*> (save <|> Compare <$> optional start)
  where
    save =
        Optparse.flag'
            Save
            ( Optparse.long "save"
                <> Optparse.help "Write the run to the baseline, compare nothing"
            )
    start = path "start" "FILE" "The run of the branch's start, to confirm a change"
    path name metavar help =
        Optparse.strOption
            (Optparse.long name <> Optparse.metavar metavar <> Optparse.help help)

answer :: Report -> ExceptT Stop IO Text
answer wanted = do
    now <- readRun (wanted.run </> "run.json")
    when (now.suite /= suite) . throwE . BadUsage $ otherSuite now.suite
    case wanted.action of
        Save -> do
            fit <- except (first notFit (savable now))
            orBroken (replaceWhole wanted.baseline (encodeUtf8 (encodeRun fit)))
            pure ("saved " <> Text.pack wanted.baseline <> "\n")
        Compare startFile -> do
            baseline <- readRunIfAny wanted.baseline
            start <- traverse readRun startFile
            except (compared wanted.run Runs {now, baseline, start})
  where
    suite =
        SuiteName . Text.pack . takeFileName . dropTrailingPathSeparator $ wanted.suite
    notFit reason = Refused ("not saved: " <> reasonText "the baseline" reason <> "\n")
    otherSuite (SuiteName name) =
        "--suite is "
            <> Text.pack wanted.suite
            <> ", but the run is of "
            <> name
            <> "\n"

-- | The report, refused when it only says why the runs cannot be compared.
compared :: FilePath -> Runs -> Either Stop Text
compared out runs = case result of
    CannotCompare _ -> Left (Refused text)
    NotSignificant -> Right text
    Significant _ -> Right text
    Unconfirmed _ _ -> Right text
    Confirmed _ -> Right text
  where
    result = outcome runs
    text = report out runs result

check :: FilePath -> ExceptT Stop IO Text
check suite = do
    cases <- readCaseFiles suite
    case foldMap problems cases of
        [] -> pure ("cases checked: " <> Text.pack (show (length cases)) <> "\n")
        found -> throwE (Broken (Text.unlines found))
  where
    problems (CaseId name, bytes) = map ((name <> ": ") <>) (caseProblems bytes)

-- * Files

-- | Each @case.json@ of the suite, one folder a case, under the folder's name.
readCaseFiles :: FilePath -> ExceptT Stop IO (NonEmpty (CaseId, ByteString))
readCaseFiles suite = do
    isFolder <- orBroken (doesDirectoryExist suite)
    unless isFolder . throwE $ misused "no such folder"
    names <-
        orBroken (listDirectory suite >>= filterM (doesFileExist . caseFile) . sort)
    maybe
        (throwE (misused "it holds no case"))
        (traverse readNamed)
        (nonEmpty names)
  where
    caseFile name = suite </> name </> "case.json"
    readNamed name =
        (CaseId (Text.pack name),) <$> orBroken (ByteString.readFile (caseFile name))
    misused why = BadUsage (Text.pack suite <> ": " <> why <> "\n")

readRun :: FilePath -> ExceptT Stop IO Run
readRun file = readRunIfAny file >>= maybe (throwE missing) pure
  where
    missing = Broken (Text.pack file <> ": no such file\n")

readRunIfAny :: FilePath -> ExceptT Stop IO (Maybe Run)
readRunIfAny file = do
    found <-
        orBroken (tryJust (guard . isDoesNotExistError) (ByteString.readFile file))
    traverse (except . first broken . parseRun) (either (const Nothing) Just found)
  where
    broken why = Broken (Text.pack file <> ": " <> why <> "\n")

parseRun :: ByteString -> Either Text Run
parseRun bytes = do
    text <- first (Text.pack . displayException) (decodeUtf8' bytes)
    first badRunText (decodeRun text)

{- | Replace the file by a rename, so a write that fails leaves the old one
whole. The new one is in the same folder: a rename stays on one file system.
-}
replaceWhole :: FilePath -> ByteString -> IO ()
replaceWhole file bytes =
    bracketOnError
        ( openBinaryTempFileWithDefaultPermissions
            (takeDirectory file)
            (takeFileName file <> ".tmp")
        )
        (\(temp, handle) -> hClose handle *> removeFile temp)
        ( \(temp, handle) ->
            ByteString.hPut handle bytes *> hClose handle *> renameFile temp file
        )

orBroken :: IO a -> ExceptT Stop IO a
orBroken = ExceptT . fmap (first said) . tryIOError
  where
    said failure = Broken (Text.pack (displayException failure) <> "\n")

-- | In UTF-8, whatever the locale.
put :: Handle -> Text -> IO ()
put handle = ByteString.hPut handle . encodeUtf8
