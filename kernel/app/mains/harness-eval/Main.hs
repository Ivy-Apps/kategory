{- | The @harness-eval@ command. @report@ grades an eval run and compares it
with the baseline on main, or saves it as the new baseline. @check@ proves with
no model that each case of a suite grades its own acts as it lists them.
@reviews@ holds the same for the review eval: @report@ judges a run by its bar,
@check@ proves each pair's words on its own sentences, and @trials@ lists what
a full run reviews.

Exit 0 when it compared, saved or found no problem, 1 when a file is missing or
broken or a case has a problem, 2 on bad usage, 3 when the runs cannot be
compared, the run is not fit to be saved or a review run has no verdict. A
review run that fails its bar exits 0: that is a result.
-}
module Main (main) where

import Control.Applicative (optional, (<|>))
import Control.Exception (bracketOnError, displayException, tryJust)
import Control.Monad (filterM, guard, unless)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (fold, traverse_)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Options.Applicative qualified as Optparse
import Processes.Evals.Api
import System.Directory (
    canonicalizePath,
    doesDirectoryExist,
    doesFileExist,
    listDirectory,
    removeFile,
    renameFile,
 )
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (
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
        ( Optparse.hsubparser (reportCommand <> checkCommand <> reviewsCommand)
            Optparse.<**> Optparse.helper
        )
        ( Optparse.progDesc "Judge an eval run, or check the cases of a suite"
            <> Optparse.failureCode 2
        )
  where
    reportCommand =
        subcommand
            "report"
            (answer <$> reportOptions)
            "Compare a run with the baseline, or save it as the baseline"
    checkCommand =
        subcommand
            "check"
            (check <$> suiteFolder)
            "Grade each act a case lists, and name each one graded otherwise"
    reviewsCommand =
        subcommand
            "reviews"
            (Optparse.hsubparser reviews)
            "Judge a run of the review eval, or check its pairs"

-- | The commands of the review eval.
reviews :: Optparse.Mod Optparse.CommandFields (ExceptT Stop IO Text)
reviews =
    subcommand
        "report"
        (reviewsReport <$> reviewsOptions)
        "Judge a run by its bar, write its run.json and report.md, print its page"
        <> subcommand
            "check"
            (reviewsCheck <$> suiteFolder)
            "Check each pair's words on its own two sentences"
        <> subcommand
            "trials"
            (reviewsTrials <$> suiteFolder)
            "Print the trials of a full run as JSON, for a GitHub matrix"

-- | A command by its name, with what its help says of it.
subcommand ::
    String -> Optparse.Parser a -> String -> Optparse.Mod Optparse.CommandFields a
subcommand name parser = Optparse.command name . Optparse.info parser . Optparse.progDesc

suiteFolder :: Optparse.Parser FilePath
suiteFolder =
    Optparse.strArgument
        (Optparse.metavar "DIR" <> Optparse.help "The suite's folder of cases")

reportOptions :: Optparse.Parser Report
reportOptions =
    Report
        <$> path "suite" "DIR" "The suite's folder of cases"
        <*> path
            "run"
            "DIR"
            "The run's folder: its meta.json, and CASE/TRIAL/act.jsonl for each turn"
        <*> path "baseline" "FILE" "The baseline to compare with, or to write"
        <*> (save <|> Compare <$> optional start)
  where
    path = pathOption
    save =
        Optparse.flag'
            Save
            ( Optparse.long "save"
                <> Optparse.help "Write the run to the baseline, compare nothing"
            )
    start = path "start" "FILE" "The run of the branch's start, to confirm a change"

data ReviewsReport = ReviewsReport
    { cases :: FilePath
    , run :: FilePath
    , against :: Maybe FilePath
    }

reviewsOptions :: Optparse.Parser ReviewsReport
reviewsOptions =
    ReviewsReport
        <$> pathOption "cases" "DIR" "The folder of pairs"
        <*> pathOption
            "run"
            "DIR"
            "The run's folder: its meta.json, and PAIR/bug|twin/TRIAL/ with review.json and trial.json"
        <*> optional
            ( pathOption
                "against"
                "DIR"
                "An earlier run's folder: its meta.json and run.json, and the trial.json of each trial"
            )

pathOption :: String -> String -> String -> Optparse.Parser FilePath
pathOption name metavar help =
    Optparse.strOption
        (Optparse.long name <> Optparse.metavar metavar <> Optparse.help help)

answer :: Report -> ExceptT Stop IO Text
answer wanted = do
    suite <- suiteName wanted.suite
    cases <- readCaseFiles wanted.suite
    meta <- readAs readMeta (wanted.run </> "meta.json")
    tried <- traverse (readTrials wanted.run) cases
    now <- except . first uncounted $ countRun suite meta tried
    case wanted.action of
        Save -> do
            fit <- except . first (refused . reasonText "the baseline") . savable $ now
            orBroken . replaceWhole wanted.baseline . encodeUtf8 . encodeRun $ fit
            pure ("saved " <> Text.pack wanted.baseline <> "\n")
        Compare startFile -> do
            baseline <- readRunIfAny wanted.baseline
            start <- traverse readRun startFile
            except (compared wanted.run Runs {now, baseline, start})
  where
    uncounted why = case why of
        AllBroke _ -> refused (uncountedText why)
        Untried _ -> broken wanted.run (uncountedText why)
        NoSession -> broken wanted.run (uncountedText why)
        TwoSessions _ _ -> broken wanted.run (uncountedText why)
    refused why = Refused (undone <> why <> "\n")
    undone = case wanted.action of
        Save -> "not saved: "
        Compare _ -> "cannot compare: "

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
check = checkWith caseProblems

-- | How many cases the suite has, or each problem that this finds in a @case.json@.
checkWith :: (ByteString -> [Text]) -> FilePath -> ExceptT Stop IO Text
checkWith problemsOf suite = do
    cases <- readCaseFiles suite
    let counted = Text.pack . show . length $ cases
    case foldMap problems cases of
        [] -> pure ("cases checked: " <> counted <> "\n")
        found -> throwE . Broken . Text.unlines $ found
  where
    problems (CaseId name, bytes) = map ((name <> ": ") <>) (problemsOf bytes)

-- * The review eval

-- | The run's page, once its files are written. All is read before the first write.
reviewsReport :: ReviewsReport -> ExceptT Stop IO Text
reviewsReport wanted = do
    suite <- suiteName wanted.cases
    cases <- readCaseFiles wanted.cases
    meta <- readReviewMetaIn wanted.run
    onlyFoldersOf wanted.cases (fmap fst cases) wanted.run
    pairs <- traverse (readPair wanted.cases wanted.run) cases
    earlier <- traverse readEarlier wanted.against
    let run = reviewRun suite meta pairs
        report' = reviewReport wanted.run meta run pairs earlier
    writeIn "run.json" (encodeRun run)
    writeIn "report.md" (fullReport report')
    case barVerdict (foldMap pairScore pairs) of
        NoVerdict -> throwE (Refused (runPage report'))
        Pass -> pure (runPage report')
        Fail -> pure (runPage report')
  where
    writeIn name = orBroken . replaceWhole (wanted.run </> name) . encodeUtf8
    readEarlier folder = do
        meta <- readReviewMetaIn folder
        run <- readRun (folder </> "run.json")
        days <- daysOf <$> readUses folder
        pure DatedRun {meta, run, days}
    readReviewMetaIn folder = readAs readReviewMeta (folder </> "meta.json")

reviewsCheck :: FilePath -> ExceptT Stop IO Text
reviewsCheck = checkWith reviewCaseProblems

reviewsTrials :: FilePath -> ExceptT Stop IO Text
reviewsTrials = fmap (trialList . fmap fst) . readCaseFiles

-- * Files

-- | The folder's own name, however its path is typed. Resolving also drops a slash at the end.
suiteName :: FilePath -> ExceptT Stop IO SuiteName
suiteName suite =
    orBroken (canonicalizePath suite) >>= \path ->
        case takeFileName path of
            "" -> throwE (misused suite "a suite needs a folder with a name")
            name -> pure . SuiteName . Text.pack $ name

-- | Each @case.json@ of the suite, one folder a case, under the folder's name.
readCaseFiles :: FilePath -> ExceptT Stop IO (NonEmpty (CaseId, ByteString))
readCaseFiles suite = do
    isFolder <- orBroken (doesDirectoryExist suite)
    unless isFolder . throwE $ misused suite "no such folder"
    names <-
        orBroken
            (listDirectory suite >>= filterM (doesFileExist . caseFileIn suite) . sort)
    maybe
        (throwE (misused suite "it holds no case"))
        (traverse readNamed)
        (nonEmpty names)
  where
    readNamed name =
        fmap (CaseId (Text.pack name),)
            . orBroken
            . ByteString.readFile
            . caseFileIn suite
            $ name

-- | Where the suite keeps the case of this name.
caseFileIn :: FilePath -> FilePath -> FilePath
caseFileIn suite name = suite </> name </> "case.json"

-- | The case's trials in the run's folder, one folder a trial. None when the case has no folder there.
readTrials ::
    FilePath -> (CaseId, ByteString) -> ExceptT Stop IO (CaseId, [Trial])
readTrials run (caseId@(CaseId name), caseFile) =
    (caseId,)
        <$> (foldersIn (run </> Text.unpack name) >>= traverse (readTrial caseFile))

-- | The paths of the folders in this one, sorted. None when it is not there.
foldersIn :: FilePath -> ExceptT Stop IO [FilePath]
foldersIn folder = do
    entries <- fold <$> ifThere (listDirectory folder)
    orBroken . filterM doesDirectoryExist . map (folder </>) . sort $ entries

{- | Stops at a folder of the run that is none of these cases. Left out in
silence, it would hide a mistyped name.
-}
onlyFoldersOf :: FilePath -> NonEmpty CaseId -> FilePath -> ExceptT Stop IO ()
onlyFoldersOf suite cases run =
    foldersIn run
        >>= traverse_ (throwE . stray) . filter (`notElem` cases) . map named
  where
    named = CaseId . Text.pack . takeFileName
    stray (CaseId name) =
        broken run ("no case in " <> Text.pack suite <> " for its folder " <> name)

-- | A pair of the suite with what the run's folder holds of it, one folder a trial on each side.
readPair ::
    FilePath -> FilePath -> (CaseId, ByteString) -> ExceptT Stop IO ReviewedPair
readPair suite run (caseId@(CaseId name), caseFile) = do
    answer' <- parsed (caseFileIn suite folder) (readReviewCase caseFile)
    results <- traverse (readSide . Text.unpack . sideText) eachSide
    pure ReviewedPair {caseId, answer = answer', results}
  where
    folder = Text.unpack name
    readSide side =
        Map.fromList
            <$> (foldersIn (run </> folder </> side) >>= traverse readResult)

-- | What a trial of the review eval left, under the name of its folder.
readResult :: FilePath -> ExceptT Stop IO (TrialName, TrialResult)
readResult folder = do
    trial <- readAs readReview (folder </> "review.json")
    use <- readUse folder
    pure (TrialName (Text.pack (takeFileName folder)), TrialResult {trial, use})

-- | What each trial of a judged run used, whatever its pairs are: they may not be this suite's.
readUses :: FilePath -> ExceptT Stop IO [TrialUse]
readUses run =
    foldersIn run
        >>= foldMapM foldersIn
        >>= foldMapM foldersIn
        >>= traverse readUse
  where
    foldMapM each = fmap fold . traverse each

-- | What the trial in this folder used.
readUse :: FilePath -> ExceptT Stop IO TrialUse
readUse folder = readAs readTrialUse (folder </> "trial.json")

-- | The runner leaves no @act.jsonl@ for a trial that the service failed.
readTrial :: ByteString -> FilePath -> ExceptT Stop IO Trial
readTrial caseFile trial = do
    found <- ifThere . ByteString.readFile $ trial </> "act.jsonl"
    maybe (pure Broke) graded found
  where
    graded stream = do
        ids <- readAs readIds (trial </> "act.ids.json")
        case' <- parsed trial . first badCaseText $ readCase ids.values caseFile
        pure (Graded case' (readTranscript ids.cwd stream))

readRun :: FilePath -> ExceptT Stop IO Run
readRun file = readRunIfAny file >>= maybe (throwE missing) pure
  where
    missing = broken file "no such file"

readRunIfAny :: FilePath -> ExceptT Stop IO (Maybe Run)
readRunIfAny file =
    ifThere (ByteString.readFile file) >>= traverse (parsed file . parseRun)

parseRun :: ByteString -> Either Text Run
parseRun bytes = do
    text <- first (Text.pack . displayException) (decodeUtf8' bytes)
    first badRunText (decodeRun text)

readAs :: (ByteString -> Either Text a) -> FilePath -> ExceptT Stop IO a
readAs parse file = orBroken (ByteString.readFile file) >>= parsed file . parse

-- | What was read at this path, or why it is broken.
parsed :: FilePath -> Either Text a -> ExceptT Stop IO a
parsed path = except . first (broken path)

misused :: FilePath -> Text -> Stop
misused path why = BadUsage (Text.pack path <> ": " <> why <> "\n")

broken :: FilePath -> Text -> Stop
broken path why = Broken (Text.pack path <> ": " <> why <> "\n")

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

-- | None when there is no such file or folder.
ifThere :: IO a -> ExceptT Stop IO (Maybe a)
ifThere =
    fmap (either (const Nothing) Just)
        . orBroken
        . tryJust (guard . isDoesNotExistError)

orBroken :: IO a -> ExceptT Stop IO a
orBroken = ExceptT . fmap (first said) . tryIOError
  where
    said failure = Broken (Text.pack (displayException failure) <> "\n")

-- | In UTF-8, whatever the locale.
put :: Handle -> Text -> IO ()
put handle = ByteString.hPut handle . encodeUtf8
