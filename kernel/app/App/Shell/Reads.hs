-- | What a command or a hand-back needs read before the run's lock.
module App.Shell.Reads (
    ReadBefore (..),
    readBefore,
    WasRead (..),
    namedFile,
    judgedPicks,
    linesAtHead,
    stdinText,
    reviewingHere,
    ParentReview (..),
    childJudgedHere,
    Answerer (..),
    linesAtHeadHere,
    readAhead,
    verifierHandback,
    reviewRequirements,
    requirementsFile,
    childJudgement,
    reportReview,
    portsAbsent,
    evidenceOf,
    unstored,
    Stored (..),
    storedLine,
    CommandReads (..),
) where

import App.Command (RunCommand (..), noReviewedHead, reviewInitFix)
import App.Effects.Log (Log)
import App.Effects.Log qualified as Log
import App.Record (Recording (..))
import App.Resume qualified as Resume
import App.ReviewReport qualified as Review
import App.Shell.Commit (Loaded (..), Plan (..), printed, recordedLines)
import App.Shell.Program (Told (..))
import App.Shell.Replay (replayed, replayedRun, runHere, startedAs, wholeLog)
import Control.Applicative ((<|>))
import Control.Exception (IOException)
import Control.Monad qualified as Monad
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Bifunctor qualified as Bifunctor
import Data.Either (fromRight)
import Data.Foldable (toList)
import Data.Functor ((<&>))
import Data.List (find, genericLength)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import Effectful (Eff, (:>))
import Effectful.Exception (Handler (..), catches)
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Engine.Run.Stored.Span (SpanEnding (WithHandback))
import Engine.Run.Stored.Span qualified as Event (unreported)
import Facts.Gaps.Api (Evidence (..), GapDraft (..), OpenRoot (..))
import Facts.Requirements.Api (Requirements)
import Facts.Requirements.Api qualified as Requirement
import Facts.Review.Api (ReviewEvent (..), Shard (..))
import Facts.Review.Api qualified as Adr
import Facts.Review.Api qualified as DiffLines
import Facts.Review.Api qualified as Finding
import Facts.Review.Api qualified as ReviewLog
import Facts.Review.Api qualified as Verification
import Facts.Review.Api qualified as Verifier
import Facts.Review.Effects.Ctx (Ctx)
import Facts.Review.Effects.Ctx qualified as Ctx
import Processes.Handbacks.Api (ReadAhead (..), verifierTold)
import Processes.Handbacks.Api qualified as Attempt
import Processes.Handbacks.Workflows.Verdicts (verdictsChecked)
import Processes.Steps.Api qualified as Steps
import Run.Event (Envelope (..), Event (..))
import Run.Fold (RequirementsAt (..))
import Run.Fold qualified as Fold
import Run.Lifecycle (statusName)
import Run.State (RunState (..), WorkerNode (..))
import Run.State qualified as State
import Shared.Artifact (Contents (..))
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.Console (Console)
import Shared.Effects.Console qualified as Console
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Git (Git)
import Shared.Effects.Git qualified as Git
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.FilePath (Path)
import Shared.Stored.FilePath qualified as Finding (
    FileAt (..),
    Line,
    Path,
    pathText,
 )
import Shared.Stored.FlowName (ReviewedFlow (Review))
import Shared.Stored.Id (EventRef (..), RunId, SpanId (..), runIdText)
import Shared.Stored.StepArtifact (Picks (..), RunFlow (..), urlText)
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Words (tshow)
import System.FilePath ((</>))

-- | What a command's own words ask to be read before the lock.
data ReadBefore
    = -- | The file it names.
      ReadsFile FilePath
    | -- | The child review's judgement a pick picks from.
      ReadsJudgement
    | -- | The lines a triage's false positives point at.
      ReadsLines (NonEmpty (Finding.Undecided, Path, Finding.Line))
    | ReadsNothing

readBefore :: RunCommand -> ReadBefore
readBefore = \case
    Record recording -> case recording of
        NamesFile _ path _ -> ReadsFile path
        Picking {} -> ReadsJudgement
        Triaging findings concerns _ _ ->
            maybe ReadsNothing ReadsLines . nonEmpty . ReviewLog.falsePositives $
                ReviewLog.discards findings concerns
        AddsTask _ -> ReadsNothing
        ChangesTask _ _ -> ReadsNothing
        Plain _ -> ReadsNothing
        AtHead _ -> ReadsNothing
        Filing _ -> ReadsNothing
        OnTask _ _ -> ReadsNothing
        OnChild _ _ -> ReadsNothing
        HeadOf _ _ -> ReadsNothing
        OnTasks _ _ -> ReadsNothing
        NeedDone _ _ -> ReadsNothing
        MovesTask _ _ -> ReadsNothing
        AddsSlice {} -> ReadsNothing
        ChangesSlice {} -> ReadsNothing
        MovesSlice _ _ -> ReadsNothing
        AddsRequirement _ -> ReadsNothing
        Judging _ _ -> ReadsNothing
        JoinsFix _ -> ReadsNothing
    RecordUnknown _ -> ReadsNothing
    Brief _ _ -> ReadsNothing
    ShowRun -> ReadsNothing
    Override _ _ -> ReadsNothing
    Replan _ -> ReadsNothing
    Void _ _ -> ReadsNothing
    AskOwn {} -> ReadsNothing
    AskFrom {} -> ReadsNothing
    RuleOn {} -> ReadsNothing
    Retry {} -> ReadsNothing
    Forward _ _ -> ReadsNothing
    Answer {} -> ReadsNothing
    Park _ _ -> ReadsNothing
    StopRun _ -> ReadsNothing
    Pending -> ReadsNothing
    ListRequirements -> ReadsNothing
    RaiseFrom _ _ -> ReadsNothing
    NoteOn {} -> ReadsNothing
    MoveEpic _ _ -> ReadsNothing

-- | What was read before the lock for a command's own words, a case for each of 'ReadBefore'.
data WasRead
    = -- | The file a recording names, which it registers as an artifact of its kind.
      FileRead (AbsPath, Contents)
    | -- | For a pick, the latest child review run's judgement, if there is one.
      JudgementRead (Maybe Picks)
    | -- | A triage's false positives, each beside its file at the reviewed head.
      LinesRead [ReviewLog.LineAtHead]
    | NothingRead

namedFile :: WasRead -> Maybe (AbsPath, Contents)
namedFile = \case
    FileRead file -> Just file
    JudgementRead _ -> Nothing
    LinesRead _ -> Nothing
    NothingRead -> Nothing

judgedPicks :: WasRead -> Maybe Picks
judgedPicks = \case
    JudgementRead judged -> judged
    FileRead _ -> Nothing
    LinesRead _ -> Nothing
    NothingRead -> Nothing

linesAtHead :: WasRead -> [ReviewLog.LineAtHead]
linesAtHead = \case
    LinesRead atHead -> atHead
    FileRead _ -> []
    JudgementRead _ -> []
    NothingRead -> []

-- | Stdin as text, or the refusal naming what it was to hold.
stdinText :: (Console :> es) => Text -> Eff es (Either Failure Text)
stdinText what =
    Console.readStdin
        <&> Bifunctor.first
            (const (Failure BadInput what "stdin is not UTF-8" (pure "state help")))
            . decodeUtf8'

{- | Where the run here keeps the requirements its review is checked
against ('Fold.requirementsAt'), a parent's read from the parent's log with
the scope the review holds the diff to. Read without the lock: a parent's
edit after the read is seen by the next command. With no run here none is
read, and the command says there is none.
-}
reviewingHere ::
    (Git :> es, Log :> es) => Eff es (Either Failure (RequirementsAt ParentReview))
reviewingHere =
    (runHere >>= maybe (pure Nothing) startedAs) >>= \case
        Just start ->
            sequenceA <$> traverse parentReview (Fold.requirementsAt start)
        -- No run here, or a log that does not start, reads no further: the command refuses it.
        Nothing -> pure (Right OwnLog)
  where
    parentReview parent =
        (>>= \logged -> reviewOf logged . snd <$> replayed parent logged)
            <$> wholeLog parent
    reviewOf logged state =
        ParentReview
            { requirements = state.requirements
            , scope = Resume.plannedScope state logged
            }

{- | What a child review reads of its parent run: the requirements it is
checked against, and the scope it holds the diff to ('Resume.plannedScope'),
which heads its requirements file.
-}
data ParentReview = ParentReview {requirements :: Requirements, scope :: [Text]}

{- | For a pick, the judgement of the latest child review run of the run
here ('childJudgement'), read without the lock as 'reviewingHere' reads.
-}
childJudgedHere ::
    (Git :> es, Log :> es) => Eff es (Either Failure (Maybe Picks))
childJudgedHere = runHere >>= maybe (pure (Right Nothing)) childJudgement

-- | Whether the session that answers or parks a question is proven to be chief.
data Answerer = ByChief | NotKnownChief

{- | For a triage, each false positive's line beside its file at the
reviewed head, read with git before the lock, the run read without it as
'reviewingHere' reads. A git failure but a missing file throws
('Git.fileAt').
-}
linesAtHeadHere ::
    (Git :> es, Log :> es) =>
    NonEmpty (Finding.Undecided, Path, Finding.Line) ->
    Eff es (Either Failure [ReviewLog.LineAtHead])
linesAtHeadHere pointed = runHere >>= maybe (pure (Right [])) linesAt
  where
    linesAt run = runExceptT $ do
        state <- ExceptT (replayedRun run)
        sha <-
            except . maybe (Left (noReviewedHead state.at)) Right $
                ReviewLog.reviewedHead state.review
        lift (traverse (lineAt sha) (toList pointed))
    lineAt sha (target, path, line) =
        ReviewLog.LineAtHead target path line <$> Git.fileAt sha path

{- | What this hand-back needs read, for the node the run names, the run
read without the lock as 'reviewingHere' reads. None for no node, or a
group the run never planted.
-}
readAhead ::
    (Ctx :> es, Git :> es, Log :> es) =>
    RunId ->
    (RunState -> Maybe WorkerNode) ->
    Text ->
    Eff es (Either Failure ReadAhead)
readAhead runId nodeIn message =
    replayedRun runId
        >>= traverse (\state -> maybe (pure NoneAhead) (readFor state) (nodeIn state))
  where
    readFor state = \case
        OnVerifier group ->
            maybe
                (pure NoneAhead)
                ( \findings -> VerdictsAhead group <$> verdictsChecked state.review findings message
                )
                (Verifier.groupFindings group state.verifiers)
        OnReviewer _ -> SectionsAhead <$> sectionsCited state.review message
        OnSlice _ -> pure NoneAhead
        OnNoNode -> pure NoneAhead

{- | The sections of the diff file a reviewer's hand-back may count its lines
in ('DiffLines.sourcePlace'), from the @ctx diff@ the gather took, which
its brief names too. None when ctx or git fails: the places stay as
written, as a hand-back is never refused for them.
-}
sectionsCited ::
    (Ctx :> es, Git :> es) =>
    ReviewLog.ReviewLog -> Text -> Eff es DiffLines.Sections
sectionsCited review message = case ReviewLog.diffOf review of
    Just ReviewLog.Diff {base = Just base, headSha = Just head'}
        | not (null files) ->
            sectionsAt base head'
                `catches` [ Handler (\(Ctx.CtxFailed _) -> pure mempty)
                          , Handler (\(_ :: IOException) -> pure mempty)
                          ]
    _ -> pure mempty
  where
    hunks = ReviewLog.hunks review
    files = toList (DiffLines.unplaced hunks (Attempt.citedPlaces hunks message))
    sectionsAt base head' = do
        lengths <- traverse (\path -> (path,) <$> Git.fileAt head' path) files
        diff <- Ctx.branchDiff base head'
        let counted =
                Map.fromList
                    [ (path, Finding.LineCount (genericLength fileLines))
                    | (path, Finding.Present fileLines) <- lengths
                    ]
        pure . fromRight mempty $ DiffLines.sectionsOf counted diff.folder

{- | How a verifier's hand-back of this group settles, with the verdicts
checked before the lock ('readAhead'): its passed verdicts, then the
end of its span. Only an open span ends: the lead pipes in a hand-back
whose hook missed, so a group whose worker ended, or that the run never
planted, is refused, logging nothing.
-}
verifierHandback ::
    Loaded ->
    Verification.VerifierGroup ->
    ReadAhead ->
    Text ->
    Either Failure Plan
verifierHandback run group ahead message =
    maybe (Left noWorker) Right $ do
        worker <- find ((== OnVerifier group) . (.node)) run.state.workers
        (added, told') <- verifierTold run.state ahead message
        let ended =
                OfEngine
                    ( SpanEnded
                        (SpanId worker.spawnedAt)
                        (WithHandback told' message)
                        Event.unreported
                        Nothing
                    )
        pure (Plan (added <> [ended]) (\_ new -> printed (recordedLines new)))
  where
    noWorker =
        Failure
            BadInput
            ("verifier " <> Verifier.groupText group)
            "no worker of this group is running: its hand-back is recorded, or the run never planted it"
            (pure "state next")

-- | The requirements the run's review is checked against, where it keeps them.
reviewRequirements :: RequirementsAt ParentReview -> RunState -> Requirements
reviewRequirements = Steps.reviewRequirements . fmap (.requirements)

{- | The run's requirements file: a child review's opens with its parent's
scope, then a blank line, when the parent has one.
-}
requirementsFile :: RequirementsAt ParentReview -> Requirements -> Text
requirementsFile at reviewed = head' <> Requirement.markdown reviewed
  where
    head' = case at of
        OwnLog -> ""
        ParentLog parent -> case parent.scope of
            [] -> ""
            scope -> Text.unlines scope <> "\n"

{- | The judgement the parent's latest child review run derived at
@triage@, read from the child's log: none with no child review, or before
the latest one judged.
-}
childJudgement :: (Log :> es) => RunId -> Eff es (Either Failure (Maybe Picks))
childJudgement parent = do
    -- The store lists a run's children oldest first.
    oldestFirst <- Monad.filterM reviews =<< Log.children parent
    case reverse oldestFirst of
        [] -> pure (Right Nothing)
        latest : _ -> fmap (.judgement) <$> replayedRun latest
  where
    reviews child = any (isReview . (.flow)) <$> startedAs child
    isReview = \case
        Reviews _ _ -> True
        Leads _ -> False

{- | @state report review@: the report of the review run started last on
the PR. One that has not finished prints its report all the same and says
why on stderr, exit 3: a gate tells it from an error. No review run of the
PR is 'NotStored', exit 3 too.
-}
reportReview ::
    (Log :> es) =>
    Artifact.Url ->
    Review.Format (Maybe Artifact.Sha) ->
    Eff es (Either Failure Told)
reportReview pr format = runExceptT $ do
    run <- ExceptT $ maybe (Left noReview) Right <$> Log.latestReviewOf pr
    totals <- lift (Log.spanTotals run)
    events <- ExceptT (wholeLog run)
    except (reportOf run totals events)
  where
    reportOf run totals events = do
        (_, state) <- replayed run events
        report <-
            Bifunctor.first (unsettled run) (Review.reviewReport pr totals events state)
        headed <-
            maybe
                (Left (headless run))
                Right
                (traverse (Review.reportHead report <|>) format)
        pure (saidOf run report (Review.printed headed report))
    noReview =
        Failure
            NotStored
            ("--pr " <> urlText pr)
            "no review run of this PR is in the run store"
            (pure (reviewInitFix Review))
    unsettled run refusal =
        Failure
            Outage
            ("run " <> runIdText run)
            ("its finished review does not settle: " <> tshow refusal)
            (pure ("state dump " <> runIdText run))
    headless run =
        Failure
            BadInput
            ("run " <> runIdText run)
            "it stored no head its review read, so its JSON needs the head given"
            (pure ("state report review --pr " <> urlText pr <> " --json --sha <sha>"))
    saidOf run report out = case report.outcome of
        Review.Finished _ _ -> Said out
        Review.Unfinished _ _ ->
            Unfinished
                out
                ( "state report review: run "
                    <> runIdText run
                    <> " is "
                    <> statusName (Review.statusOf report.outcome)
                    <> " - its review is final once the run finishes\n"
                )

{- | The paths a shard the command plans ports from that are not in the
checkout, read before the lock: each, with no checkout here.
-}
portsAbsent ::
    (Git :> es, RoFileSystem :> es) => RunCommand -> Eff es [Finding.Path]
portsAbsent command = case [ port
                           | Record (Plain (OfReview (ShardPlanned shard))) <- [command]
                           , port <- shard.ports
                           ] of
    [] -> pure []
    ports ->
        Git.toplevel >>= \case
            Left _ -> pure ports
            Right top ->
                Monad.filterM
                    (fmap not . FileSystem.exists . (top </>) . Text.unpack . Finding.pathText)
                    ports

-- | The lines a gap's evidence names: each must be stored, in any run.
evidenceOf :: RunCommand -> [EventRef]
evidenceOf command = [ref | Record (Filing gap) <- [command], OfEvent ref <- gap.evidence]

{- | Whether no run stores the line: no such run, or no line of that seq. A
row this state cannot read is stored all the same.
-}
unstored :: (Log :> es) => EventRef -> Eff es Bool
unstored ref =
    storedLine ref <&> \case
        Left _ -> False
        Right NoSuchRun -> True
        Right NoSuchLine -> True
        Right (StoredLine _) -> False

-- | What a run's line is, looked up by its ref.
data Stored = NoSuchRun | NoSuchLine | StoredLine Envelope

{- | A line of any run as stored, read alone and without the lock, so another
line this state cannot read refuses nothing.
-}
storedLine :: (Log :> es) => EventRef -> Eff es (Either Log.Unread Stored)
storedLine ref =
    Log.lineAt ref >>= \case
        Just line -> pure (StoredLine <$> line)
        Nothing ->
            Log.exists ref.run <&> \started ->
                Right (if started then NoSuchLine else NoSuchRun)

-- | What a command needs, read before the lock.
data CommandReads = CommandReads
    { wordsRead :: WasRead
    -- ^ What the command's own words ask for ('ReadBefore').
    , unstored :: [EventRef]
    -- ^ The lines a gap's evidence names that no run holds.
    , roots :: [OpenRoot]
    -- ^ The open gaps a filed gap may repeat ('Log.openGaps').
    , absent :: [Finding.Path]
    -- ^ The paths a shard the command plans ports from that the checkout lacks ('portsAbsent').
    , reviewing :: RequirementsAt ParentReview
    -- ^ Where the run keeps the requirements its review is checked against.
    , answerer :: Answerer
    -- ^ Who answers or parks a question.
    }
