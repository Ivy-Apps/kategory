{- | The effect shell of @state@: read the worktree, git and GitHub, decide
in pure code, then append to the log and print. Every decision is the
kernel's; this module moves data between them and the effects, whose IO
interpreters 'runShellIO' runs.
-}
module App.Shell (
    Shell,
    main,
    hook,
    poster,
    runArgvIO,
    storeDurability,
    recordedEvent,
    modeSwitch,
    linesInForce,
    AtGather (..),
    gatherAt,
    gatherSources,
    childJudgement,
    checkVerdicts,
    VerdictsUnread (..),
) where

import App.Command (
    Block (..),
    ChiefStep (..),
    Command (..),
    CommandRefusal (..),
    InitArgs (..),
    LaunchSite (..),
    Location (..),
    NextFormat (..),
    Origin (..),
    Raise (..),
    Relayed (..),
    Retrying (..),
    Review (..),
    RunCommand (..),
    Until (..),
    WakeStep (..),
    Worked (..),
    answeredQid,
    anyEvent,
    argvText,
    briefCommand,
    explain,
    explainRefusal,
    failureText,
    gapSameLine,
    hatchOf,
    help,
    initFix,
    initLineOf,
    noReviewedHead,
    notOpenYet,
    notStarted,
    noteLines,
    openQid,
    outsideRunTree,
    parseCommand,
    parseHook,
    pathWord,
    refusalCode,
    refusedNote,
    reopenedAlready,
    rerunWith,
    retryOf,
    reviewInitFix,
    roleFamilies,
    sqlRefused,
    unknownEvent,
    untargetedReview,
 )
import App.Command qualified as Command (Command (Chief))
import App.Next (
    Action (AwaitAnswer, AwaitOn, Triage),
    Advice (..),
    Awaited (CiOn),
    Facts (..),
    HarnessTool (..),
    PullRequest (..),
    ToolName (..),
    Tools,
    advise,
    deliver,
    deliverMore,
    deliverPrompt,
    due,
    explained,
    handsBack,
    handsBackOn,
    nothingRead,
    ownAsk,
    prRef,
    pullRequestOf,
    skippable,
 )
import App.Next qualified as Advice
import App.Ready qualified as Ready
import App.Record (
    Option (..),
    Recording (..),
    concernRaiseCommand,
    failedPipe,
    ownersDone,
    recordGapCommand,
    recordGone,
    reviewPlanDone,
 )
import App.Recorded qualified as Recorded
import App.Render qualified as Render
import App.Render.Mermaid (mermaid)
import App.Resume (
    Missing (..),
    keptOf,
    missingFix,
    missingOf,
 )
import App.Resume qualified as Resume
import App.ReviewReport qualified as Review
import App.Route (
    Lead (..),
    StateCall (..),
    Target (..),
    cdThen,
    leadOf,
    route,
    stateCalls,
 )
import App.Route qualified as Route
import App.Show (
    BriefRefusal (..),
    Holding (..),
    WorkerBegin (..),
    beginText,
    briefPart,
    epicRow,
    pendingLines,
    rejoinBrief,
    showRun,
    taskBrief,
    workerBegin,
 )
import App.Show qualified as View
import App.Store.Log (Appending (..), Log, eventsOnly, runLogIO)
import App.Store.Log qualified as Log
import Control.Applicative ((<|>))
import Control.Exception (Exception, IOException)
import Control.Monad ((<=<))
import Control.Monad qualified as Monad
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Aeson qualified as Aeson
import Data.Bifunctor (bimap)
import Data.Bifunctor qualified as Bifunctor
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Containers.ListUtils (nubOrd)
import Data.Either (fromRight, isRight, partitionEithers, rights)
import Data.Foldable (for_, toList, traverse_)
import Data.Functor (($>), (<&>))
import Data.List (find, genericLength)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (
    catMaybes,
    fromMaybe,
    isJust,
    listToMaybe,
    mapMaybe,
    maybeToList,
 )
import Data.Semigroup (sconcat)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (
    decodeUtf8,
    decodeUtf8',
    decodeUtf8Lenient,
    encodeUtf8,
 )
import Data.Text.IO qualified as TextIO
import Data.Time (NominalDiffTime, UTCTime (utctDay), addUTCTime, diffUTCTime)
import Data.Traversable (for)
import Data.Void (absurd)
import Effectful (Eff, IOE, runEff, (:>))
import Effectful.Error.Static (
    Error,
    catchError,
    runErrorNoCallStack,
    throwError,
 )
import Effectful.Exception (Handler (..), catches, throwIO, try, tryJust)
import Engine.Graph.Flow (AgentRole (..), ScopePath, roleText)
import Engine.Graph.Graph (Node (..), OpenGraph (..), Place (..), atStepOf)
import Engine.Graph.Step (
    EventName,
    SomeOutcome (..),
    StateName,
    stateNameText,
    stepName,
 )
import Engine.Graph.Stored.Step.Fuel (Outcome (LevelSet))
import Engine.Plan.Work qualified as Work
import Engine.Run.Codec (stopText)
import Engine.Run.Deadline (epochDeadline)
import Engine.Run.Stored.Child (Child (..))
import Engine.Run.Stored.Child qualified as Event (
    Said (..),
    Stop (..),
    StopCause (..),
 )
import Engine.Run.Stored.Event (
    AgentLaunch (..),
    EngineEvent (..),
    RefusalCode (..),
    Session (..),
    Start (..),
 )
import Engine.Run.Stored.Event qualified as Event (EngineEvent (..))
import Engine.Run.Stored.Principal (
    ChildTask (..),
    Link (..),
    Parent (..),
    Principal (..),
 )
import Engine.Run.Stored.Principal qualified as Ask (Op (..))
import Engine.Run.Stored.Span (
    Checkout (..),
    Model,
    SpanEnding (NoHandback, WithHandback),
    SpanOrigin (..),
    SpanStart (..),
 )
import Engine.Run.Stored.Span qualified as Event (
    AgentGone (..),
    HandoverReason (..),
    Harness (..),
    Response (..),
    Told (..),
    unreported,
 )
import Engine.Run.Stored.Weight qualified as Ask (Weight (Routine))
import Engine.Store.Effects.Impl.Connection (Durability (..), OnStale (Refresh))
import Engine.Store.Effects.Impl.Migration (applicationId)
import Engine.Store.Effects.Log (Position)
import Engine.Store.Open (Foreign (..), OpenRefusal (..))
import Engine.Store.Path (stateHome)
import Engine.Store.Query (boundsAt)
import Facts.Feedback.Api qualified as Event (FeedbackEvent (..))
import Facts.Gaps.Api (
    Evidence (..),
    GapDraft (..),
    GapEvent (..),
    OpenRoot (..),
    Scored (..),
 )
import Facts.Gaps.Api qualified as Event (GapEvent (..))
import Facts.Gaps.Api qualified as Gap
import Facts.Gaps.Api qualified as GapCluster
import Facts.Gaps.Api qualified as GapSimilar
import Facts.Notes.Api (
    Instruction (..),
    InstructionKind (..),
    NoteEvent (..),
 )
import Facts.Notes.Api qualified as Event (NoteEvent (..))
import Facts.Questions.Api (
    Above (ParentRun),
    Asker (..),
    Asking (..),
    Decider (..),
    Pending (asking),
    Proposal (..),
    Question (..),
    QuestionEvent (..),
    kindName,
 )
import Facts.Questions.Api qualified as Ask
import Facts.Questions.Api qualified as Event (Proof (..), QuestionEvent (..))
import Facts.Requirements.Api (RequirementEvent (..), Requirements)
import Facts.Requirements.Api qualified as Event (RequirementEvent (..))
import Facts.Requirements.Api qualified as Requirement
import Facts.Review.Api (
    ConcernId,
    PostPlan (..),
    ReviewEvent (..),
    ReviewerMove (..),
    Shard (..),
    Tiered (..),
    VerdictBlock (..),
    concernIdText,
    decodePostPlan,
    exampleBlock,
    findingBlocks,
    foundVerdict,
    lockedNames,
    lockedReviewers,
    renderBlock,
    slotText,
 )
import Facts.Review.Api qualified as Adr
import Facts.Review.Api qualified as Cause
import Facts.Review.Api qualified as DiffLines
import Facts.Review.Api qualified as Event (ReviewEvent (..))
import Facts.Review.Api qualified as Finding
import Facts.Review.Api qualified as Gather
import Facts.Review.Api qualified as Review
import Facts.Review.Api qualified as ReviewLog
import Facts.Review.Api qualified as ReviewRun
import Facts.Review.Api qualified as Reviewer
import Facts.Review.Api qualified as Verification
import Facts.Review.Api qualified as Verifier
import Facts.Review.Effects.Ctx (Ctx)
import Facts.Review.Effects.Ctx qualified as Ctx
import Facts.Review.Effects.Impl.Ctx (runCtxIO)
import Facts.Roadmap.Api qualified as Roadmap
import Facts.Roadmap.Workflows.MergeGuard qualified as MergeGuard
import Facts.Usage.Api (parseUsageRow)
import Facts.Usage.Api qualified as Usage
import Facts.Workgraph.Api (
    EpicMove (..),
    SliceMove (..),
    WorkgraphEvent (..),
    sliceEndingText,
    taskStateArgs,
 )
import Facts.Workgraph.Api qualified as Event (WorkgraphEvent (..))
import Facts.Workgraph.Api qualified as Task
import Facts.Workgraph.Logic.Slice qualified as Slice
import GHC.Records (HasField)
import Numeric.Natural (Natural)
import Options.Applicative qualified as Optparse
import Processes.Autonomous.Api qualified as Autonomous
import Processes.Chief.Api (
    PullsReply (PullsRead),
    gatesBehindConflict,
    parseItemPulls,
    parseOpenPrs,
    parsePulls,
    pullsQueries,
 )
import Processes.Chief.Api qualified as ChiefAdmin (deploySentence, startJson)
import Processes.Chief.Api qualified as ChiefArchive (parsePrState, passJson)
import Processes.Chief.Api qualified as ChiefStart (
    parsePullRequest,
    startingJson,
 )
import Processes.Chief.Api qualified as CloseIssue (parseCloseReply, parseIssue)
import Processes.Chief.Api qualified as PullAnswer (PullAnswer (Told))
import Processes.Chief.Api qualified as Reads (unreadRoot)
import Processes.Chief.Data.Stored.Event (
    Act (..),
    Address (..),
    ChiefEvent (Acted, ItemsShown),
    Handle (..),
    ItemKey,
 )
import Processes.Chief.Data.Stored.Event qualified as ChiefEvent
import Processes.Chief.Effects.Impl.Sessions (runSessionsIO)
import Processes.Chief.Effects.Sessions (
    SessionState (..),
    Sessions,
    liveSessions,
    sessionReach,
    sessionState,
 )
import Processes.Chief.Effects.Sessions qualified as Reach (Reach (..))
import Processes.Chief.Logic.Acts qualified as Acts
import Processes.Chief.Logic.ChiefAdmin qualified as ChiefAdmin
import Processes.Chief.Logic.ChiefArchive qualified as ChiefArchive
import Processes.Chief.Logic.ChiefMerge (
    Commits (..),
    Judged (..),
    Mergeable (..),
 )
import Processes.Chief.Logic.ChiefMerge qualified as ChiefMerge
import Processes.Chief.Logic.ChiefStart (
    Ask (..),
    Building,
    NewAgent (..),
    Revive (..),
    Round (..),
 )
import Processes.Chief.Logic.ChiefStart qualified as ChiefStart
import Processes.Chief.Logic.CloseIssue qualified as CloseIssue
import Processes.Chief.Logic.DeadRuns qualified as DeadRuns
import Processes.Chief.Logic.Inbox (PullNow (..))
import Processes.Chief.Logic.Inbox qualified as Inbox
import Processes.Chief.Logic.Lineage (
    HeldPr (..),
    Lineage (..),
    Member (..),
    PrClaim (..),
    prKey,
 )
import Processes.Chief.Logic.Lineage qualified as Lineage
import Processes.Chief.Logic.LiveSessions qualified as LiveSessions (
    Listing (..),
 )
import Processes.Chief.Logic.Open qualified as Open
import Processes.Chief.Logic.ProvenAnswer (Evidence (..))
import Processes.Chief.Logic.ProvenAnswer qualified as ProvenAnswer
import Processes.Chief.Logic.Pull (
    Approvable (branch),
    Approver,
    Gated (..),
    Hold (..),
    OwnerAtWork (..),
    PullState,
    parseApprover,
    seenAs,
    settle,
 )
import Processes.Chief.Logic.Pull qualified as Pull (Said (..), lastTouched)
import Processes.Chief.Logic.Pull.OpenPrs (openPrsQuery)
import Processes.Chief.Logic.Pull.Query (ItemAnswer (Known), PullsQuery (..))
import Processes.Chief.Logic.Pull.Reads (Paces)
import Processes.Chief.Logic.Pull.Reads qualified as Reads
import Processes.Chief.Logic.RelayedAnswer (
    Decided (..),
    askerBelow,
    forwardDue,
    logWith,
    newestDecided,
    toLog,
 )
import Processes.Chief.Logic.Snapshot (Found (..), PullRead (..))
import Processes.Chief.Logic.Waiting qualified as Waiting
import Processes.Chief.View.Acts (actsDone)
import Processes.Chief.View.Inbox qualified as InboxText (
    answerMessage,
    handleText,
    wake,
 )
import Processes.Chief.View.Open qualified as OpenText (fixes, row)
import Processes.Chief.View.PullState (pullStateText)
import Processes.Chief.View.RenderActs qualified as ActsText (row)
import Processes.Chief.Workflows.ProvenAnswer qualified as Proven
import Processes.Chief.Workflows.RelayedAnswer qualified as RelayedAnswer
import Processes.Handbacks.Data.Stored.Refusal (Refusal (..), refusalCase)
import Processes.Handbacks.Logic.Attempt qualified as Attempt
import Processes.Handbacks.Logic.Handback (
    Handback (..),
    Typed (..),
    areaNames,
    handbackEnding,
    handbackWord,
    parseHandback,
    refusalText,
    typeDirectHandback,
    typeHandback,
 )
import Processes.Handbacks.Logic.Handback qualified as Handback
import Processes.Handover.Api (ContextLimits, utf8Bytes)
import Processes.Handover.Api qualified as Relay
import Processes.Handover.Data.Stored.Handover (Handover (..))
import Processes.Handover.Data.Stored.SelfResume (
    RelayRefusal (..),
    SelfResume (..),
    SpawnRefusal,
    Successor (..),
    Tokens,
 )
import Processes.Hooks.Api (
    Bind (..),
    Call (..),
    Called (..),
    Delivery (..),
    Earlier (..),
    End (..),
    Gate (..),
    HandbackVerdict (..),
    HookName (..),
    Job (..),
    LeadSkill (..),
    Lookup (..),
    ParentChild (..),
    Reply (..),
    Requests (..),
    Slot,
    SpanLink (..),
    Spawn (..),
    ToolCallId,
    Want (..),
    aboutKnown,
    aboutRun,
    bindingFile,
    bindingIn,
    callOf,
    delivery,
    drainOf,
    encodeReply,
    flowSkill,
    followedAt,
    goalFile,
    handbackRefusedSource,
    handbackVerdict,
    hookName,
    hookSources,
    initSession,
    keyOf,
    leadFile,
    leadSkill,
    leadSkillName,
    ledFile,
    loggedAlready,
    modelFile,
    modelIn,
    observedSource,
    offAdvice,
    parseHookEvent,
    renderBinding,
    renderModel,
    renderSpanLink,
    replyOf,
    resolve,
    restartOf,
    resumePrompt,
    runsNoStep,
    selfResumeSource,
    sessionDir,
    sessionOf,
    silent,
    sliceSentSource,
    sliceStoppedSource,
    slotOf,
    slottedAgents,
    spanContinuedSource,
    spanEndedSource,
    spanFile,
    spanLinkIn,
    spanOfCall,
    spanReplacedSource,
    spanStartOf,
    spanStartedSource,
    spawnedAt,
    stashFile,
    stopFile,
    storeRoot,
    toldOf,
    wantRun,
    wants,
 )
import Processes.Hooks.Api qualified as Hook
import Processes.Hooks.Data.Stored.Observation qualified as Observation
import Processes.Hooks.Effects.Impl.Listener (runListenerIO)
import Processes.Hooks.Effects.Listener (Ended (..), Listener)
import Processes.Hooks.Effects.Listener qualified as Listener
import Processes.Hooks.Workflows.Listener (Port, portText)
import Processes.Poster.Logic.Ledger (PrNumber, capPlan)
import Processes.Poster.Logic.Ledger qualified as Ledger
import Processes.Poster.View.Command (
    PostArgs (..),
    PosterCommand (..),
    parsePoster,
    stoppedText,
 )
import Processes.Poster.Workflows.GitHub (
    Listing (..),
    commentsPath,
    decodePosted,
    request,
    reviewsPath,
 )
import Processes.Poster.Workflows.Step qualified as Step
import Processes.RoadmapCommands.Api qualified as Roadmap (
    BriefFault (..),
    ChiefAct,
    EditStop (..),
    InputRefusal,
    StartSession (..),
    TakeStop (..),
    TypedEdit,
    actEvent,
    briefNotStored,
    editEvents,
    endedStarts,
    hubLines,
    listLines,
    nextStepOf,
    readItem,
    retryText,
    runEnds,
    stoppedText,
    takeEvents,
    takenLines,
    typedBrief,
 )
import Processes.RoadmapStart.Api qualified as RoadmapStart
import Processes.RoadmapStart.Workflows.Merging qualified as Merging
import Processes.RoadmapWatch.Api qualified as RoadmapWatch
import Run.Caller qualified as Caller
import Run.Catalog (AnyOutcome (..), Layer (FuelLayer), outcome)
import Run.Claim (Claim (..), latestClaim)
import Run.Commands (
    commented,
    failedHandback,
    relayForm,
    reopenInit,
    resumeInit,
    reviveForm,
 )
import Run.Commands qualified as Commands
import Run.Edits qualified as Edits
import Run.Event (
    Envelope (..),
    Event (..),
    Source (..),
    artifactsOf,
    eventType,
    launches,
    placeOf,
    spansOf,
 )
import Run.Event qualified as Event
import Run.Fold (Append (..), RequirementsAt (..), replay)
import Run.Fold qualified as Fold
import Run.Job (BriefPart (..))
import Run.Job qualified as Job
import Run.Lifecycle (statusName)
import Run.Lifecycle qualified as Lifecycle
import Run.Place (Relocation (Moves, Stays), relocate)
import Run.Place qualified as Place
import Run.Revisions qualified as Revisions
import Run.Role (RoleDef (..), graphOf)
import Run.Role qualified as Role
import Run.Stall (
    Activity (..),
    OpenSpan (..),
    lastActivity,
    stallAfter,
    stalls,
 )
import Run.State (RunState (..), WorkerNode (..), askedAt, goalOf)
import Run.State qualified as State
import Run.Strictness (Hatch, Strictness (..), spawning, strictness)
import Run.Table (Steps, familyOf, parseRoles, parseSteps)
import Run.Wake qualified as Wake
import Shared.Backoff (fractionOf)
import Shared.Console (Exit (..), Failure (..), Usage (..), optparseText)
import Shared.Effects.Clock (Clock)
import Shared.Effects.Clock qualified as Clock
import Shared.Effects.Console (Console)
import Shared.Effects.Console qualified as Console
import Shared.Effects.Environment (Environment, lookupEnv)
import Shared.Effects.FileSystem (RoFileSystem, WrFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Git (Git)
import Shared.Effects.Git qualified as Git
import Shared.Effects.Github (Gh)
import Shared.Effects.Github qualified as Gh
import Shared.Effects.Impl.Clock (runClockIO)
import Shared.Effects.Impl.Console (runConsoleIO, useUtf8)
import Shared.Effects.Impl.Environment (runEnvironmentIO)
import Shared.Effects.Impl.FileSystem (keepDescriptors, runFileSystemIO)
import Shared.Effects.Impl.Git (runGitIO)
import Shared.Effects.Impl.Github (runGhIO)
import Shared.Effects.Impl.Random (runRandomIO)
import Shared.Effects.Random (Random, randomBytes)
import Shared.Github.Answer (NotDone, classify)
import Shared.Github.GraphQl qualified as Gather (GraphQl)
import Shared.Github.PrView (PrRef (BranchPr))
import Shared.Github.PullRequest (PrBranches (..))
import Shared.Github.Rest (
    ApiPath (..),
    ListResult (..),
    RestResponse (..),
    RestResult (..),
 )
import Shared.Github.Rest qualified as Rest (inRepo)
import Shared.Repaired (Repair (..), Repaired (..), repairLine)
import Shared.Show (jsonText, onOneLine)
import Shared.Stored.Artifact (
    AbsPath,
    Artifact (..),
    Blob (..),
    Contents (..),
    FileArtifact (..),
    FileKind (Transcript),
    FileRef (..),
    Sha256,
    Size (..),
    Snapshot (..),
    Uri,
    absPath,
    absPathText,
    blobsByKey,
    blobsOf,
    digestText,
    fileKindText,
    keepsContent,
    newest,
    originRepo,
    pathText,
    register,
    resnapshot,
    sha256Of,
    snapshotted,
    uriText,
    urlKindText,
 )
import Shared.Stored.FilePath (Path)
import Shared.Stored.FilePath qualified as Finding (
    FileAt (..),
    Line,
    Path,
    pathText,
 )
import Shared.Stored.FlowName (
    FlowName (..),
    LedFlow (Fleet),
    ReviewedFlow (Review),
    defaultLed,
    fixedFuel,
    flowKind,
    flowText,
    ledOf,
 )
import Shared.Stored.Fuel (Area, Fuel, fuelName, unrecorded)
import Shared.Stored.GitTree qualified as Adr (
    Listed (blob, path),
    Spec (Children),
 )
import Shared.Stored.Id (
    AgentId (..),
    EventRef (..),
    Key (..),
    RunId,
    SessionId (..),
    SliceId,
    SpanId (..),
    eventRefText,
    numberedText,
    parseRunId,
    parseSessionId,
    runIdText,
    sessionText,
    shardIdText,
 )
import Shared.Stored.Id qualified as Event (TaskRef (..), newSessionId)
import Shared.Stored.LineCounts (LineCounts (..), changed)
import Shared.Stored.PlanFile qualified as ChiefEvent (PlanFile (..))
import Shared.Stored.Problem (Problem (Row, Unmet))
import Shared.Stored.QId (QId (..), qidText)
import Shared.Stored.QId qualified as Ask (QId)
import Shared.Stored.Reply qualified as Ask (Reply (..))
import Shared.Stored.RequirementId qualified as Requirement (requirementIdText)
import Shared.Stored.RunLabel (RunLabel)
import Shared.Stored.StepArtifact (
    Base (OnEpic),
    Branch (..),
    DraftPr (..),
    EpicName,
    Label (..),
    NonBlank,
    Picks (..),
    PlanCall (ChildConfirms, ParentDecided),
    PrAddress (..),
    Repo,
    ReviewTarget (..),
    RunFlow (..),
    Sha,
    Shape (..),
    Task (..),
    TaskId,
    epicNameText,
    judgementText,
    nonBlankText,
    prAddress,
    runFlowName,
    shaText,
    shellPathText,
    shellWord,
    taskIdText,
    urlText,
 )
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.StepArtifact qualified as Event (Branch (..), Url (..))
import Shared.Stored.Text (
    OneLine,
    Verbatim,
    oneLineText,
    parseVerbatim,
    verbatimText,
 )
import Shared.Stored.Text qualified as Ask (flattened, knownVerbatim)
import Shared.Stored.Tier (Tier (..), tierChoice)
import Shared.Stored.Trigger (StartSource (..))
import Shared.Stored.Words (hexText, tshow)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (equalFilePath, takeDirectory, takeFileName, (</>))
import System.IO (stderr)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Env.ByteString qualified as Posix

{- | Every effect the shell runs on. A run store it cannot open is an
'OpenRefusal' it tells as a failure.
-}
type Shell es =
    ( Clock :> es
    , Console :> es
    , Ctx :> es
    , Environment :> es
    , Error OpenRefusal :> es
    , Gh :> es
    , Git :> es
    , Listener :> es
    , Log :> es
    , Random :> es
    , RoFileSystem :> es
    , Sessions :> es
    , WrFileSystem :> es
    )

{- | One process of @state@ or @state-hook@, its program run on its argv:
UTF-8 whatever the locale, and argv decoded before any read or write.
Pipes to git and gh and file Text IO take the locale encoding, paths and
a child's arguments the file system's; stdin is read as bytes.
-}
runArgvIO :: (forall es. (Shell es) => [Text] -> Eff es ExitCode) -> IO ()
runArgvIO program = do
    useUtf8
    keepDescriptors
    argv <- argvText <$> Posix.getArgs
    exitWith =<< case argv of
        Left failure -> TextIO.hPutStr stderr (failureText "argv" failure) $> exitOf failure.exit
        Right decoded ->
            let (durability, rest) = storeDurability decoded
             in runShellIO durability (program rest)

-- | A shell program against the real world: the process, its files, git, ctx and GitHub.
runShellIO ::
    Durability ->
    Eff
        '[ Random
         , Log
         , Error OpenRefusal
         , Listener
         , Git
         , Gh
         , Sessions
         , Ctx
         , WrFileSystem
         , RoFileSystem
         , Environment
         , Console
         , Clock
         , IOE
         ]
        a ->
    IO a
runShellIO durability =
    either told pure
        <=< runEff
            . runClockIO
            . runConsoleIO
            . runEnvironmentIO
            . runFileSystemIO
            . runCtxIO
            . runSessionsIO
            . runGhIO
            . runGitIO
            . runListenerIO (Log.appendedIO durability) Listener.idleAfter
            . runErrorNoCallStack
            . runLogIO Refresh durability
            . runRandomIO
  where
    -- 'main' and 'hook' tell each refusal themselves: one past them is a bug.
    told refusal = ioError (userError ("an untold store refusal: " <> show refusal))

{- | The run store's durability and the rest of argv: 'Unsynced' when argv
opens with the hidden @--store-durability unsynced@, which only the test
suite passes, for its throwaway stores; 'Full' otherwise.
-}
storeDurability :: [Text] -> (Durability, [Text])
storeDurability = \case
    "--store-durability" : "unsynced" : argv -> (Unsynced, argv)
    argv -> (Full, argv)

{- | What a command ends with: text for stdout, or a wake check's own
outcomes ("Run.Wake"), which are no failures.
-}
data Told
    = Said Text
    | -- | Wake the lead, exit 2: what to tell it, on stderr, as its hook hands it back.
      Woken Text
    | {- | No live run to arm a sleeper for or to check, no child ended since
      the arm, a wake that failed, or a relay await out of time, exit 1:
      why, on stderr.
      -}
      Unwatched Text
    | {- | A review run's report, on stdout, while the run has not finished,
      exit 3: why, on stderr. A gate tells it from an error, exit 1.
      -}
      Unfinished Text Text
    | {- | Answers relayed, some of them not recorded: those that were, on
      stdout, and why each other was not, on stderr. Or rows, some of which
      say what could not be read.
      -}
      Partly Exit Text Text
    | {- | The first on stdout, for a program that parses it, and on stderr what
      the caller should know beside it. Exit 0.
      -}
      SaidWith Text Text

-- | A command's text, said.
saying :: (Functor f) => f (Either Failure Text) -> f (Either Failure Told)
saying = fmap (fmap Said)

-- | Run one command from argv; a failure goes to stderr with its exit code.
main :: (Shell es) => [Text] -> Eff es ExitCode
main argv =
    loadSteps >>= \case
        Left failure -> failed "steps" failure
        Right steps -> case parseCommand steps argv of
            Left said -> usageOut "state" said
            Right (sub, parsed) ->
                either
                    (pure . Left)
                    (noRunAware argv . outageAware . refusalAware . execute steps)
                    parsed
                    >>= either (failed sub) toldOut
  where
    failed sub failure = Console.err (failureText sub failure) $> exitOf failure.exit

-- | Print what a command ended with, to its own streams, and its exit code.
toldOut :: (Console :> es) => Told -> Eff es ExitCode
toldOut = \case
    Said out -> Console.out out $> ExitSuccess
    Woken reminder -> Console.err reminder $> ExitFailure 2
    Unwatched why -> Console.err why $> ExitFailure 1
    Unfinished out why -> Console.out out *> Console.err why $> ExitFailure 3
    Partly exit out why -> Console.out out *> Console.err why $> exitOf exit
    SaidWith out note -> Console.out out *> Console.err note $> ExitSuccess

-- | A failure's exit code.
exitOf :: Exit -> ExitCode
exitOf = \case
    BadInput -> ExitFailure 2
    Outage -> ExitFailure 1
    NotStored -> ExitFailure 3
    NotAnArtifact -> ExitFailure 4

-- | Help asked for goes to stdout, exit 0; a usage error to stderr, exit 2.
usageOut :: (Console :> es) => String -> Usage -> Eff es ExitCode
usageOut program (Usage failure) = case Optparse.renderFailure failure program of
    (text, ExitSuccess) -> Console.out (optparseText text) $> ExitSuccess
    (text, ExitFailure _) -> Console.err (optparseText text) $> ExitFailure 2

{- | @state-hook <name>@: one hook event on stdin, its reply on stdout. Bad
usage or stdin exits 2; past that it never fails the agent: a worktree with no
run it reads is silence, a refusal or an error is context (fail open and tell).
-}
hook :: (Shell es) => [Text] -> Eff es ExitCode
hook argv = case parseHook argv of
    Left said -> usageOut "state-hook" said
    Right name -> do
        input <- Console.readStdin
        case parseHookEvent (LBS.fromStrict input) of
            Left why -> usage ("state-hook " <> hookName name <> ": " <> why)
            Right event ->
                loadSteps >>= \case
                    Left failure ->
                        Console.err (failureText ("hook " <> hookName name) failure) $> ExitFailure 1
                    Right steps -> case wants steps name event of
                        Left why -> usage why
                        Right job ->
                            traverse_ (jobTold steps name input (callOf event)) job $> ExitSuccess
  where
    usage line = Console.err (line <> "\n") $> ExitFailure 2

-- | Print a job's reply; a refusal or a disk or git error is told as the reply.
jobTold ::
    (Shell es) => Steps -> HookName -> BS.ByteString -> Call -> Job -> Eff es ()
jobTold steps name input call job = do
    said <- try (refusalAware (Right <$> jobReply steps name input call job))
    -- aeson encodes UTF-8, so the reply decodes whole.
    traverse_ (Console.out . decodeUtf8 . LBS.toStrict) . encodeReply $ case said of
        Right (Right reply) -> reply
        Right (Left failure) -> toldOf job (failureText ("hook " <> hookName name) failure)
        Left e -> toldOf job (hookError name e)

{- | @poster post@ and @poster posted@, on the pull request of the
repository @GH_REPO@ names. Exit 0 done; 1 gave up, or GitHub did not
answer: a rerun resumes; 2 bad usage, repository or plan, before any call.

A rerun posts only what the markers on the pull request do not show. That
holds for one poster at a time: the workflow's per-PR post concurrency
group keeps a second from seeing the same part missing and posting it too.
-}
poster ::
    ( Clock :> es
    , Console :> es
    , Environment :> es
    , Gh :> es
    , Random :> es
    , RoFileSystem :> es
    ) =>
    [Text] ->
    Eff es ExitCode
poster argv = case parsePoster argv of
    Left said -> usageOut "poster" said
    Right command -> do
        named <- lookupEnv "GH_REPO"
        case Artifact.parseRepo . Text.pack =<< named of
            Nothing -> refused "GH_REPO must name the repository as OWNER/REPO"
            -- A REST call hands back gh's error rather than throwing an outage.
            Just repo -> case command of
                Post args -> postReport repo args
                AskPosted number sha -> askPosted repo number sha
  where
    refused why = Console.err ("poster: " <> why <> "\n") $> ExitFailure 2
    failed why = Console.err ("poster: " <> why <> "\n") $> ExitFailure 1
    postReport repo args =
        FileSystem.readText args.report >>= \case
            Nothing -> refused ("no plan at " <> Text.pack args.report)
            Just raw -> case decodePostPlan (encodeUtf8 raw) of
                Left why -> refused ("the plan at " <> Text.pack args.report <> ": " <> Text.pack why)
                Right plan ->
                    posting repo args.pr plan.headSha (Step.post args.deadline (capPlan plan)) >>= \case
                        Right () -> pure ExitSuccess
                        Left why -> failed why
    askPosted repo number sha =
        listPosted repo number >>= \case
            Right observed ->
                Console.out (if Ledger.posted sha observed then "true\n" else "false\n")
                    $> ExitSuccess
            Left why -> failed why

{- | Run the step's actions on GitHub until all is posted, or why not. Each
continuation gets the time its action ended; a write's, fresh randomness.
-}
posting ::
    (Clock :> es, Gh :> es, Random :> es) =>
    Artifact.Repo ->
    PrNumber ->
    Artifact.Sha ->
    Step.Action ->
    Eff es (Either Text ())
posting repo number sha = \case
    Step.List continue -> do
        listing <- listPosted repo number
        at <- Clock.now
        share <- fractionOf <$> randomBytes 8
        again (continue at share listing)
    Step.Write write continue -> do
        let (path, payload) = request repo number sha write
        result <- Gh.restPost path payload
        at <- Clock.now
        share <- fractionOf <$> randomBytes 8
        again (continue at share result)
    Step.Sleep wait continue -> Clock.sleep wait *> Clock.now >>= again . continue
    Step.Done -> pure (Right ())
    Step.GaveUp why -> pure (Left (stoppedText why))
  where
    again = posting repo number sha

{- | The pull request's reviews and review comments, or why GitHub did not
list them: a list that failed or timed out, or one that is no list of posts.
-}
listPosted ::
    (Gh :> es) => Artifact.Repo -> PrNumber -> Eff es (Either Text Ledger.Observed)
listPosted repo number = runExceptT $ do
    reviews <- listed ReviewList (reviewsPath repo number)
    Ledger.Observed reviews <$> listed CommentList (commentsPath repo number)
  where
    listed listing path@(ApiPath shown) =
        ExceptT $
            Gh.restList path <&> \case
                ListTimeout -> Left ("gh api " <> shown <> ": no list in time")
                ListFailed why -> Left why
                Listed pages ->
                    Bifunctor.first
                        (\why -> "gh api " <> shown <> ": not a list of posts: " <> Text.pack why)
                        (decodePosted listing pages)

{- | Why the caller's calls are denied, its bound run taken over by another
session ('Route.takenOver'). A caller with no session, or a log that does
not read, is not told so: the route goes on as before.
-}
takenOverOf ::
    (Log :> es) => Call -> RunId -> [StateCall] -> Eff es (Maybe Text)
takenOverOf call run calls = case call.session of
    Nothing -> pure Nothing
    Just session ->
        Log.readUntil run Nothing <&> \case
            Right logged ->
                Route.takenOver run session (latestClaim logged.events) calls
            Left _ -> Nothing

{- | A hook's reply to its job: how work begins needs no run, a lead skill
marking its agent a lead; a route denies a @state@ call at another run than
the caller's, a subagent's chief command, a @state init@ with a command after it and an unbound lead's write; the rest is what the caller's run says. A disk or git error is context naming the run once one is
known: the bound one, then the one found. One before either, such as reading
the caller's binding, names none, as no run is known yet.
-}
jobReply ::
    (Shell es) => Steps -> HookName -> BS.ByteString -> Call -> Job -> Eff es Reply
jobReply steps name input call job = case job of
    Begins begin -> replyOf job <$> begunText steps call begin
    -- A subagent's parentless init is told first: its fix is a new init line.
    -- Neither subagent denial reads the binding, so one bound to no run is told too.
    Routes (RunsShell command)
        | Just why <-
            (call.agent *> Route.parentlessInit steps command)
                <|> (call.agent *> Route.chiefOnly steps command)
                <|> Route.initNotLast command ->
            pure (Deny why)
    Routes gate ->
        lateBind steps call *> callerBinding call >>= \(slot, bound) ->
            maybe Quiet Deny
                <$> maybe (unboundGate call slot gate) (boundGate steps call gate) bound
    Asks want ->
        lateBind steps call *> callerBinding call >>= \(slot, bound) -> do
            answer <-
                answering name bound (wantAnswer steps name input call want slot bound)
            -- Asked after the spawn's own write: what it logged decides the deny.
            unadmitted <- case spawnCallOf want of
                Just toolCall ->
                    boundOrHere call bound >>= maybe (pure Nothing) (`spawnUnadmitted` toolCall)
                Nothing -> pure Nothing
            pure $ case (unadmitted, answer) of
                (Just why, _) -> Deny why
                (Nothing, Says said) -> replyOf job said
                (Nothing, Denies why _) -> Deny why
    Binds bind ->
        callerBinding call >>= \(slot, bound) ->
            replyOf job
                <$> telling name bound (bindAnswer steps name call bind slot bound)
    Ends end -> replyOf job <$> agentsEnded steps input call end
    -- Another session than chief's refuses it: the usual case, and told to nobody.
    Sends sent -> Quiet <$ chiefSent call.session sent

-- | What a beginning agent is told: how its work begins, after the marks it leaves.
begunText :: (Shell es) => Steps -> Call -> Hook.Begin -> Eff es Text
begunText steps call begin = case begin of
    Hook.TypedSkill skill typed ->
        (unlinked <>) <$> ((<>) <$> markLead call skill <*> stashGoal call typed)
    Hook.CalledSkill skill -> (unlinked <>) <$> markLead call skill
    Hook.SpawnedLead -> unlinked <$ leadStarted call
    Hook.SpawnedWorker role ->
        (\run -> beginText steps run begin) <$> workerStarted steps call role
  where
    unlinked = beginText steps Nothing begin

{- | Why the gate denies a call of a caller bound to this run: its run taken
over, a @state@ call that strays to another run, or a spawn the run holds.
-}
boundGate :: (Shell es) => Steps -> Call -> Gate -> RunId -> Eff es (Maybe Text)
boundGate steps call gate run = case gate of
    RunsShell command -> case stateCalls steps call.cwd command of
        [] -> pure Nothing
        -- A removed worktree's run is done: no call strays from it.
        calls -> maybe (pure Nothing) (callsHeld call run calls) =<< standingRun run
    Edits _ -> pure Nothing
    Writes _ -> pure Nothing
    Spawns spawned toolCall -> spawnHeld call.session run spawned toolCall

-- | Why these @state@ calls are denied, their caller's run standing at this worktree.
callsHeld ::
    (Shell es) => Call -> RunId -> [StateCall] -> FilePath -> Eff es (Maybe Text)
callsHeld call run calls at =
    takenOverOf call run calls >>= \case
        Just why -> pure (Just why)
        Nothing ->
            route run at <$> traverse (\c -> (c,) <$> targetAt c.dir) calls

{- | Why the gate denies a call of a caller bound to no run ('Route.gate'):
none for an agent that leads nothing.
-}
unboundGate :: (Shell es) => Call -> Maybe Slot -> Gate -> Eff es (Maybe Text)
unboundGate call slot gate = do
    began <- skillBegun slot
    let lead = leadOf call.caller began
    resumable <- case lead of
        SkillLead _ -> liveHere call.cwd
        RoleLead -> pure Nothing
        RootLead _ -> pure Nothing
        NotLead -> pure Nothing
    pure (Route.gate lead resumable gate)

-- | The lead skill the slot's agent began, if any ('markLead').
skillBegun :: (RoFileSystem :> es) => Maybe Slot -> Eff es (Maybe LeadSkill)
skillBegun = slotRead leadFile (leadSkill . Text.strip)

{- | The context limits @AGENT_CONTEXT_LIMITS@ names (@hooks/context.json@):
none when it names no file, so the hook records nothing. A file that does not
read is told.
-}
contextLimits ::
    (Environment :> es, RoFileSystem :> es) =>
    Eff es (Either Text (Maybe ContextLimits))
contextLimits =
    lookupEnv "AGENT_CONTEXT_LIMITS" >>= \case
        Nothing -> pure (Right Nothing)
        Just path ->
            FileSystem.readText path <&> \case
                Nothing -> Left (unread path "no such file")
                Just text ->
                    bimap
                        (unread path . Text.pack)
                        Just
                        (Aeson.eitherDecodeStrict (encodeUtf8 text))
  where
    unread path why =
        "state hook context: AGENT_CONTEXT_LIMITS "
            <> Text.pack path
            <> ": "
            <> why
            <> "\n"

{- | Why the run holds its lead's spawn of this role ("Processes.Handover.Logic.Relay"),
naming the run: none for a run whose log does not read.
-}
spawnHeld ::
    (Shell es) =>
    Maybe SessionId ->
    RunId ->
    Maybe AgentRole ->
    Maybe ToolCallId ->
    Eff es (Maybe Text)
spawnHeld session run spawned toolCall = do
    launcher <- relayLauncher
    onLog (\_ loaded -> ([], Right (heldText launcher loaded))) run
        <&> either (const Nothing) (fmap (aboutRun run))
  where
    heldText launcher loaded =
        Relay.spawnHeldText
            (strictness loaded.state.start)
            (Relay.modeOf session (keptLines loaded))
            ( relayEnding
                launcher
                loaded.state
                (worktreeOf loaded.state.start loaded.logged)
                (keptEvents loaded)
            )
            <$> spawnRefusalIn session loaded spawned toolCall

{- | Why the spawn hook denies this call of the lead's: the ready list's
refusal its own write logged for it ('runAnswer'), naming the run. A relay's
refusal is the route hook's to tell ('spawnHeld'); a log that does not read
denies nothing.
-}
spawnUnadmitted :: (Log :> es) => RunId -> ToolCallId -> Eff es (Maybe Text)
spawnUnadmitted run toolCall =
    Log.readUntil run Nothing <&> \case
        Right logged ->
            aboutRun run
                <$> listToMaybe
                    [ told
                    | envelope <- toList logged.events
                    , SelfResumed step@(SpawnRefused _ why) <- [envelope.event]
                    , envelope.source == selfResumeSource run (Just toolCall) step
                    , Just told <- [Relay.unadmittedText why]
                    ]
        Left _ -> Nothing

-- | The call of a lead's spawn, when it names one: the spawn hook may deny it.
spawnCallOf :: Want -> Maybe ToolCallId
spawnCallOf = \case
    SpawnRole _ spawn _ _ -> (.toolCall) <$> spawn
    ResumeRun _ -> Nothing
    StartsSpan _ -> Nothing
    Hook.HandedBack {} -> Nothing
    SpanHandback {} -> Nothing
    ContextGrew {} -> Nothing

{- | The deadline @REVIEW_DEADLINE@ gives the run: none when unset. A
value that is no deadline is refused, never read as none: a run would
then outlive its job.
-}
runDeadline :: (Environment :> es) => Eff es (Either Failure (Maybe UTCTime))
runDeadline =
    traverse (deadline . Text.pack) <$> lookupEnv "REVIEW_DEADLINE"
  where
    deadline raw = maybe (Left (noDeadline raw)) Right (epochDeadline raw)
    noDeadline raw =
        Failure
            BadInput
            ("REVIEW_DEADLINE " <> raw)
            "it is no whole number of seconds since the Unix epoch"
            ( pure
                "unset REVIEW_DEADLINE  # a run with no deadline; else export it as epoch seconds"
            )

{- | The op of each tool the harness names ('harnessTools'): the tool's
name, which only the harness knows, is read where it is printed.
-}
toolsOffered :: (Environment :> es) => Eff es (Set Ask.Op)
toolsOffered = Set.fromList . map toolOp . Map.keys <$> harnessTools

-- | The tools the harness names, each in its variable ('toolVariable'): none when unset or empty.
harnessTools :: (Environment :> es) => Eff es Tools
harnessTools = Map.fromList . catMaybes <$> traverse named [minBound .. maxBound]
  where
    named tool =
        lookupEnv (toolVariable tool) <&> \case
            Just name@(_ : _) -> Just (tool, ToolName (Text.pack name))
            _ -> Nothing

toolVariable :: HarnessTool -> String
toolVariable = \case
    SpawnerTool -> "STATE_SPAWNER"
    ContinuerTool -> "STATE_CONTINUER"

toolOp :: HarnessTool -> Ask.Op
toolOp = \case
    SpawnerTool -> Ask.Spawner
    ContinuerTool -> Ask.Continuer

-- | The launcher @AGENT_RELAY@ names, which starts a successor session: none when unset or empty.
relayLauncher :: (Shell es) => Eff es (Maybe Text)
relayLauncher =
    fmap Text.pack . Monad.mfilter (not . null) <$> lookupEnv "AGENT_RELAY"

{- | Why the run refuses this session's spawn of this role, by this call:
none once the run is over. The spawn and route hooks both ask, in either
order, so the call's own span, which the spawn hook logs, is left out.
-}
spawnRefusalIn ::
    Maybe SessionId ->
    Loaded ->
    Maybe AgentRole ->
    Maybe ToolCallId ->
    Maybe SpawnRefusal
spawnRefusalIn session run spawned toolCall
    | State.over run.state = Nothing
    | otherwise =
        Relay.spawnRefusal
            (Relay.spawnMode (drainPace run.state.start.flow) (Relay.modeOf session logged))
            (Relay.owing session (filter (not . ownSpan) logged))
            (Relay.childLeadsAtWork run.state)
            spawned
  where
    logged = keptLines run
    ownSpan envelope =
        Just envelope.source == (spanStartedSource run.state.run <$> toolCall)

-- | What a drain does to the lead of a run of this flow.
drainPace :: RunFlow -> Relay.DrainPace
drainPace = Relay.paceOf . runFlowName

-- | Marks the caller a lead of the skill it began; a disk error is told, the skill begins regardless.
markLead :: (Shell es) => Call -> LeadSkill -> Eff es Text
markLead call skill =
    inSlot BeginHook call $ \slot ->
        writeWhole (leadFile slot) (leadSkillName skill <> "\n")

{- | Keeps the goal typed with a lead skill in the caller's slot, for the
bind of its @state init@ to log ('sessionBound'). A take-over, or no words,
removes an older one, so a stale goal never reaches a run. A disk error is
told.
-}
stashGoal :: (Shell es) => Call -> Maybe Hook.Typed -> Eff es Text
stashGoal call typed =
    inSlot BeginHook call $ \slot -> case typed of
        Just (Hook.Goal goal) -> writeWhole (goalFile slot) (verbatimText goal)
        Just Hook.Resume -> FileSystem.removeFile (goalFile slot)
        Nothing -> FileSystem.removeFile (goalFile slot)

{- | Keeps the model a session started with in the caller's slot, for the
bind of its @state init@ to log ('sessionBound'): the session starts before
its run does. A start that names none removes an older one. A disk error is
told.
-}
stashModel :: (Shell es) => HookName -> Call -> Maybe Model -> Eff es Text
stashModel name call model =
    inSlot name call $ \slot -> case model of
        Just named -> writeWhole (modelFile slot) (renderModel named)
        Nothing -> FileSystem.removeFile (modelFile slot)

-- | Changes the caller's slot, if it has one: silent, but a disk error is told.
inSlot :: (Shell es) => HookName -> Call -> (Slot -> Eff es ()) -> Eff es Text
inSlot name call change =
    slotFor call.session (keyOf call.agent)
        >>= maybe (pure "") (telling name Nothing . ("" <$) . change)

-- | What an act says; a disk or git error is its text too, naming the run when one is known.
telling :: HookName -> Maybe RunId -> Eff es Text -> Eff es Text
telling name run act = try act <&> either (aboutKnown run . hookError name) id

-- | 'telling' for a want, whose run may deny the call.
answering :: HookName -> Maybe RunId -> Eff es Answer -> Eff es Answer
answering name run act = try act <&> either (Says . aboutKnown run . hookError name) id

{- | What a run answers a want: context to tell, or a deny of the call with
the worker's why ('handbackVerdict') and the context the lead gets once no
call is left to deny.
-}
data Answer
    = Says Text
    | Denies Text Text

{- | An answer as the lead's context, where no call is left to deny: a stashed
hand-back replayed, whose worker is already gone.
-}
answerText :: Answer -> Text
answerText = \case
    Says said -> said
    Denies _ told -> told

-- | An answer with its context changed; a deny's why stays as it is.
mapSaid :: (Text -> Text) -> Answer -> Answer
mapSaid f = \case
    Says said -> Says (f said)
    Denies why told -> Denies why (f told)

-- | A disk or git error a hook tells as context: it never fails the agent.
hookError :: HookName -> IOException -> Text
hookError name e = "state hook " <> hookName name <> ": " <> tshow e

-- | The caller's slot in the session's bindings, and the binding it holds.
callerBinding ::
    (Environment :> es, RoFileSystem :> es) =>
    Call -> Eff es (Maybe Slot, Maybe RunId)
callerBinding call = do
    slot <- slotFor call.session (keyOf call.agent)
    (slot,) <$> slotBinding slot

-- | The binding a slot holds, if any.
slotBinding :: (RoFileSystem :> es) => Maybe Slot -> Eff es (Maybe RunId)
slotBinding = maybe (pure Nothing) (readBinding . bindingFile)

{- | The top of the worktree the store places the run at ('Log.placeOf'),
while it stands: git finds none there once it is removed, its run done.
-}
standingRun ::
    (Git :> es, Log :> es, RoFileSystem :> es) => RunId -> Eff es (Maybe FilePath)
standingRun run =
    Log.placeOf run >>= \case
        Nothing -> pure Nothing
        Just top -> (top <$) <$> toplevelAt top

-- | The top of the git worktree a directory is in, as 'gitAt' reads it.
toplevelAt ::
    (Git :> es, RoFileSystem :> es) => FilePath -> Eff es (Maybe FilePath)
toplevelAt dir = gitAt dir (either (const Nothing) Just <$> Git.toplevel)

{- | What git reads in a directory; none for one in no worktree, or no
directory. Only entering the directory may fail as gone: git failing to
start throws too, a missing binary as does-not-exist, so it is caught apart
and rethrown, a fault to tell, never a removed worktree.
-}
gitAt ::
    (Git :> es, RoFileSystem :> es) =>
    FilePath -> Eff es (Maybe a) -> Eff es (Maybe a)
gitAt dir read' =
    tryJust
        (Monad.guard . isDoesNotExistError)
        (FileSystem.inDirectory dir (try read'))
        >>= \case
            Right (Right found) -> pure found
            Right (Left (e :: IOException)) -> throwIO e
            Left () -> pure Nothing

{- | The checkout a directory is in, as 'gitAt' reads it: its worktree's top
and HEAD, or none in no worktree, or one with no commit yet.
-}
checkoutAt :: (Git :> es, RoFileSystem :> es) => FilePath -> Eff es Checkout
checkoutAt dir =
    fromMaybe NoRepo
        <$> gitAt
            dir
            ( (\top head' -> InRepo <$> either (const Nothing) absPath top <*> head')
                <$> Git.toplevel
                <*> Git.headSha
            )

{- | Where a spawned agent works ('Work.workDir'), read before its span is
logged: its slice's worktree in the run replayed, else the @Worktree:@ its
prompt names, else the run's own, the directory 'atRun' runs a hook in.
-}
spawnCheckout :: (Shell es) => Steps -> RunId -> Spawn -> Eff es Checkout
spawnCheckout steps run spawn = do
    replayedState <- replayedRun run
    let sliceTree = case replayedState of
            Right state ->
                Slice.sliceWorked state.slices (familyOf steps spawn.role) spawn.brief
                    >>= Slice.worktreeOf state.slices
            Left _ -> Nothing
    checkoutAt (Work.workDir sliceTree spawn.brief ".")

{- | The commit the span's checkout is at now, read before its end is
logged: none for a span in no repository, or whose worktree is gone.
-}
spanHead :: (Shell es) => SpanLink -> Eff es (Maybe Sha)
spanHead link =
    Log.readUntil link.run Nothing >>= \case
        Left _ -> pure Nothing
        Right logged -> case (.checkout) <$> lookup link.spanId (Event.spansOf logged.events) of
            Just (InRepo worktree _) -> gitAt (absPathText worktree) Git.headSha
            Just NoRepo -> pure Nothing
            Nothing -> pure Nothing

{- | The worktree a directory is in, with the parent of the run the store
places there ('runAt'); none for a directory in no worktree.
-}
targetAt :: (Shell es) => FilePath -> Eff es (Maybe Target)
targetAt dir =
    toplevelAt dir
        >>= traverse (\top -> Target top <$> (maybe (pure Nothing) parentOf =<< runAt top))
  where
    parentOf run = (>>= parentRun . (.principal)) <$> startedAs run

-- | The run that started a run, if a run did.
parentRun :: Principal -> Maybe RunId
parentRun = \case
    ByRole parent _ _ -> Just parent.run
    ByUser _ -> Nothing
    ByCaller _ -> Nothing

-- | How the run started, by its log's first line: none for a run the store lacks, or whose first line this state cannot read or is no start.
startedAs :: (Log :> es) => RunId -> Eff es (Maybe Start)
startedAs run =
    Log.firstEvent run <&> \case
        Just (Right first) -> Fold.runStart first.event
        Just (Left _) -> Nothing
        Nothing -> Nothing

-- | What a want says at the run its caller answers to ('wantRun'), or where it waits ('delivery').
wantAnswer ::
    (Shell es) =>
    Steps ->
    HookName ->
    BS.ByteString ->
    Call ->
    Want ->
    Maybe Slot ->
    Maybe RunId ->
    Eff es Answer
wantAnswer steps name input call want slot bound = do
    linked <- slotSpan slot
    led <- maybe (pure Nothing) ledRun slot
    let answerer = wantRun want led bound linked
    case delivery want (keyOf call.agent) slot answerer linked of
        Stash at -> do
            -- Stashed before the binding and span are read again, as the spawner's hook links
            -- them before it reads the stash: whichever runs second sees the other's file.
            writeWhole (stashFile at) (decodeUtf8Lenient input)
            boundNow <- readBinding (bindingFile at)
            relinked <- slotSpan (Just at)
            ledNow <- ledRun at
            let answererNow = wantRun want ledNow boundNow relinked
            case delivery want (keyOf call.agent) slot answererNow relinked of
                Stash _ -> pure (Says "")
                ToRun -> Says <$> replayStash steps name at
        ToRun -> wantAt steps name call want answerer linked

{- | A want where it goes: a subagent's hand-back off the flow to the span it
ends, every other to the caller's run.
-}
wantAt ::
    (Shell es) =>
    Steps ->
    HookName ->
    Call ->
    Want ->
    Maybe RunId ->
    Maybe SpanLink ->
    Eff es Answer
wantAt steps name call want bound linked = case want of
    SpanHandback message usage ->
        Says
            <$> maybe (pure "") (endLinked call.session (endingOf message) usage) linked
    Hook.HandedBack {} -> atRun steps name call want bound
    ResumeRun opened ->
        mapSaid . (<>)
            <$> stashModel name call opened.model
            <*> atRun steps name call want bound
    -- The route hook denies an unbound lead's spawn: no agent runs, so its run records none.
    SpawnRole role spawn _ _ -> case bound of
        Just _ -> atRun steps name call want bound
        Nothing -> do
            slot <- slotFor call.session (keyOf call.agent)
            unboundGate call slot (Spawns role ((.toolCall) <$> spawn)) >>= \case
                Just _ -> pure (Says "")
                Nothing -> atRun steps name call want bound
    StartsSpan _ -> atRun steps name call want bound
    ContextGrew {} -> atRun steps name call want bound

-- | How a hand-back of this text ends its agent's span: by the token its line 1 opens with, if any.
endingOf :: Text -> SpanEnding
endingOf message = handbackEnding (tokenOf message) message

-- | The token a hand-back of this text opens line 1 with, if any.
tokenOf :: Text -> Maybe Handback.Token
tokenOf message = either (const Nothing) (.token) (parseHandback message)

{- | A hand-back no step of the run reads, its report its spawner's alone: it
ends its worker's span ('Fold.returnOf'), at its node if it names one,
whatever its report says (one with no token reads as ready). A role of no
step of this flow ('runsNoStep') logs its Gap: lines here, as a step's
hand-back logs them ('handbackPlan'); any other logs none here (a
reviewer's log as 'reviewerTold' settles it). It is silent but for each
Gap: line that logs no gap.
-}
returnedAlone ::
    Steps ->
    OpenGraph ->
    RunState ->
    AgentRole ->
    Maybe AgentId ->
    Maybe WorkerNode ->
    Text ->
    Plan
returnedAlone steps g state role agent node message =
    Plan
        (maybeToList (Fold.returnOf state role agent node (endingOf message)) <> gaps)
        (\_ _ -> printed (unloggedGaps (Handback.messageGapLines message)))
  where
    gaps
        | runsNoStep steps g role =
            Handback.messageGaps (Handback.stepArea (askedAt state)) role message
        | otherwise = []

{- | A reviewer's hand-back the lead pipes in when the hook missed it: it
ends that reviewer's worker as the kernel settles it ('reviewerTold'), with
the events its block adds first, and keeps the text on the event. It ends
the span the slot's worker holds too, if one is open ('Fold.returnOf'), so
no span stays open past its hand-back; a hook's later end of it writes
nothing ('plannedSource'). One the hook or the lead recorded already logs
nothing.
-}
reviewerHandback ::
    Stamp -> Loaded -> AgentRole -> Review.Slot -> ReadAhead -> Text -> Plan
reviewerHandback stamp run role reviewer ahead message
    | Reviewer.holds (State.fuelOf run.state) reviewer move run.state.reviewers =
        reviewerAlready run.state.review.rejected reviewer move
    | otherwise =
        Plan
            (added <> [OfReview (ReviewerMoved reviewer move)] <> maybeToList ended)
            ( \_ new ->
                printed (recordedLines new <> unloggedGaps (Handback.messageGapLines message))
            )
  where
    -- Piped in by hand, it names no span: its findings name none ('Log.RaisedIn').
    (added, told') = reviewerTold stamp run role reviewer Nothing ahead message
    move = ReviewerHandedBack told' (Just message)
    {- A known gap: this end has no usage to report, and a hook's later end
    of the span, which has its real usage, writes nothing: the span is no
    longer open. The replace path ('Fold.endSpan') takes only a span ended
    with no hand-back, so carrying the usage over needs a new parked state in the
    fold and a usage merge in the reports. It costs the span's token count
    only when the lead's pipe lands before the hook's end. -}
    ended =
        Fold.returnOf
            run.state
            role
            Nothing
            (Just (State.OnReviewer reviewer))
            (WithHandback told' message)

{- | What a reviewer's hand-back tells, and the events it adds, which the run
takes ('Attempt.settleAttempt'), raised by its worker's span when known:
its block's as far as it reads, the told keeping what did not read as its
concern; none when the run refuses its
events, so rejected. Its @Gap:@ lines log however it settles,
met at the step the run is at. Its findings' lines read by the diff
sections read before the lock ('readAhead'). A slot the plan lacks is told by its token,
as any hand-back is: the work graph refuses or ignores its end.
-}
reviewerTold ::
    Stamp ->
    Loaded ->
    AgentRole ->
    Review.Slot ->
    Maybe SpanId ->
    ReadAhead ->
    Text ->
    ([Event], Event.Told)
reviewerTold stamp run role reviewer by ahead message =
    case Attempt.attemptCtx
        run.state.start.flow
        (State.fuelOf run.state)
        run.state.review
        run.state.reviewers
        reviewer
        by
        (sectionsAhead ahead) of
        Nothing -> ([], Event.Told (handbackWord (tokenOf message)))
        Just ctx -> case Attempt.settleAttempt ctx here role refusal message of
            (gaps, Attempt.Accepted added word concern) ->
                (added <> gaps, maybe (Event.Told word) (Event.Concerned word) concern)
            (gaps, Attempt.Refused why) -> (gaps, Event.Rejected why)
  where
    here = Handback.stepArea (askedAt run.state)
    refusal added = case commit stamp run (map (Cli,) added) of
        Right _ -> Nothing
        Left refused' ->
            let failure = explainIn run.g run.state refused'
             in Just (failure.what <> " - " <> failure.why)

-- | The span ended with a hand-back in this log.
endedWithHandback :: [Envelope] -> SpanId -> Bool
endedWithHandback logged span' =
    or
        [ ended == span'
        | OfEngine (SpanEnded ended (WithHandback _ _) _ _) <- map (.event) logged
        ]

{- | Ends the span so, logged once ('spanEndedSource') and only while it is
open ('Fold.endSpan'): what was recorded, or why not.
-}
endLinked ::
    (Shell es) =>
    Maybe SessionId -> SpanEnding -> Event.Response -> SpanLink -> Eff es Text
endLinked = endLinkedWith (\_ _ -> [])

{- | 'endLinked', with what else its end records in the same write, given
the run as the span ends: nothing for a span that ended already.
-}
endLinkedWith ::
    (Shell es) =>
    (RunState -> SpanLink -> [(Source, Event)]) ->
    Maybe SessionId ->
    SpanEnding ->
    Event.Response ->
    SpanLink ->
    Eff es Text
endLinkedWith also session spanEnding usage link = do
    head' <- spanHead link
    either (aboutRun link.run . failureText "span") (.text)
        <$> onLog (end head') link.run
  where
    end head' stamp run =
        let more = case spanEnd run.state link.spanId spanEnding usage head' of
                Just ended -> ended : also run.state link
                Nothing -> []
         in record
                (Stamp stamp.ts stamp.head session)
                run
                (map fst more)
                ( Right
                    ( Plan
                        (map snd more)
                        (\_ written -> printed (aboutRun link.run (recordedLines written)))
                    )
                )

{- | The span's end so, with its id, when 'Fold.endSpan' takes it: logged
once ('spanEndedSource'), and once more for a real hand-back replacing the
hand-back-less end it had ('spanReplacedSource').
-}
spanEnd ::
    RunState ->
    SpanId ->
    SpanEnding ->
    Event.Response ->
    Maybe Sha ->
    Maybe (Source, Event)
spanEnd state span' spanEnding usage head' =
    (endSource,) <$> Fold.endSpan state span' spanEnding usage head'
  where
    endSource
        | State.spanOpen state span' = spanEndedSource state.run span'
        | otherwise = spanReplacedSource state.run span'

{- | A slice's worker stopped with its span, as @state slice stopped@
records it: none when the span works no slice of the plan, so a brief
naming another never keeps its span open, or a stop the lead recorded
holds already ('Slice.holds'). A run that is over moves no slice: only its
span ends.
-}
sliceHalted :: RunState -> SpanLink -> [(Source, Event)]
sliceHalted state link =
    [ ( sliceStoppedSource link.run link.spanId
      , OfWorkgraph (SliceMoved slice WorkerStopped)
      )
    | not (State.over state)
    , Just (OnSlice slice) <- [State.spanNode state link.spanId]
    , not (Slice.holds (State.fuelOf state) slice WorkerStopped state.slices)
    , Right _ <- [Work.known Slice.kind slice state.slices]
    ]

-- | The span a slot's agent is linked to, if any.
slotSpan :: (RoFileSystem :> es) => Maybe Slot -> Eff es (Maybe SpanLink)
slotSpan = slotRead spanFile spanLinkIn

-- | What a file of the slot holds: none without a slot or the file, or when it does not parse.
slotRead ::
    (RoFileSystem :> es) =>
    (Slot -> FilePath) -> (Text -> Maybe a) -> Maybe Slot -> Eff es (Maybe a)
slotRead file parse =
    maybe (pure Nothing) (fmap (>>= parse) . FileSystem.readText . file)

-- | The span of the caller, if it is a subagent linked to one.
callerSpan ::
    (Environment :> es, RoFileSystem :> es) => Call -> Eff es (Maybe SpanLink)
callerSpan call = slotSpan =<< slotFor call.session (keyOf call.agent)

-- | A bind: the caller to the run its init printed, or a worker it spawned to the caller's run.
bindAnswer ::
    (Shell es) =>
    Steps -> HookName -> Call -> Bind -> Maybe Slot -> Maybe RunId -> Eff es Text
bindAnswer steps name call bind slot bound = case bind of
    BindSelf run -> telling name (Just run) (selfBound steps call slot run)
    BindSpawned child toolCall worker -> do
        spawner <- boundOrHere call bound
        -- A removed worktree's run is done: it takes no worker.
        placed <- maybe (pure Nothing) (\run -> (run <$) <$> standingRun run) spawner
        childSlot <- slotFor call.session (AgentKey child)
        case (placed, childSlot) of
            (Just run, Just at) -> telling name (Just run) $ do
                -- Linked, then bound, before a stashed hand-back or stop replays, so it ends the span.
                linked <- maybe (pure "") (linkSpan run child at) toolCall
                traverse_ (\_ -> writeBinding (bindingFile at) run) worker
                stashed <- replayStash steps name at
                pure (aboutRun run (foldMap (worksHere child) worker) <> linked <> stashed)
            (Nothing, _) -> pure ""
            (_, Nothing) -> pure ""
  where
    worksHere child role =
        "state: " <> roleText role <> " " <> child.agentIdText <> " works in this run\n"

{- | The caller bound to the run its own init printed, its session, model and
goal logged there: the goal it typed, else the brief it was spawned with. What
fails is told.
-}
selfBound :: (Shell es) => Steps -> Call -> Maybe Slot -> RunId -> Eff es Text
selfBound steps call slot run = do
    traverse_ (bindSelf run) slot
    typed <- slotRead goalFile parseVerbatim slot
    briefed <- maybe (spawnBrief slot) (pure . Right . Just) typed
    model <- slotRead modelFile modelIn slot
    let (told, goal) = either (\failure -> (failureText "bind" failure, Nothing)) ("",) briefed
    sessionBound steps call model goal run >>= \case
        Right () -> told <$ traverse_ (FileSystem.removeFile . goalFile) slot
        Left failure -> pure (told <> failureText "bind" failure)

{- | The subagent linked in its slot. One the run's log binds already is
never moved: its start bound it by its prompt, and a spawn of the same
prompt may have started that span, so its slot keeps its newest bind. An
unbound one is bound, under the lock, to the span this call started, its
'SpanBound' logged once ('boundLine'), unless another agent's start took
that span by its prompt: then its own start binds it later. Nothing when
the call started none.
Its failure to read is told.
-}
linkSpan :: (Shell es) => RunId -> AgentId -> Slot -> ToolCallId -> Eff es Text
linkSpan run agent at toolCall =
    onLog linking run >>= \case
        Right (Just link) -> "" <$ writeLink link at
        Right Nothing -> pure ""
        Left failure -> pure (aboutRun run (failureText "bind" failure))
  where
    linking stamp loaded =
        case (boundTo loaded.logged, spanOfCall run toolCall loaded.logged) of
            (Just bound, _) -> ([], Right (Just (SpanLink run bound)))
            (Nothing, Just started)
                | started `Set.member` boundToOthers (AgentKey agent) loaded.logged ->
                    ([], Right Nothing)
                | otherwise ->
                    let link = SpanLink run started
                     in (Just link <$) <$> boundLine agent link stamp loaded
            (Nothing, Nothing) -> ([], Right Nothing)
    boundTo logged =
        listToMaybe . reverse $
            [ spanId
            | e <- toList logged
            , OfEngine (SpanBound spanId bound) <- [e.event]
            , bound == agent
            ]

{- | The brief a spawned lead was spawned with, when its slot links it to its
span ('linkSpan'): its run's goal, as no typed goal reaches a subagent. None
for an unlinked agent: a foreground spawn links its agent only once it ended.
-}
spawnBrief ::
    (Shell es) => Maybe Slot -> Eff es (Either Failure (Maybe Verbatim))
spawnBrief slot =
    slotSpan slot >>= \case
        Nothing -> pure (Right Nothing)
        Just link ->
            onLog (\_ loaded -> ([], Right (briefOf link.spanId loaded.logged))) link.run
  where
    briefOf spanId logged =
        listToMaybe
            [ given
            | (started, spawn) <- spansOf logged
            , started == spanId
            , Just given <- [parseVerbatim spawn.brief]
            ]

{- | The caller's session started on the run its @state init@ bound it to,
logged once, by the session's own facts and the model its start asked for
('stashModel', 'initSession'). A new session lost
every agent the run had at work, as a fresh start does ('restartOf'): a resume
from a session whose start hook read another worktree's run still sends them
again. The goal the caller typed with its lead skill ('stashGoal'), else the
brief it was spawned with ('spawnBrief'), is the run's instructed goal, as
@init --goal@ logs it, unless the run has one: a goal given to init, or a
resumed run's own, wins.
-}
sessionBound ::
    (Shell es) =>
    Steps ->
    Call ->
    Maybe Model ->
    Maybe Verbatim ->
    RunId ->
    Eff es (Either Failure ())
sessionBound steps call model typed run = Monad.void <$> onLog start run
  where
    start stamp loaded =
        let events = started loaded <> goal loaded
         in record
                (Stamp stamp.ts stamp.head call.session)
                loaded
                (Cli <$ events)
                (Right (Plan events (\_ _ -> mempty)))
    started loaded = case initSession call model loaded.logged of
        Just session ->
            OfEngine (SessionStarted session)
                : maybeToList (restartOf steps Startup loaded.state)
        Nothing -> []
    goal loaded = case (typed, goalOf loaded.state) of
        (Just text, Nothing) -> [OfNote (Instructed (Instruction GoalInstruction text Nothing) Nothing)]
        (Just _, Just _) -> []
        (Nothing, _) -> []

-- | The agent bound to the run its own init printed, and marked its lead ('ledFile').
bindSelf :: (WrFileSystem :> es) => RunId -> Slot -> Eff es ()
bindSelf run slot = do
    writeBinding (bindingFile slot) run
    writeWhole (ledFile slot) (runIdText run <> "\n")

-- | The caller's run: its binding's, else the run of the worktree a lead runs in, as the lead may be unbound.
boundOrHere :: (Shell es) => Call -> Maybe RunId -> Eff es (Maybe RunId)
boundOrHere call bound = maybe (pure Nothing) lookedUp (resolve (keyOf call.agent) bound call.cwd)

-- | The run a hook's lookup finds: the bound one, or the one the store places at the directory's worktree ('runAt').
lookedUp :: (Shell es) => Lookup -> Eff es (Maybe RunId)
lookedUp = \case
    BoundRun run -> pure (Just run)
    RunAt dir -> maybe (pure Nothing) runAt =<< toplevelAt dir

{- | What an agent's stop ends: the stopped agent's span, unless its
hand-back ended it, and its child run ('agentEnded'), and the stopper's
children not running on. A stopper waits on its foreground children, so a
child of its run absent from the agents running ended unseen, as a lead's
stop of its child tells nothing at the child. Each is told only when its log
refuses or does not read.
-}
agentsEnded ::
    (Shell es) => Steps -> BS.ByteString -> Call -> End -> Eff es Text
agentsEnded steps input call = \case
    -- The lead stopped it: a slice's worker it was is stopped too.
    StopsAgent agent -> stopped sliceHalted (const True) agent
    Stops key running usage message waits requests -> do
        waited <-
            maybe
                (pure "")
                (observed . fmap Observation.WatchdogWaited)
                (NonEmpty.nonEmpty waits)
        own <- ownEnded key usage message
        stopper <- boundOrHere call . snd =<< callerBinding call
        unseen <- maybe (pure "") (unseenEnded key running) stopper
        -- Last: a store that refuses the counts has ended every span already.
        usageStored call.session key requests
        pure (waited <> own <> unseen)
    -- Ends as a stop with no closing message would; the harness sends no running list, so no other agent ends.
    Fails key kind detail ->
        (<>)
            <$> observed (pure (Observation.AgentErrored key kind detail))
            <*> ownEnded key Event.unreported Nothing
    EndsSession reason peak -> observed (pure (Observation.SessionEnded reason peak))
  where
    observed = observedInSession input call.session
    -- The session's other agents, no longer running: each one's span and child run in the stopper's run.
    unseenEnded key running run = do
        agents <- sessionAgents call.session
        Text.concat
            <$> traverse
                (stopped (\_ _ -> []) (== run))
                [agent | agent <- agents, agent `notElem` running, AgentKey agent /= key]
    stopped also under agent =
        (<>)
            <$> spanStopped also call.session under agent
            <*> agentEnded steps call.session under agent
    -- A subagent's own end: its span and child run. The lead's ends neither.
    ownEnded key usage message = case key of
        AgentKey agent ->
            (<>)
                <$> ownStop agent usage message
                <*> agentEnded steps call.session (const True) agent
        Main -> pure ""
    -- A foreground agent stops before its spawner's hook links its span: its stop waits for it.
    ownStop agent usage message =
        slotFor call.session (AgentKey agent) >>= \case
            Nothing -> pure ""
            Just at ->
                slotSpan (Just at) >>= \case
                    Just link -> endLinked call.session (NoHandback message) usage link
                    Nothing -> do
                        writeWhole (stopFile at) (decodeUtf8Lenient input)
                        slotSpan (Just at) >>= maybe (pure "") (const (replayStash steps StopHook at))

{- | The requests a stop reported, stored as this agent's of the session,
beside every run. One that makes no row, or every one of a stop of no known
session, is counted on stderr, so an adapter's bug never reads as no usage.
-}
usageStored ::
    (Console :> es, Log :> es) => Maybe SessionId -> Key -> Requests -> Eff es ()
usageStored session key requests = do
    let parsed known = rights . map (parseUsageRow . Usage.normalized known key) $ requests.reported
        rows = foldMap parsed session
        made = genericLength requests.reported + requests.unread :: Natural
        dropped = made - genericLength rows
    traverse_ Log.appendUsage (NonEmpty.nonEmpty rows)
    Monad.when (dropped > 0) $
        Console.err
            ( "state-hook stop: dropped "
                <> tshow dropped
                <> " of "
                <> tshow made
                <> " requests' token counts\n"
            )

{- | The observations the hook's input told, logged in every run the session
is bound to, by its lead or any of its agents, in any state: a run that
stopped too. Each is keyed on the input and its place in it, so a hook fired
twice logs nothing new. Each run whose log refuses or does not read is told.
-}
observedInSession ::
    (Shell es) =>
    BS.ByteString ->
    Maybe SessionId ->
    NonEmpty Observation.Observation ->
    Eff es Text
observedInSession input session seen =
    sessionRuns session >>= fmap Text.concat . traverse observedIn
  where
    observedIn run =
        either (aboutRun run . failureText "stop") (const "")
            <$> onLog
                ( \stamp loaded ->
                    record
                        (Stamp stamp.ts stamp.head session)
                        loaded
                        sources
                        (Right (Plan events (\_ _ -> mempty)))
                )
                run
    events = Observed <$> toList seen
    sources = Hook.observedInputSources (decodeUtf8Lenient input)

-- | The runs the session's bindings name, each once: its lead's and its agents'.
sessionRuns ::
    (Environment :> es, RoFileSystem :> es) => Maybe SessionId -> Eff es [RunId]
sessionRuns session = do
    agents <- sessionAgents session
    slots <- catMaybes <$> traverse (slotFor session) (Main : map AgentKey agents)
    Set.toList . Set.fromList . catMaybes
        <$> traverse (readBinding . bindingFile) slots

{- | The agent's span ended with no hand-back, when it is linked to one in a
run this takes and still open, with what else its end records
('endLinkedWith'). Seen from another agent's hook, its tokens are unknown.
-}
spanStopped ::
    (Shell es) =>
    (RunState -> SpanLink -> [(Source, Event)]) ->
    Maybe SessionId ->
    (RunId -> Bool) ->
    AgentId ->
    Eff es Text
spanStopped also session under agent =
    slotFor session (AgentKey agent)
        >>= slotSpan
        >>= maybe
            (pure "")
            (endLinkedWith also session (NoHandback Nothing) Event.unreported)
            . Monad.mfilter (under . (.run))

-- | The subagents with a slot in the session's bindings.
sessionAgents ::
    (Environment :> es, RoFileSystem :> es) => Maybe SessionId -> Eff es [AgentId]
sessionAgents session =
    maybe (pure []) (fmap slottedAgents . FileSystem.listDirectory . sessionDir)
        =<< slotFor session Main

{- | An agent ended with no hand-back, logged once: 'AgentEnded' in the child
run it leads ('ledRun'), when a parent the test takes started it, then in
that parent the child's stop, when the child is untasked
('Fold.agentEndedIn'). An agent leading no child run, a plain worker or one
in a child run, records nothing: a return would fake its hand-back. Nor does
a child run whose @state next@ hands back now: one over, asking up or
awaiting made its hand-back, or makes it once resumed. The run's own
worktree goes when the run is over ('leaving'): its lead runs no more there.
-}
agentEnded ::
    (Shell es) =>
    Steps -> Maybe SessionId -> (RunId -> Bool) -> AgentId -> Eff es Text
agentEnded steps session under agent =
    slotFor session (AgentKey agent) >>= maybe (pure Nothing) ledRun >>= \case
        Nothing -> pure ""
        Just run ->
            onRunLog end run >>= \case
                NoRun -> pure ""
                Ran (Left failure) -> pure (failureText "stop" failure)
                Ran (Right (parent, gone)) -> do
                    told <-
                        maybe
                            (pure "")
                            (fmap (either (failureText "stop") (const "")) . onLog (stopping run))
                            parent
                    (told <>) <$> maybe (pure "") runWorktreesRemoved gone
  where
    sessioned stamp = Stamp stamp.ts stamp.head session
    noted = Right . (`Plan` (\_ _ -> mempty))
    end stamp run =
        let (new, result) = ended stamp run
         in (new, (,leaving Place.LeadEnded run new) <$> result)
    ended stamp run = case run.state.start.principal of
        ByRole parent _ _
            | under parent.run && not (handsBackNow steps stamp run) ->
                fmap
                    (Just parent.run <$)
                    ( record
                        (sessioned stamp)
                        run
                        [Hook.agentEndedSource run.state.run agent]
                        (noted [OfEngine (AgentEnded agent)])
                    )
        ByRole {} -> ([], Right Nothing)
        ByUser _ -> ([], Right Nothing)
        ByCaller _ -> ([], Right Nothing)
    stopping child stamp run =
        record
            (sessioned stamp)
            run
            [Hook.agentReturnedSource run.state.run agent]
            (noted (maybeToList (Fold.agentEndedIn run.state child agent)))

{- | The run the slot's agent leads: the one it is bound to, when its own init
bound it there. A worker bound to its spawner's run, or a session from before
the marker, leads none.
-}
ledRun :: (RoFileSystem :> es) => Slot -> Eff es (Maybe RunId)
ledRun slot = do
    bound <- readBinding (bindingFile slot)
    led <- (>>= parseRunId . Text.strip) <$> FileSystem.readText (ledFile slot)
    pure (Monad.mfilter (`elem` led) bound)

-- | Whether the run's @state next@ hands it back now, read with no GitHub facts: what it delivers ('handsBack').
handsBackNow :: Steps -> Stamp -> Loaded -> Bool
handsBackNow steps stamp run = handsBackOn settled.state.start advice.action
  where
    (_, settled, _, advice) = settledAdvice steps nothingRead stamp run

{- | The hand-back, then the stop, stashed in a subagent's slot, recorded
where its binding and span are now, each then removed; nothing when none is.
Recorded twice when two hooks replay them at once, each is logged once
('loggedAlready', 'spanEndedSource'), and a stop after its hand-back ends no
span.
-}
replayStash :: (Shell es) => Steps -> HookName -> Slot -> Eff es Text
replayStash steps name slot = do
    bound <- readBinding (bindingFile slot)
    linked <- slotSpan (Just slot)
    let told what file =
            aboutKnown
                (bound <|> ((.run) <$> linked))
                ( "state: the "
                    <> what
                    <> " stashed at "
                    <> Text.pack file
                    <> " is no "
                    <> what
                    <> "; removed\n"
                )
    led <- ledRun slot
    handedBack <- replayFile (stashFile slot) (told "hand-back") $ \event ->
        handbackAsked steps event <&> \want ->
            answerText
                <$> wantAt steps name (callOf event) want (wantRun want led bound linked) linked
    stoppedSo <- replayFile (stopFile slot) (told "stop") $ \event ->
        stopTold event <&> \(message, usage) ->
            maybe
                (pure "")
                (endLinked (callOf event).session (NoHandback message) usage)
                linked
    pure (handedBack <> stoppedSo)

-- | What a stashed hand-back asks of a run: none for an event that is no hand-back.
handbackAsked :: Steps -> Hook.HookEvent -> Maybe Want
handbackAsked steps event =
    either (const Nothing) (>>= asked) (wants steps HandbackHook event)
  where
    asked = \case
        Asks want -> Just want
        Binds _ -> Nothing
        Routes _ -> Nothing
        Begins _ -> Nothing
        Ends _ -> Nothing
        Sends _ -> Nothing

-- | A stashed stop's closing message and usage: none for an event that is no stop.
stopTold :: Hook.HookEvent -> Maybe (Maybe Text, Event.Response)
stopTold = \case
    Hook.AgentStop _ _ usage message _ _ -> Just (message, usage)
    -- A failed agent's stashed error ends its span as a stop with no message.
    Hook.AgentError {} -> Just (Nothing, Event.unreported)
    Hook.SessionStart _ _ -> Nothing
    Hook.BeforeTool {} -> Nothing
    Hook.AfterTool {} -> Nothing
    Hook.AgentStart _ -> Nothing
    Hook.PromptExpansion {} -> Nothing
    Hook.SessionEnded {} -> Nothing

-- | The hook event stashed in this file, recorded by this act, then removed; one the act takes not is told.
replayFile ::
    (Shell es) =>
    FilePath ->
    (FilePath -> Text) ->
    (Hook.HookEvent -> Maybe (Eff es Text)) ->
    Eff es Text
replayFile file told act =
    FileSystem.readText file >>= \case
        Nothing -> pure ""
        Just stash -> do
            said <- case act
                =<< either (const Nothing) Just (parseHookEvent (LBS.fromStrict (encodeUtf8 stash))) of
                Just recording -> recording
                Nothing -> pure (told file)
            FileSystem.removeFile file
            pure said

{- | What the caller's run says to a want, in the worktree the store places
it at; nothing when it has none, or its worktree was removed.
-}
atRun ::
    (Shell es) => Steps -> HookName -> Call -> Want -> Maybe RunId -> Eff es Answer
atRun steps name call want bound =
    boundOrHere call bound >>= \case
        Nothing -> pure (Says "")
        Just run ->
            standingRun run >>= \case
                Just top -> FileSystem.inDirectory top (hookAnswer steps name call want run)
                Nothing -> pure (Says "")

-- | A key's slot in the session's bindings; none without a session or a store root.
slotFor :: (Environment :> es) => Maybe SessionId -> Key -> Eff es (Maybe Slot)
slotFor session key =
    (\root -> do at <- root; named <- session; slotOf at named key) <$> bindingsRoot

bindingsRoot :: (Environment :> es) => Eff es (Maybe FilePath)
bindingsRoot = storeRoot <$> lookupEnv "XDG_STATE_HOME" <*> lookupEnv "HOME"

-- | A binding file's binding; a file that holds none is no binding.
readBinding :: (RoFileSystem :> es) => FilePath -> Eff es (Maybe RunId)
readBinding path = (>>= bindingIn) <$> FileSystem.readText path

writeBinding :: (WrFileSystem :> es) => FilePath -> RunId -> Eff es ()
writeBinding path run = writeWhole path (renderBinding run <> "\n")

-- | A file of the bindings' store, whole, as hooks of one session may run at once.
writeWhole :: (WrFileSystem :> es) => FilePath -> Text -> Eff es ()
writeWhole path text = do
    FileSystem.createDirectory (takeDirectory path)
    FileSystem.writeTextAtomic path text

{- | The live run the store places at the worktree a directory is in
('liveAt'); none outside a worktree.
-}
liveHere :: (Shell es) => FilePath -> Eff es (Maybe RunId)
liveHere dir = maybe (pure Nothing) liveAt =<< toplevelAt dir

{- | A spawned worker's start at its run ('workerBegin'), if one reads. One
linked already reads its span's run and is never moved; an unlinked one
binds ('bindStarting').
-}
workerStarted ::
    (Shell es) =>
    Steps ->
    Call ->
    AgentRole ->
    Eff es (Maybe (OpenGraph, RunState, AbsPath, WorkerBegin))
workerStarted steps call role = do
    slot <- slotFor call.session (keyOf call.agent)
    slotSpan slot >>= \case
        Just link ->
            either (const Nothing) Just
                <$> linkedStart
                    (keyOf call.agent)
                    slot
                    link
                    (\run -> workerAt steps role run (Linked link.spanId))
        Nothing -> bindStarting steps call.agent role slot

-- | A spawned lead's start: linked to its span in its spawner's run, it may continue it ('linkedStart').
leadStarted :: (Shell es) => Call -> Eff es ()
leadStarted call = do
    slot <- slotFor call.session (keyOf call.agent)
    slotSpan slot
        >>= traverse_ (\link -> linkedStart (keyOf call.agent) slot link (const ()))

{- | A linked agent's start, under the lock of its span's run: what the run
as it found it says to it, and, when its span ended, as a message resumed
the agent, the continuation of that span it logs ('continuedLines'), at
the commit the span's worktree is at now ('spanHead', read before the lock).
Its link then moves to the continuation, so its hand-back and stop end that.
-}
linkedStart ::
    (Shell es) =>
    Key -> Maybe Slot -> SpanLink -> (Loaded -> a) -> Eff es (Either Failure a)
linkedStart key slot link told = case (key, slot) of
    (AgentKey agent, Just at) -> runExceptT $ do
        head' <- lift (spanHead link)
        (moved, said) <-
            ExceptT $
                onLog
                    (\stamp run -> fmap (,told run) <$> continuedLines agent head' link stamp run)
                    link.run
        said <$ lift (traverse_ (`writeLink` at) moved)
    -- No agent id or no slot: nothing to continue or link.
    (AgentKey _, Nothing) -> unmoved
    (Main, _) -> unmoved
  where
    unmoved = onLog (\_ run -> ([], Right (told run))) link.run

{- | The continuation of the span an agent's link names, once that span
ended and no hand-back of the agent may still replace its end: its start,
which keeps the span's role, parent and worktree at the step the run is at,
its checkout at the head read now, so the continuation's own commits count
from there, and its 'SpanBound', in one append. A start hook fired twice finds its
continuation logged by its source and binds that again. None for an open
span, a parked one or one the log lacks.
-}
continuedLines ::
    AgentId ->
    Maybe Sha ->
    SpanLink ->
    Stamp ->
    Loaded ->
    ([Envelope], Either Failure (Maybe SpanLink))
continuedLines agent head' link stamp run =
    case (State.spanNode run.state link.spanId, lookup link.spanId (spansOf run.logged)) of
        (Nothing, Just start) ->
            let continuation =
                    maybe
                        (SpanId (nextSeq run))
                        (SpanId . (.seq))
                        (find ((== source) . (.source)) run.logged)
                moved = SpanLink run.state.run continuation
             in Bifunctor.second
                    (Just moved <$)
                    ( record
                        stamp
                        run
                        [source, Hook.spanBoundSource moved agent]
                        ( Right
                            ( Plan
                                [ OfEngine
                                    ( SpanStarted
                                        start
                                            { step = Just (askedAt run.state)
                                            , checkout = atHead start.checkout
                                            , origin = Continues link.spanId
                                            }
                                    )
                                , OfEngine (SpanBound continuation agent)
                                ]
                                (\_ _ -> mempty)
                            )
                        )
                    )
        (Just _, _) -> ([], Right Nothing)
        (Nothing, Nothing) -> ([], Right Nothing)
  where
    source = spanContinuedSource run.state.run agent link.spanId
    -- A worktree gone since keeps the commit the span started at.
    atHead = \case
        InRepo worktree spawned -> InRepo worktree (fromMaybe spawned head')
        NoRepo -> NoRepo

{- | An unlinked worker's first hook since its start bound none, as its
transcript held no prompt yet: it binds by its prompt now ('bindStarting'),
before its want is delivered, so its own hand-back ends its own span. An
agent with no prompt, a linked one or one of no flow's worker role binds
nothing here.
-}
lateBind :: (Shell es) => Steps -> Call -> Eff es ()
lateBind steps call = case call.agent of
    Just Hook.Agent {agentId = Just agent, role = Just role, prompt = Just _} ->
        case Hook.spawnedBegin steps role of
            Just (Hook.SpawnedWorker _) -> do
                slot <- slotFor call.session (AgentKey agent)
                slotSpan slot >>= \case
                    Nothing -> Monad.void (bindStarting steps call.agent role slot)
                    Just _ -> pure ()
            Just Hook.SpawnedLead -> pure ()
            Just (Hook.TypedSkill _ _) -> pure ()
            Just (Hook.CalledSkill _) -> pure ()
            Nothing -> pure ()
    Just _ -> pure ()
    Nothing -> pure ()

{- | An unlinked worker's start: under the worktree's run's lock it takes a
job ('Job.starting'), its spawn's span by its prompt, and logs its
'SpanBound' in that same append, so two agents starting at once never take
one span. The spans others hold are the log's binds. Then its slot is linked
to that span and bound to the run, as its spawner's bind would
('BindSpawned'), which never moves it.
-}
bindStarting ::
    (Shell es) =>
    Steps ->
    Maybe Hook.Agent ->
    AgentRole ->
    Maybe Slot ->
    Eff es (Maybe (OpenGraph, RunState, AbsPath, WorkerBegin))
bindStarting steps agent role slot =
    onRun taking >>= \case
        Ran (Right (found, linked)) -> do
            traverse_
                ( \(link, at) -> do
                    writeLink link at
                    writeBinding (bindingFile at) link.run
                )
                linked
            pure (Just found)
        Ran (Left _) -> pure Nothing
        NoRun -> pure Nothing
  where
    taking stamp run =
        let found@(_, _, _, begin) = workerAt steps role run (Unlinked (othersBound run) (promptedIn run))
            unbound = ([], Right (found, Nothing))
         in case begin of
                Takes job -> case (keyOf agent, slot) of
                    (AgentKey bound, Just at) ->
                        let link = SpanLink run.state.run job.spanId
                         in ((found, Just (link, at)) <$) <$> boundLine bound link stamp run
                    (AgentKey _, Nothing) -> unbound
                    -- A start with no agent id is no subagent's: nothing to link.
                    (Main, _) -> unbound
                LeadsFork -> unbound
                Keeps _ -> unbound
                Continuing _ -> unbound
                Unresolved -> unbound
    othersBound run = boundToOthers (keyOf agent) run.logged
    promptedIn run = case (.prompt) =<< agent of
        Just given ->
            Job.Briefed
                ( Set.fromList
                    [spanId | (spanId, start) <- spansOf run.logged, start.brief == given]
                )
        Nothing -> Job.Unprompted

-- | The spans these lines bind to an agent other than this one: theirs to keep.
boundToOthers :: (Foldable t) => Key -> t Envelope -> Set SpanId
boundToOthers key logged =
    Set.fromList
        [ spanId
        | e <- toList logged
        , OfEngine (SpanBound spanId bound) <- [e.event]
        , AgentKey bound /= key
        ]

-- | A worker's start at a run, holding its span or not.
workerAt ::
    Steps ->
    AgentRole ->
    Loaded ->
    Holding ->
    (OpenGraph, RunState, AbsPath, WorkerBegin)
workerAt steps role run holding =
    ( run.g
    , run.state
    , worktreeOf run.state.start (keptLines run)
    , workerBegin steps run.g run.state role holding
    )

-- | The only writer of a link file: each caller logs its 'SpanBound' line first.
writeLink :: (WrFileSystem :> es) => SpanLink -> Slot -> Eff es ()
writeLink link at = writeWhole (spanFile at) (renderSpanLink link <> "\n")

-- | The agent's 'SpanBound' to the span, once per span and agent by its source.
boundLine ::
    AgentId -> SpanLink -> Stamp -> Loaded -> ([Envelope], Either Failure Output)
boundLine agent link stamp run =
    record
        stamp
        run
        [Hook.spanBoundSource link agent]
        (Right (Plan [OfEngine (SpanBound link.spanId agent)] (\_ _ -> mempty)))

{- | What the worktree's run says to a hook's want, naming it, a disk or git
error too. A log holding a row this state cannot read, as a newer one wrote
it, the hook records nothing in: a spawn or hand-back hook names the
fallbacks (#475), as that record is lost, and the others stay silent (#360).
-}
hookAnswer ::
    (Shell es) => Steps -> HookName -> Call -> Want -> RunId -> Eff es Answer
hookAnswer steps name call want run =
    Log.firstEvent run >>= \case
        Nothing -> pure (Says "")
        Just (Left unread) -> pure (Says (unreadByHook name unread))
        Just (Right _) -> answering name (Just run) (runAnswer steps call run want)

-- | A log this state cannot read: the hook records nothing, so a spawn or hand-back is recorded by hand.
unreadByHook :: HookName -> Log.Unread -> Text
unreadByHook name unread = case name of
    SpawnHook -> byHand
    HandbackHook -> byHand
    ResumeHook -> ""
    BindHook -> ""
    RouteHook -> ""
    BeginHook -> ""
    StopHook -> ""
    SentHook -> ""
    ContextHook -> ""
  where
    byHand =
        "state hook "
            <> hookName name
            <> ": the run has an event this state cannot read, "
            <> unreadText unread
            <> ", so the hook records nothing\nfix: with the state that wrote the log, state record <step>.spawned, or pipe the hand-back into state handback <role>\n"

-- | What the run found says to a hook's want, recording what it must; empty when silent, a failure as its text.
runAnswer :: (Shell es) => Steps -> Call -> RunId -> Want -> Eff es Answer
runAnswer steps call found want = case want of
    -- A hook reads no registered file, so a flow its advice ends re-snapshots none (a known gap).
    ResumeRun opened -> resumeAnswer steps call found opened
    SpawnRole role spawn origin earlier ->
        spawnAnswer steps call found (HookSpawn role origin earlier) spawn
    StartsSpan spawn -> subagentSpan steps call found spawn
    Hook.HandedBack message agent role usage ->
        handbackAnswer steps call found (HookHandback message agent role usage)
    -- Recorded at its span alone ('wantAt'): no run's flow reads it.
    SpanHandback _ _ -> pure (Says "")
    {- Past its first line, the log is read only for a call that may tell of the context
    ('Resume.contextCalls'), or once the context reached a limit: the hook
    runs after every tool. What a call tells is logged with no limits set.
    The lead sees its context under a @state@ call, and at each crossing
    before its notice. That line comes first, before any failure to log what
    the call told.
    -}
    ContextGrew toolCall called tokens ->
        Says <$> contextTold steps call found (GrownContext toolCall called tokens)

-- | A role the lead spawns, as its hook told it ('SpawnRole').
data HookSpawn = HookSpawn
    { role :: Maybe AgentRole
    , origin :: Hook.Origin
    , earlier :: Earlier
    }

-- | A lead's spawn, if its hook read one, and what is read for it before its run is locked.
data SpawnReads = SpawnReads
    { parent :: Maybe SpanLink
    , started :: Maybe (Spawn, Checkout)
    , advice :: AdviceReads
    }

-- | A role the lead spawns: its span and what its start moves logged, or its refusal told.
spawnAnswer ::
    (Shell es) =>
    Steps -> Call -> RunId -> HookSpawn -> Maybe Spawn -> Eff es Answer
spawnAnswer steps call found hooked spawned = do
    parent <- callerSpan call
    advice <- readForAdvice
    started <-
        traverse (\spawn -> (spawn,) <$> spawnCheckout steps found spawn) spawned
    onHookRun found call.session advice.facts.pr $
        spawnSettled steps call.harness hooked (SpawnReads parent started advice)

-- | The lines a lead's spawn logs, and what its hook answers.
spawnSettled ::
    Steps ->
    Event.Harness ->
    HookSpawn ->
    SpawnReads ->
    LockedRun ->
    ([Envelope], Answer)
spawnSettled steps harness hooked reads' locked@(LockedRun stamp run) =
    case spawnRefusalIn stamp.session run hooked.role toolCall
        <|> notReady steps reads'.advice.facts hooked.origin spawned locked of
        {- The route hook denies a relay's refusal, the spawn hook the ready list's
        ('spawnUnadmitted'): the refusal is logged in place of a span, as no agent runs. -}
        Just why -> Says <$> spawnRefused hooked.role toolCall why locked
        {- No agent runs a call an earlier hook denied, and no event tells of it
        again: a span or step logged for it would stay open for good. -}
        Nothing -> case hooked.earlier of
            EarlierAllowed -> spawnLogged steps harness hooked reads' locked
            EarlierDenied -> ([], Says "")
  where
    spawned = fst <$> reads'.started
    toolCall = (.toolCall) <$> spawned

{- | Why the ready list before this spawn does not admit it, read under the
lock its span is logged under, so two starts of one slot never both pass. A
hook fired again for a spawn it admitted finds that spawn's own span: admitted.
-}
notReady ::
    Steps -> Facts -> Hook.Origin -> Maybe Spawn -> LockedRun -> Maybe SpawnRefusal
notReady steps facts origin spawned (LockedRun stamp run)
    | any admittedBefore spawned = Nothing
    | otherwise =
        Ready.admit
            (spawning run.state.start)
            (Ready.listed settled.g (keptLines settled) settled.state advice)
            origin
            (asked <$> spawned)
  where
    admittedBefore spawn =
        isJust (spanOfCall run.state.run spawn.toolCall run.logged)
    asked spawn = Ready.askedOf (familyOf steps spawn.role) spawn.role spawn.brief
    (_, settled, _, advice) = settledAdvice steps facts stamp run

-- | A refused spawn, logged in place of its span.
spawnRefused ::
    Maybe AgentRole ->
    Maybe ToolCallId ->
    SpawnRefusal ->
    LockedRun ->
    ([Envelope], Text)
spawnRefused role toolCall why (LockedRun stamp run) =
    case commit stamp run [(source, SelfResumed refused')] of
        Left refusal -> ([], refusedText "spawn" run refusal)
        Right (written, _) -> (map (.envelope) written, recordedLines written)
  where
    refused' = SpawnRefused role why
    source = selfResumeSource run.state.run toolCall refused'

{- | An admitted spawn: its span, the child its worker opens and the slice it
is sent to, logged in one write.
-}
spawnLogged ::
    Steps ->
    Event.Harness ->
    HookSpawn ->
    SpawnReads ->
    LockedRun ->
    ([Envelope], Answer)
spawnLogged steps harness hooked reads' (LockedRun stamp run) =
    case verifierUnbriefed steps =<< spawned of
        {- Denied, so the lead spawns it again on its brief: a verifier
        run on the lead's own prompt lacks the sources it checks against. -}
        Just refusal -> let denied = refusedHere refusal in ([], Denies denied denied)
        Nothing ->
            Says <$> case ( reviewerSpent run.state =<< slot
                          , reviewerUnplanned run.state.reviewers =<< slot
                          , commit
                                stamp
                                run
                                (opening <> span' <> foldMap (sliceSent steps run.state) spawned)
                          ) of
                (Just refusal, _, _) -> ([], refusedHere refusal)
                {- A refused opening (a budget used up), slice's worker or
                reviewer's slot still records its span: the agent runs either way. -}
                (Nothing, Just refusal, _) -> spanAlone refusal
                (Nothing, Nothing, Left refusal) -> spanAlone refusal
                (Nothing, Nothing, Right (written, after)) ->
                    let (new, warning) = besideAdvice steps reads'.advice hooked.role (LockedRun stamp after)
                     in ( map (.envelope) written <> new
                        , spawnTold after written <> warning
                        )
  where
    refusedHere = refusedText "spawn" run
    spawned = fst <$> reads'.started
    slot = reviewerSlot steps =<< spawned
    -- At a fork, or a choice with one pick into it, the spawn of its worker opens a child; elsewhere it records nothing.
    opening = (Cli,) <$> foldMap (spawnedAt steps run.g run.state.at) hooked.role
    span' = spanStarted steps harness run.state reads'.parent <$> toList reads'.started
    spanAlone refusal =
        ( either (const []) (map (.envelope) . fst) (commit stamp run span')
        , refusedHere refusal
        )
    {- A spawn tells what it recorded, and a recorded child its
    budget, never the advice: the lead read it at state next, and
    parallel spawns would each repeat it. Its events are still written. -}
    spawnTold after written = case take (length opening) written of
        [] -> recordedLines written
        opened@(_ : _) ->
            (childrenTold after.g (const (printed . recordedLines)) after.state opened).text

-- | What the advice after a spawn records, and the warning when the role spawned is not the one advised.
besideAdvice ::
    Steps -> AdviceReads -> Maybe AgentRole -> LockedRun -> ([Envelope], Text)
besideAdvice steps reads' spawned (LockedRun stamp after) =
    ( new
    , foldMap
        (<> "\n")
        [ warning
        | Advice.Spawn advised _ <- [advice.action]
        , Just role <- [spawned]
        , Just warning <- [offAdvice steps after.state.at advised role]
        ]
    )
  where
    (new, advice, _) = hookAdvice steps reads' stamp after

{- | A worker briefed for a slice its job takes is the slice's worker
sent, at the version its brief names, as @state slice spawned@ records
it: a spawn the lead recorded too holds already ('Slice.holds'), so it
logs once.
-}
sliceSent :: Steps -> RunState -> Spawn -> [(Source, Event)]
sliceSent steps state spawn =
    [ (sliceSentSource state.run spawn.toolCall, OfWorkgraph (SliceMoved slice sent))
    | Just slice <-
        [Slice.sliceWorked state.slices (familyOf steps spawn.role) spawn.brief]
    , let sent =
            WorkerSent
                ( fromMaybe
                    (Slice.liveVersion state.slices slice)
                    (Slice.briefVersion spawn.brief)
                )
    , not (Slice.holds (State.fuelOf state) slice sent state.slices)
    ]

-- | The reviewer's slot a spawn's brief names, if its role takes one.
reviewerSlot :: Steps -> Spawn -> Maybe Review.Slot
reviewerSlot steps spawn = Reviewer.briefSlot (familyOf steps spawn.role) spawn.brief

{- | A reviewer briefed for a slot the run's plan lacks, refused as it is
recorded: the fold skips such a span, so the lead would never learn its
brief names no slot.
-}
reviewerUnplanned :: Reviewer.ReviewerWork -> Review.Slot -> Maybe State.Refusal
reviewerUnplanned reviewers slot =
    State.ReviewerRefused <$> Reviewer.unplanned slot reviewers

{- | A reviewer's worker its slot takes no more, as one past its cap of
workers, refused as it starts and never logged: the fold skips such a
span ('Facts.Review.Logic.Evolve.spanned'), so an older log written under
looser caps replays.
-}
reviewerSpent :: RunState -> Review.Slot -> Maybe State.Refusal
reviewerSpent state slot =
    State.ReviewerRefused
        <$> Reviewer.spent (State.fuelOf state) slot state.reviewers

{- | A verifier spawned on a prompt the lead wrote itself, not its brief as
printed, refused as it starts and never logged: the lead's own brief
drops the gathered sources the verifier checks against.
-}
verifierUnbriefed :: Steps -> Spawn -> Maybe State.Refusal
verifierUnbriefed steps spawn =
    State.VerifierUnbriefed
        <$> Verifier.unbriefed (familyOf steps spawn.role) spawn.brief

{- | The span a spawn starts. The caller's own span is the parent only in this
run ('spanIn'). Its step is the run's before the batch: the step that
spawned it, not one the spawn's own events move to.
-}
spanStarted ::
    Steps ->
    Event.Harness ->
    RunState ->
    Maybe SpanLink ->
    (Spawn, Checkout) ->
    (Source, Event)
spanStarted steps harness state parent (spawn, checkout) =
    ( spanStartedSource state.run spawn.toolCall
    , OfEngine
        ( SpanStarted
            ( spanStartOf
                steps
                harness
                (spanIn state.run parent)
                (askedAt state)
                checkout
                spawn
            )
        )
    )

-- | A subagent's own spawn: only its span is logged.
subagentSpan :: (Shell es) => Steps -> Call -> RunId -> Spawn -> Eff es Answer
subagentSpan steps call found spawn = do
    parent <- callerSpan call
    checkout <- spawnCheckout steps found spawn
    -- A subagent's spawn is no step of the flow, so GitHub is not asked.
    onHookRun found call.session Nothing $ \(LockedRun stamp run) ->
        Says <$> case commit
            stamp
            run
            [spanStarted steps call.harness run.state parent (spawn, checkout)] of
            Left refusal -> ([], refusedText "spawn" run refusal)
            Right (written, _) -> (map (.envelope) written, "")

-- | A lead's context after a tool's call, as its hook told it ('ContextGrew').
data GrownContext = GrownContext
    { toolCall :: Maybe ToolCallId
    , called :: Called
    , tokens :: Tokens
    }

-- | What a lead's grown context says: its own line, then what the run it leads says.
contextTold ::
    (Shell es) => Steps -> Call -> RunId -> GrownContext -> Eff es Text
contextTold steps call found grown =
    contextLimits >>= \case
        Left why -> (why <>) <$> logged Nothing
        Right Nothing -> logged Nothing
        Right (Just limits) -> do
            own <- case call.agent of
                -- A subagent, even one with no role, never takes its lead's flow row.
                Just agent -> pure (Relay.limitsFor limits agent.role)
                Nothing ->
                    maybe limits.main (Relay.flowLimits limits . runFlowName . (.flow))
                        <$> startedAs found
            let line = Relay.contextLine own grown.tokens
                shown = if calledState grown.called then line else ""
             in case Relay.reached own grown.tokens of
                    [] -> (shown <>) <$> logged Nothing
                    -- The run says something only at a crossing: its notice or refusal follows the line.
                    _ : _ ->
                        (\said -> (if Text.null said then shown else line) <> said)
                            <$> logged (Just own)
  where
    -- One write, so one failure to read the log is told once.
    logged reached = case (Resume.contextCalls steps grown.called, reached) of
        ([], Nothing) -> pure ""
        _ ->
            answerText
                <$> onHookRun
                    found
                    call.session
                    Nothing
                    (fmap Says . contextLogged steps grown reached)

calledState :: Called -> Bool
calledState = \case
    CalledShell command -> Route.callsState command
    CalledRead _ -> False
    CalledTool _ -> False

{- | What the lead's call told of its context, then the limits it crossed,
each logged once in its own run (a seq is per run), and what the
crossings tell it.
-}
contextLogged ::
    Steps ->
    GrownContext ->
    Maybe Relay.Limits ->
    LockedRun ->
    ([Envelope], Text)
contextLogged steps grown reached (LockedRun stamp run) =
    case written of
        Left refusal -> ([], refusedText "context" run refusal)
        Right (observed, selfResumed) ->
            ( map (.envelope) (observed <> selfResumed)
            , recordedLines selfResumed
                <> foldMap (Relay.crossingText (drainPace run.state.start.flow)) crossed
            )
  where
    kept = keptLines run
    seen =
        [ (observedSource run.state.run grown.toolCall o, Observed o)
        | o <-
            Resume.contextObserved
                steps
                stamp.session
                run.state
                kept
                grown.called
                grown.tokens
        ]
    crossed =
        foldMap (\own -> Relay.crossings own grown.tokens stamp.session kept) reached
    crossings =
        [ (selfResumeSource run.state.run grown.toolCall step, SelfResumed step)
        | step <- Relay.crossedStep grown.tokens <$> crossed
        ]
    written = do
        (observed, after) <- commit stamp run seen
        (\(selfResumed, _) -> (observed, selfResumed)) <$> commit stamp after crossings

-- | What a hook's advice needs, read before the lock, as @state next@ does: GitHub may take its whole timeout.
data AdviceReads = AdviceReads
    { facts :: Facts
    , told :: [Text]
    , tools :: Tools
    }

readForAdvice :: (Shell es) => Eff es AdviceReads
readForAdvice = uncurry AdviceReads <$> readFacts <*> harnessTools

-- | The advice a hook reads: a hook names no top directory.
hookAdvice ::
    Steps -> AdviceReads -> Stamp -> Loaded -> ([Envelope], Advice, Output)
hookAdvice steps reads' = adviceOf steps id reads'.facts reads'.told Nothing reads'.tools

-- | A run as a hook or a command found it under its lock, and the stamp of the lines it logs there.
data LockedRun = LockedRun Stamp Loaded

-- | The span a link names in this run: a span names none of another run.
spanIn :: RunId -> Maybe SpanLink -> Maybe SpanId
spanIn run = fmap (.spanId) . Monad.mfilter ((== run) . (.run))

-- | A refusal of the run's own as a hook tells it.
refusedText :: Text -> Loaded -> State.Refusal -> Text
refusedText sub run = failureText sub . explainIn run.g run.state

{- | What the run found says to a hook, its log locked. A run that is over, bound
to another branch or whose PR is merged or closed is silent; the hook's session
stamps its lines, and its text names the run.
-}
onHookRun ::
    (Shell es) =>
    RunId ->
    Maybe SessionId ->
    Maybe PullRequest ->
    (LockedRun -> ([Envelope], Answer)) ->
    Eff es Answer
onHookRun found session pr act = do
    branch <- Git.headBranch
    result <- flip onLog found $ \stamp run ->
        if silent branch ((.readiness) <$> pr) run.logged run.state
            then ([], Right (Says ""))
            else
                Right . mapSaid (aboutRun run.state.run)
                    <$> act (LockedRun (Stamp stamp.ts stamp.head session) run)
    pure (either (Says . aboutKnown (Just found) . failureText "hook") id result)

-- | A session started on the run: logged, and told where the run is and what is next.
resumeAnswer ::
    (Shell es) => Steps -> Call -> RunId -> Hook.Opened -> Eff es Answer
resumeAnswer steps call found opened = do
    reads' <- readForAdvice
    onHookRun found call.session reads'.facts.pr $ \(LockedRun stamp run) ->
        Says <$> case commit stamp run (map (Cli,) (startedOn run.state)) of
            Left refusal -> ([], refusedText "resume" run refusal)
            Right (restart, after) ->
                let (new, _, out) = hookAdvice steps reads' stamp after
                 in ( map (.envelope) restart <> new
                    , recordedLines restart
                        <> showRun steps after.g after.state after.logged
                        <> fuelAgain after.state
                        <> out.text
                    )
  where
    startedOn state =
        OfEngine (SessionStarted (sessionOf call opened))
            : maybeToList (restartOf steps opened.source state)
    -- A compaction dropped the rows @state next@ printed once: print them again.
    fuelAgain state =
        foldMap
            ("\n" <>)
            (Render.fuelBlock (runFlowName state.start.flow) =<< state.fuel)

-- | A step runner's hand-back, as its hook told it ('Hook.HandedBack').
data HookHandback = HookHandback
    { message :: Text
    , agent :: Hook.Agent
    , role :: AgentRole
    , usage :: Event.Response
    }

-- | What is read of a hand-back's span before its run is locked.
data HandbackSpan = HandbackSpan
    { link :: SpanLink
    , head :: Maybe Sha
    , ahead :: ReadAhead
    }

-- | A step runner's hand-back, recorded in the run found: its span is read first, then the run is locked.
handbackAnswer ::
    (Shell es) => Steps -> Call -> RunId -> HookHandback -> Eff es Answer
handbackAnswer steps call found handback = do
    link <- callerSpan call
    runExceptT (traverse spanRead link) >>= \case
        -- A run that does not replay is told, logging nothing: never read as no verifier's, its verdicts dropped.
        Left failure -> pure (Says (aboutKnown (Just found) (failureText "hook" failure)))
        Right spanned -> do
            pr <- runPr
            onHookRun found call.session pr $
                handbackSettled steps handback spanned
  where
    spanRead link =
        HandbackSpan link <$> lift (spanHead link) <*> ExceptT (spanAhead link)
    spanAhead link =
        readAhead link.run (\state -> State.spanNode state link.spanId) handback.message
    -- GitHub unread is no PR: the hook speaks.
    runPr = fromRight Nothing . pullRequestOf <$> (Gh.prView =<< runPrRef)

-- | The lines a step runner's hand-back logs, and what its hook answers.
handbackSettled ::
    Steps ->
    HookHandback ->
    Maybe HandbackSpan ->
    LockedRun ->
    ([Envelope], Answer)
handbackSettled steps handback spanned locked@(LockedRun stamp run) =
    case ( loggedAlready run.logged sources || pipedFirst
         , Fold.childRunsAwaited run.g run.state (familyOf steps role)
         , followedAt steps run.g run.state role
         ) of
        (True, _, _) -> ([], Says "")
        {- A child run's lead, at the await of its run: its hand-back ends its span,
        and settles the child first when the child's own never came. -}
        (False, Just (child : _), _) -> planned (Just child)
        (False, Just [], _) -> settled (Plan [] (\_ _ -> mempty))
        (False, Nothing, True) -> planned Nothing
        -- A worker beside the advice, a reviewer among them, or of no step of this flow.
        (False, Nothing, False) ->
            settled (returnedAlone steps run.g run.state role agentId Nothing message)
  where
    message = handback.message
    role = handback.role
    agentId = handback.agent.agentId
    sources = hookSources run.state.run handback.agent role message
    own = spanIn run.state.run ((.link) <$> spanned)
    node = State.spanNode run.state =<< own
    -- The lead piped this hand-back in first, ending the span with it: the hook's is held.
    pipedFirst = any (endedWithHandback (keptLines run)) own
    {- A reviewer never comes here: its family is spawned beside the advice, and the run
    awaits it at review_agents, never at its own forked review_group. So its unreadable
    hand-back still ends its span, rejected, through 'reviewerTold'. -}
    planned child =
        either
            (handbackRefused locked handback own child)
            settled
            ( handbackPlan
                steps
                stamp.head
                run.g
                run.state
                (nextAsk run)
                role
                agentId
                child
                (State.nodeSlice =<< node)
                message
            )
    settled plan =
        Says . either (failureText "handback") (.text)
            <$> recordEnding locked sources added ended plan
    (added, spanEnding) =
        spanSettled locked handback own node (maybe NoneAhead (.ahead) spanned)
    -- Its span ends with its hand-back, in one write: a refused hand-back ends none.
    ended = maybeToList $ do
        spanId <- own
        spanEnd run.state spanId spanEnding handback.usage ((.head) =<< spanned)

{- | What a hand-back's block adds, and how it ends its span: a reviewer's is
settled first ('reviewerTold'), then a verifier's verdicts ('verifierTold'), and
any other's is told by its token.
-}
spanSettled ::
    LockedRun ->
    HookHandback ->
    Maybe SpanId ->
    Maybe WorkerNode ->
    ReadAhead ->
    ([Event], SpanEnding)
spanSettled (LockedRun stamp run) handback own node ahead = case node of
    Just (OnReviewer slot) ->
        told (reviewerTold stamp run handback.role slot own ahead message)
    Just (OnSlice _) -> verifiedOrToken
    Just (OnVerifier _) -> verifiedOrToken
    Just OnNoNode -> verifiedOrToken
    Nothing -> verifiedOrToken
  where
    message = handback.message
    told = fmap (`WithHandback` message)
    verifiedOrToken = maybe ([], endingOf message) told (verifierTold run.state ahead message)

{- | Records a hand-back's plan, then the events its block adds, then its span's
end. The block's events only when that end moves the reviewer or the verifier:
the lead's pipe may have logged them.
-}
recordEnding ::
    LockedRun ->
    [Source] ->
    [Event] ->
    [(Source, Event)] ->
    Plan ->
    ([Envelope], Either Failure Output)
recordEnding (LockedRun stamp run) sources added ended plan =
    record
        stamp
        run
        (take (length plan.events + length blockEvents) sources <> map fst ended)
        ( Right
            plan
                { events = plan.events <> blockEvents <> map snd ended
                , say = childrenTold run.g plan.say
                }
        )
  where
    blockEvents = case commit stamp run ended of
        Right (_, after)
            | after.state.reviewers /= run.state.reviewers
                || after.state.verifiers /= run.state.verifiers ->
                added
            | otherwise -> []
        Left _ -> []

{- | A refused hand-back records nothing the flow reads: an observation keeps
it, so @state sql@ shows what the stop then ends with no hand-back.
-}
handbackRefused ::
    LockedRun ->
    HookHandback ->
    Maybe SpanId ->
    Maybe RunId ->
    Handback.Refusal ->
    ([Envelope], Answer)
handbackRefused (LockedRun stamp run) handback own child refusal =
    case commit stamp run [(source, Observed seen)] of
        Right (written, _) -> (map (.envelope) written, answer)
        -- Denied only once its refusal is logged: the retry reads it.
        Left refused' ->
            ( []
            , Says (failure <> refusedText "handback" run refused')
            )
  where
    message = handback.message
    role = handback.role
    agentId = handback.agent.agentId
    source = handbackRefusedSource run.state.run agentId role message
    seen = Observation.HandbackRefused key role own refusal message
    key = maybe Main AgentKey agentId
    failure = failureText "handback" (handbackFailure run.state role child refusal)
    -- Read before this refusal's write: a retry of the same text logs nothing new.
    answer = case handbackVerdict key (map (.event) (toList run.logged)) (refusalCase refusal) of
        LetThrough -> Says failure
        DenyOnce why -> Denies why failure

{- | A store that is not this kernel's, or a newer kernel's, or with other
projections than a refusing open allows, is bad input: the user moves,
upgrades or restarts.
-}
refusalAware ::
    (Error OpenRefusal :> es) =>
    Eff es (Either Failure a) -> Eff es (Either Failure a)
refusalAware act = catchError act (\_ refusal -> pure (Left (refused refusal)))
  where
    refused = \case
        NotAStateStore path found ->
            Failure
                BadInput
                (Text.pack path)
                ( "not a state store ("
                    <> ( case found of
                            ApplicationId app -> "application_id " <> tshow app
                            NotSQLite -> "not an SQLite database"
                       )
                    <> ", expected application_id "
                    <> tshow applicationId
                    <> ")"
                )
                (pure "move the file aside: state makes a fresh store in its place")
        NewerSchema path found known ->
            Failure
                BadInput
                (Text.pack path)
                ( "schema version "
                    <> tshow found
                    <> ", newer than this state ("
                    <> tshow known
                    <> ")"
                )
                (pure "upgrade state")
        StaleProjections path ->
            Failure
                BadInput
                (Text.pack path)
                "projections differ from this state's, and this open rebuilds none"
                (pure "restart the process with the state now installed: its open rebuilds them")

{- | @state listener@ until it stops. Its start opens the store as every
call does, migrating it and rebuilding stale projections; each batch's open
after refuses instead ("Processes.Hooks.Effects.Listener"), and its refusal stops it here.
-}
listenOn :: (Shell es) => Port -> Eff es (Either Failure Told)
listenOn port = do
    Log.open
    Listener.listen port >>= \case
        Idled -> pure (Right (Said ""))
        Unbound e -> pure (Left (unbound e))
        StoreRefused refusal -> throwError refusal
  where
    unbound e =
        Failure
            Outage
            ("port " <> portText port)
            ("cannot listen on 127.0.0.1:" <> portText port <> ": " <> tshow e)
            (pure "stop what holds the port, or pass --port")

-- | A disk or process error is the outage exit, never a crash.
outageAware :: Eff es (Either Failure a) -> Eff es (Either Failure a)
outageAware act = either (Left . outage) id <$> try act
  where
    outage (e :: IOException) =
        Failure
            Outage
            "a disk or git failure"
            (tshow e)
            (pure "retry once the disk and git work")

{- | The flows' step table and the roles' families, which the installed
@state@ names in @STATE_STEPS@ and @STATE_ROLES@: its wrapper sets both, so
a hook, a sandbox or a bare @env -i@ call reads them as any other.
-}
loadSteps ::
    (Environment :> es, RoFileSystem :> es) => Eff es (Either Failure Steps)
loadSteps = runExceptT $ do
    roles <- table "STATE_ROLES" "the roles' families" parseRoles
    table "STATE_STEPS" "the flows' step table" (parseSteps roles)
  where
    table ::
        (Environment :> es, RoFileSystem :> es) =>
        Text ->
        Text ->
        (LBS.ByteString -> Either [Text] a) ->
        ExceptT Failure (Eff es) a
    table name what parse = do
        path <-
            ExceptT $ maybe (Left (unset name what)) Right <$> lookupEnv (Text.unpack name)
        raw <- lift (FileSystem.readBytes path)
        except . Bifunctor.first (unparsed what path) . parse $ LBS.fromStrict raw
    unset name what =
        Failure
            Outage
            (name <> " is not set")
            ("it names " <> what)
            (pure "run the installed state, which sets it")
    unparsed what path whys =
        Failure
            Outage
            (what <> " " <> Text.pack path)
            (Text.intercalate "; " whys)
            (pure "rebuild the installed state")

execute :: (Shell es) => Steps -> Command -> Eff es (Either Failure Told)
execute steps = \case
    -- Its exit 2 wakes the lead, so a failure, a 'BadInput' one too, exits 1.
    Wake step ->
        Right . either (Unwatched . failureText "wake") id
            <$> outageAware (refusalAware (wake step))
    AwaitResumes -> awaitResumes steps
    Command.Chief step -> executeChief step
    Help -> saying $ pure (Right (help steps))
    ListRoles -> saying $ pure (Right (roleFamilies steps))
    Render block flow -> saying $ pure (Right (rendered steps block flow))
    RenderFuel fuelRole -> saying $ pure (Right (Render.fuelRendered fuelRole))
    Reviewers fuel tiered groups ->
        saying . pure . Right $
            "locked reviewers: "
                <> lockedNames (lockedReviewers fuel tiered.tier tiered.facts groups)
    Init args ->
        saying $ inWorktree (`initRun` args)
    InitResume run reopen -> saying $ inWorktree (takeOverRun run reopen)
    Move target -> saying $ inWorktree (`moveRun` target)
    Tasks -> saying tasks
    HandOver handover review -> saying $ handOver steps handover review
    RelaySuccessor site -> saying $ relaySuccessor steps site
    RelayEnded run -> saying $ relayEnded run
    RelayAwait wait seconds -> relayAwait wait seconds
    ShowArtifact ref -> saying $ showArtifact ref
    ChangeGap ref change -> saying $ changeGap ref change
    OnRun (Record (NeedDone ref note)) -> saying $ closeNeed ref note
    Register location from by labels tier -> saying $ registerArtifact location from by labels tier
    Dump run -> saying $ dump run
    Report kind window -> saying $ Right <$> Log.report kind window
    ReportGaps window repo format -> saying $ Right <$> Log.gapsReport window repo format
    ReportUsage range run groups ->
        saying $
            Clock.now >>= \at -> Right <$> Log.usageReport (boundsAt at range) run groups
    ReportReview pr format -> reportReview pr format
    Sql statement -> saying $ Bifunctor.first sqlRefused <$> Log.sql statement
    Listen port -> listenOn port
    Resume run k -> saying $ resumePacket run k
    Next format -> saying (nextStep steps id format)
    HandbackOf role child worked -> saying $ handedBackHere steps role child worked
    ConcernRaise cid ->
        saying . runExceptT $
            ExceptT . onRunCommand steps . RaiseFrom cid
                =<< ExceptT (stdinText "the findings")
    MergeSlice slice sha -> saying $ sliceMergedHere steps slice sha
    -- The child's reopened first, then the lead's records of it.
    OnRun command@(Retry task Reopen why) ->
        saying . runExceptT $
            ExceptT (reopenedFirst task why) *> ExceptT (onRunCommand steps command)
    ShowRoadmap -> saying roadmapShown
    EditRoadmap edit -> saying $ roadmapEdited edit
    TakeRoadmap from -> saying $ roadmapTaken from
    OnRun command -> saying $ onRunCommand steps command
    RelayAnswers relayed -> relayAnswers relayed

executeChief :: (Shell es) => ChiefStep -> Eff es (Either Failure Told)
executeChief = \case
    CheckChief -> saying $ fmap ((<> "\n") . runIdText) <$> chiefRunHere
    LogLaunch launch building -> saying $ chiefLaunched launch building
    LogRevive run session item -> saying $ chiefRevived run session item
    LogRound handle -> saying $ chiefActs ChiefEvent.RoundStarted (pure handle)
    MergeChief pr judged -> saying $ chiefMerge pr judged
    WatchChief -> Right <$> chiefWatch
    SeeItems handles -> saying $ chiefActs ChiefEvent.Seen handles
    TakeItem handle -> saying $ chiefActs ChiefEvent.Taken (pure handle)
    TellRun run handle text -> saying $ chiefTell run handle text
    AnswerChief relayed -> chiefAnswer relayed
    OpenChief named -> chiefOpen named
    ListActs -> saying chiefDid
    StartNew agent -> saying $ chiefStartsNew agent
    StartRound asked -> saying $ chiefStartsRound asked
    StartItem asked -> chiefStartsItem asked
    StartRevive asked -> saying $ chiefStartsRevive asked
    StartAdmin asked -> saying $ chiefStartsAdmin asked
    CloseIssue closing -> saying $ chiefCloseIssue closing
    ArchiveRun run ended -> saying $ chiefArchive run ended
    ArchiveDead -> chiefArchiveDead
    ActOnItem item act -> saying $ chiefActedOnItem item act
    DraftItem item repo -> saying $ chiefDraftedItem item repo
    SwitchMode command -> saying $ chiefSwitchesMode command

-- | A worker's hand-back piped in by hand: what its command line names, and its message.
data PipedIn = PipedIn
    { role :: AgentRole
    , child :: Maybe RunId
    , worked :: Maybe Worked
    , message :: Text
    }

{- | @state handback@: the message on stdin recorded on the run here, then the
worktrees of a run it ended removed.
-}
handedBackHere ::
    (Shell es) =>
    Steps ->
    AgentRole ->
    Maybe RunId ->
    Maybe Worked ->
    Eff es (Either Failure Text)
handedBackHere steps role child worked = runExceptT $ do
    message <- ExceptT (stdinText "the hand-back")
    again <- lift rereadable
    -- Read before the lock, as the hook reads it. Its failure waits: no run here,
    -- then a strict run's refusal, is told first.
    ahead <- lift (aheadOfWorked worked message)
    let piped = PipedIn {role, child, worked, message}
    (out, ended) <-
        ExceptT . fmap orNoRun . appendingOn . endedBy $ \stamp run ->
            ending again [] stamp run (pipedPlan steps piped ahead (LockedRun stamp run))
    lift $ (out.text <>) <$> maybe (pure "") runWorktreesRemoved ended

-- | What a verifier's or a reviewer's hand-back needs read before the lock.
aheadOfWorked ::
    (Ctx :> es, Git :> es, Log :> es) =>
    Maybe Worked -> Text -> Eff es (Either Failure ReadAhead)
aheadOfWorked worked message = case worked of
    Just (WorkedVerifier group) -> aheadOf (OnVerifier group)
    Just (WorkedReviewer reviewer) -> aheadOf (OnReviewer reviewer)
    Just (WorkedSlice _) -> pure (Right NoneAhead)
    Nothing -> pure (Right NoneAhead)
  where
    aheadOf node =
        runHere
            >>= maybe
                (pure (Right NoneAhead))
                (\run -> readAhead run (const (Just node)) message)

-- | What a piped hand-back records, by the node its worker worked. A strict run takes none.
pipedPlan ::
    Steps ->
    PipedIn ->
    Either Failure ReadAhead ->
    LockedRun ->
    Either Unplanned Plan
pipedPlan steps piped ahead locked@(LockedRun stamp run) = do
    traverse_
        (Left . Refusing . StrictHatch)
        (strictHatch run.state.start (HandbackOf piped.role piped.child piped.worked))
    unlogged $ case piped.worked of
        Just (WorkedReviewer reviewer) ->
            ahead <&> \read' ->
                reviewerHandback stamp run piped.role reviewer read' piped.message
        Just (WorkedSlice slice) -> pipedWorkerPlan steps piped (Just slice) locked
        Just (WorkedVerifier group) ->
            ahead >>= \read' -> verifierHandback run group read' piped.message
        Nothing -> pipedWorkerPlan steps piped Nothing locked

-- | 'pipedPlan' for a worker that is no reviewer or verifier, on the slice it names.
pipedWorkerPlan ::
    Steps -> PipedIn -> Maybe SliceId -> LockedRun -> Either Failure Plan
pipedWorkerPlan steps piped slice (LockedRun stamp run)
    -- The hook's rule ('followedAt'): no step of the run reads it.
    | runsNoStep steps run.g piped.role =
        Right
            ( returnedAlone
                steps
                run.g
                run.state
                piped.role
                Nothing
                (OnSlice <$> slice)
                piped.message
            )
    | otherwise =
        Bifunctor.first
            (handbackFailure run.state piped.role piped.child)
            ( handbackPlan
                steps
                stamp.head
                run.g
                run.state
                (nextAsk run)
                piped.role
                Nothing
                piped.child
                slice
                piped.message
            )

-- | A slice's merge recorded with its changed lines. When they are unknown, why is told first.
sliceMergedHere ::
    (Shell es) => Steps -> SliceId -> Sha -> Eff es (Either Failure Text)
sliceMergedHere steps slice sha = do
    (counted, warned) <- sliceCounts slice
    fmap (warned <>)
        <$> onRunCommand steps (Record (MovesSlice slice (const (SliceMerged sha counted))))

-- | @state roadmap@: the items in order, each with where it stands.
roadmapShown :: (Shell es) => Eff es (Either Failure Text)
roadmapShown = runExceptT $ do
    roadmap <- ExceptT (orNoRun <$> onRun (\_ run -> ([], Right run.state.roadmap)))
    Text.unlines . Roadmap.listLines roadmap <$> lift (startSessions roadmap)

{- | An add, change or drop, saved whole or not at all, each repair of its flags
logged beside it. Refused, it logs nothing and shows the repairs.
-}
roadmapEdited :: (Shell es) => Roadmap.TypedEdit -> Eff es (Either Failure Text)
roadmapEdited edit = do
    -- Read before the lock, and judged after the flags.
    brief <- maybe (pure (Right ())) briefStored (Roadmap.typedBrief edit)
    onLedRun $ \stamp run ->
        let (repairs, made) = Roadmap.editEvents run.state.roadmap edit
         in roadmapSaved stamp run repairs $
                (toList <$> Bifunctor.first (roadmapStopped run) made)
                    <* Bifunctor.first ($ run) brief
  where
    briefStored ref =
        artifactOf ref <&> \case
            Right (StoredFile _) -> Right ()
            Right (StoredUrl _) -> Left (unusable ref Roadmap.AtUrl)
            Left (BytesUnstored _) -> Left (unusable ref Roadmap.BytesNotKept)
            Left (NoArtifact why) -> Left (unusable ref (Roadmap.NotAnArtifact why))
            Left (LogUnread unread) -> Left (const (unreadRefusal ref.run unread))
    unusable ref fault run =
        explainedIn run . RoadmapInputRefused $
            Roadmap.briefNotStored run.state.roadmap edit ref fault

-- | @state roadmap take@: the new items of the other run and their parks, in one append.
roadmapTaken :: (Shell es) => RunId -> Eff es (Either Failure Text)
roadmapTaken from =
    runHere >>= \case
        Just own | own == from -> onLedRun $ \_ run -> refusing run Roadmap.OwnRoadmap
        _ -> runExceptT $ do
            theirs <- (.roadmap) <$> ExceptT (replayedRun from)
            ExceptT . onLedRun $ \stamp run ->
                let mine = run.state.roadmap
                 in case Roadmap.take theirs mine of
                        Left refusal -> refusing run (Roadmap.NotTaken refusal)
                        Right taken ->
                            (Text.unlines (Roadmap.takenLines from theirs mine taken) <$)
                                <$> loggedOr
                                    (notLogged run)
                                    stamp
                                    run
                                    (map ((Cli,) . Event.Roadmap) (Roadmap.takeEvents taken))
  where
    refusing run = ([],) . Left . explainedIn run . RoadmapTakeRefused from
    notLogged run =
        explainedIn run . \case
            -- Any run logs the adds, so it is a park that this run may not log.
            State.NotChiefsRun -> RoadmapTakeRefused from Roadmap.BringsPark
            refusal -> FoldRefused refusal

-- | @state chief roadmap@: chief's act on the item of this name, in chief's run.
chiefActedOnItem ::
    (Shell es) => Text -> Roadmap.ChiefAct -> Eff es (Either Failure Text)
chiefActedOnItem item act = runExceptT $ do
    before' <- ExceptT (onChiefLog (\_ run _ -> ([], Right run.state.roadmap)))
    ended <- lift (Roadmap.endedStarts <$> startSessions before')
    ExceptT . onChiefLog $ \stamp run _ ->
        let (repairs, made) = Roadmap.actEvent ended run.state.roadmap item act
            leftAt =
                Text.unlines
                    [ "left open at head " <> Artifact.shaText sha
                    | Right (Roadmap.PrLeftOpen _ sha _) <- [made]
                    ]
         in fmap (<> leftAt)
                <$> roadmapSaved
                    stamp
                    run
                    repairs
                    (pure <$> Bifunctor.first (roadmapStopped run) made)

{- | @state chief roadmap draft@: the item's empty draft pull request, opened on
GitHub and set on the item. A run again makes only what is missing. An item
that has a pull request is left as it is.
-}
chiefDraftedItem :: (Shell es) => Text -> Repo -> Eff es (Either Failure Text)
chiefDraftedItem name repo = fmap told <$> onChiefsItem name (const (draftOf repo))
  where
    told (pr, saved) =
        saved <> "its pull request: " <> urlText (Artifact.prUrl pr) <> "\n"

{- | What this makes of the item of chief's roadmap that has this name, and what
its save tells. The events it hands back are logged once it is done, each repair
of the name with them. Where it stops, nothing is logged and the repairs are shown.
-}
onChiefsItem ::
    (Shell es) =>
    Text ->
    (Loaded -> Roadmap.Item -> Eff (Error Failure : es) (a, [Roadmap.RoadmapEvent])) ->
    Eff es (Either Failure (a, Text))
onChiefsItem name act = runExceptT $ do
    before' <- ExceptT (onChiefLog (\_ run _ -> ([], Right run)))
    let named = Roadmap.readItem before'.state.roadmap name
    done <-
        lift . runErrorNoCallStack $ act before' =<< orStop (itemFound before' named)
    saved <- ExceptT . onChiefLog $ \stamp run _ ->
        roadmapSaved stamp run (foldMap (toList . (.repair)) named) (snd <$> done)
    (,saved) . fst <$> except done

{- | The roadmap's item of this name, as read. A dropped item reads too: it is
refused here, before GitHub makes anything.
-}
itemFound ::
    Loaded ->
    Either Roadmap.InputRefusal (Repaired Roadmap.ItemId) ->
    Either Failure Roadmap.Item
itemFound run named = do
    item <- Bifunctor.first (roadmapStopped run . Roadmap.NotRead) named
    Bifunctor.first
        (itemRefused run)
        (Work.known Roadmap.kind item.value run.state.roadmap)

-- | Why the roadmap's order of items refuses this.
itemRefused :: Loaded -> Work.Refusal Roadmap.ItemId -> Failure
itemRefused run =
    explainIn run.g run.state . State.RoadmapRefused . Roadmap.ItemGraph

-- | The item's pull request, and what to log of it: nothing when the item has it already.
draftOf ::
    (Error Failure :> es, Shell es) =>
    Repo -> Roadmap.Item -> Eff es (PrAddress, [Roadmap.RoadmapEvent])
draftOf repo item = case item.pr of
    Just pr -> pure (pr, [])
    Nothing -> do
        branch <- allowed =<< RoadmapStart.draftBranch Git.branchNamed item.role item.id
        shown <-
            orStop . Bifunctor.first unread
                =<< gitHubTells (RoadmapStart.shownQuery repo branch) RoadmapStart.parseShown
        pr <-
            goOn branch shown =<< allowed (RoadmapStart.firstStep item.id branch shown)
        pure (pr, [Roadmap.ItemPrSet item.id pr])
  where
    allowed ::
        (Error Failure :> es') => Either RoadmapStart.DraftRefusal a -> Eff es' a
    allowed = orStop . Bifunctor.first (draftRefused repo again)
    goOn branch shown = \case
        RoadmapStart.LogPull pr -> pure pr
        RoadmapStart.Send post -> do
            result <- uncurry Gh.restPost (RoadmapStart.postOf item branch shown post)
            case classify result of
                Left notDone -> stopsNotDone stopped notDone
                Right response ->
                    goOn branch shown
                        =<< orStop
                            (Bifunctor.first stopped (RoadmapStart.stepAfter shown.repo post response))
    unread why = stopped ("not read, nothing made: " <> why)
    stopped why =
        Failure
            Outage
            ("the draft of " <> Roadmap.itemIdText item.id)
            why
            (pure (again `commented` "it makes only what is missing"))
    again =
        Text.unwords
            [ "chief roadmap draft"
            , shellWord (Roadmap.itemIdText item.id)
            , "--repo " <> Artifact.repoText repo
            ]

-- | Ends in this failure, told why GitHub did not do the write.
stopsNotDone ::
    (Clock :> es, Error Failure :> es) => (Text -> Failure) -> NotDone -> Eff es a
stopsNotDone stopped notDone = do
    at <- Clock.now
    throwError (stopped (RoadmapStart.notDoneText at notDone))

-- | Why no draft is opened, with the command to run again. Nothing was made in either case.
draftRefused :: Repo -> Text -> RoadmapStart.DraftRefusal -> Failure
draftRefused repo again = \case
    RoadmapStart.NoBranchName name ->
        Failure
            BadInput
            ("branch " <> name)
            "git takes no branch of this name, or a 10x item's name makes no epic of it"
            ( ("state roadmap add --help" `commented` "add the item again under a plainer id")
                :| ["state roadmap drop --help" `commented` "then drop this one"]
            )
    RoadmapStart.BranchTaken branch closed ->
        Failure
            BadInput
            ("branch " <> Artifact.branchText branch)
            "it holds other work than the item's empty commit, and has no open pull request"
            (openedFrom branch closed :| [again `commented` "once the pull request is open"])
  where
    openedFrom branch = \case
        Just pr ->
            ("gh pr reopen " <> urlText (Artifact.prUrl pr))
                `commented` "only if that work is the item's"
        Nothing ->
            Text.unwords
                [ "gh pr create --draft"
                , "--head " <> shellWord (Artifact.branchText branch)
                , "--repo " <> Artifact.repoText repo
                ]
                `commented` "only if that work is the item's"

-- | The worktree's run, locked for a command of the session that leads it.
onLedRun ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es, RoFileSystem :> es) =>
    (Stamp -> Loaded -> ([Envelope], Either Failure a)) -> Eff es (Either Failure a)
onLedRun act =
    orNoRun
        <$> onRun (\stamp run -> maybe (act stamp run) (([],) . Left) (untaken stamp run))

{- | These events of the roadmap and each repair of what was typed, saved whole
or not at all. Refused, it logs nothing and shows the repairs.
-}
roadmapSaved ::
    Stamp ->
    Loaded ->
    [Repair] ->
    Either Failure [Roadmap.RoadmapEvent] ->
    ([Envelope], Either Failure Text)
roadmapSaved stamp run repairs made =
    Bifunctor.second (Bifunctor.bimap refused ((told <>) . recordedLines . fst)) $
        either (([],) . Left) (loggedAll stamp run . map (Cli,) . events) made
  where
    told = Text.unlines (map repairLine repairs)
    refused failure = failure {shown = told <> failure.shown}
    events changes = map repaired repairs <> map Event.Roadmap changes
    repaired repair =
        Event.Observed . Observation.InputRepaired $
            Observation.InputRepair
                (Observation.FlagName repair.flag)
                repair.given
                repair.form

roadmapStopped :: Loaded -> Roadmap.EditStop -> Failure
roadmapStopped run =
    explainedIn run . \case
        Roadmap.NotRead refusal -> RoadmapInputRefused refusal
        Roadmap.NotMade refusal -> RoadmapEditRefused refusal

-- | A command's refusal, told from where the run is and at its Fuel.
explainedIn :: Loaded -> CommandRefusal -> Failure
explainedIn run =
    explainRefusal
        run.g
        (strictness run.state.start)
        (State.fuelOf run.state)
        run.state.at

{- | What is known of the session of each start of the roadmap, for
'Roadmap.endedStarts'. Only one that opened no run is asked whether it lives.
-}
startSessions ::
    (Log :> es, Sessions :> es) =>
    Roadmap.Roadmap -> Eff es (Map SessionId Roadmap.StartSession)
startSessions roadmap = sequenceA (Map.fromSet known sessions)
  where
    sessions =
        Set.fromList (foldMap (itemSessions roadmap . (.id)) (Roadmap.items roadmap))
    known session =
        ownRunOf session >>= \case
            Caller.OwnRun run ->
                fromRight Roadmap.OwnRunGoesOn . (overOrOn run =<<) <$> wholeLog run
            Caller.OwnRunUnread -> pure Roadmap.OwnRunGoesOn
            Caller.NoOwnRun -> unopened <$> sessionState session
    overOrOn run logged =
        replayed run logged <&> \(_, state) ->
            if State.over state
                then Roadmap.OwnRunOver (NonEmpty.last logged).ts
                else Roadmap.OwnRunGoesOn
    unopened = \case
        Dead -> Roadmap.NoRunAndDead
        Idle -> Roadmap.NoRunMaybeAlive
        AtWork _ -> Roadmap.NoRunMaybeAlive
        CannotTell _ -> Roadmap.NoRunMaybeAlive

-- | The session of each start of this item, while it is not merged.
itemSessions :: Roadmap.Roadmap -> Roadmap.ItemId -> [SessionId]
itemSessions roadmap item =
    [ start.session
    | Roadmap.Unmerged underway <- [Roadmap.progressOf roadmap item]
    , start <- Roadmap.allStarts underway.starts
    ]

-- | A command on the run here: what it needs read first, then planned and recorded under the lock.
onRunCommand ::
    (Shell es) => Steps -> RunCommand -> Eff es (Either Failure Text)
onRunCommand steps command = runExceptT $ do
    reads' <- ExceptT (commandReads command)
    again <- lift rereadable
    ExceptT $
        handingBack
            steps
            (\stamp run -> commandEnding steps again reads' command (LockedRun stamp run))
            <&> \case
                -- With no run, nothing says where the run is: every event is named.
                NoRun | RecordUnknown name <- command -> Left (anyEvent name)
                NoRun -> Left noRun
                Ran result -> result

-- | What the command needs, read before the lock, as GitHub is.
commandReads ::
    (Shell es) => RunCommand -> Eff es (Either Failure CommandReads)
commandReads command = runExceptT $ do
    (reviewing, wordsRead) <- case readBefore command of
        ReadsFile path -> (,) <$> ExceptT reviewingHere <*> lift (FileRead <$> readAt path)
        ReadsJudgement -> besideReviewing (fmap JudgementRead <$> childJudgedHere)
        ReadsLines pointed -> besideReviewing (fmap LinesRead <$> linesAtHeadHere pointed)
        ReadsNothing -> (,NothingRead) <$> ExceptT reviewingHere
    lift $ do
        answerer <- answererHere command
        unknown <- Monad.filterM unstored (evidenceOf command)
        -- The gaps a filed gap may repeat: read before it is logged, never itself.
        roots <- concat <$> sequenceA [Log.openGaps | Record (Filing _) <- [command]]
        absent <- portsAbsent command
        pure
            CommandReads
                { wordsRead
                , unstored = unknown
                , roots
                , absent
                , reviewing
                , answerer
                }
  where
    -- One 'ExceptT' over the two: the second is read even when the first fails.
    besideReviewing second = ExceptT $ liftA2 (,) <$> reviewingHere <*> second

{- | What a command appends and prints, its run locked: a held one only its
refusal, any other its plan, after the events due before it.
-}
commandEnding ::
    Steps ->
    Reread ->
    CommandReads ->
    RunCommand ->
    LockedRun ->
    (Appending, Either Failure Output)
commandEnding steps again reads' command (LockedRun stamp run) =
    case heldFor reads'.answerer command stamp run of
        Just failure -> (eventsOnly [], Left failure)
        Nothing ->
            let (owed, asked) = dueBefore command stamp run
             in ending
                    again
                    (readBytes (toList (namedFile reads'.wordsRead)))
                    stamp
                    run
                    (settledFirst owed <$> planOf steps reads' (LockedRun stamp asked) command)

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

{- | Who answers or parks a question, read without the lock as 'reviewingHere'
reads; for any other command, no run is read. A fleet run that does not read
proves nothing, so it never keeps an agent from answering.
-}
answererHere ::
    (Environment :> es, Log :> es) => RunCommand -> Eff es Answerer
answererHere = \case
    Answer {} -> answerer
    Park _ _ -> answerer
    Record _ -> pure NotKnownChief
    RecordUnknown _ -> pure NotKnownChief
    Brief _ _ -> pure NotKnownChief
    ShowRun -> pure NotKnownChief
    Override _ _ -> pure NotKnownChief
    Void _ _ -> pure NotKnownChief
    AskOwn {} -> pure NotKnownChief
    AskFrom {} -> pure NotKnownChief
    RuleOn {} -> pure NotKnownChief
    Forward _ _ -> pure NotKnownChief
    Retry {} -> pure NotKnownChief
    StopRun _ -> pure NotKnownChief
    Pending -> pure NotKnownChief
    ListRequirements -> pure NotKnownChief
    NoteOn {} -> pure NotKnownChief
    MoveEpic _ _ -> pure NotKnownChief
    RaiseFrom _ _ -> pure NotKnownChief
  where
    answerer = either (const NotKnownChief) (const ByChief) <$> chiefRunHere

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

{- | Each verifier's verdict, by its finding, passed or refused: refused when
triage did not keep the finding or a Proven Major or Blocker has no reach
('Verification.verdictRefusal'), else when its evidence's quote is not on
its line. The file is read at the reviewed head, or, when the logged diff
deleted it, at the merge base of the head and the diff's base: refused when
that base is unknown or shares no history with the head. The head is
fetched first, as only a verdict with evidence needs it; a fetch that fails
throws 'VerdictsUnread', and any other git failure throws as 'Git.fileAt'
does. Run before the lock; the append must take only a verdict this passed.
-}
checkVerdicts ::
    (Git :> es) =>
    Sha ->
    Maybe Event.Branch ->
    [ReviewLog.DiffFile] ->
    Map Finding.FindingId Finding.Decision ->
    [(Finding.FindingId, Verification.Verification)] ->
    Eff
        es
        [(Finding.FindingId, Either Verification.VerifyRefusal Verification.Verification)]
checkVerdicts head' base files decisions verdicts = do
    Monad.unless (null [() | (_, ToQuote _ _) <- ruled]) $
        Git.fetchCommit head' Git.ShaOnOrigin >>= either (throwIO . VerdictsUnread) pure
    traverse
        ( \(findingId, ruling) ->
            (findingId,) <$> case ruling of
                Ruled result -> pure result
                ToQuote evidence verdict ->
                    maybe (Right verdict) Left . quoteRefusalIn evidence <$> quotedIn evidence
        )
        ruled
  where
    ruled =
        [ (findingId, rulingOf (Map.lookup findingId decisions) verdict)
        | (findingId, verdict) <- verdicts
        ]
    deleted = [file.path | file <- files, file.change == ReviewLog.Deleted]
    quotedIn evidence
        | evidence.path `elem` deleted =
            maybe (pure Nothing) (Git.mergeBase head') base
                >>= maybe (pure NoBaseCommit) (fmap ReadAt . (`Git.fileAt` evidence.path))
        | otherwise = ReadAt <$> Git.fileAt head' evidence.path

-- | A verdict ruled on before any file is read, or the evidence it still must quote.
data Ruling
    = Ruled (Either Verification.VerifyRefusal Verification.Verification)
    | ToQuote Verification.Evidence Verification.Verification

rulingOf :: Maybe Finding.Decision -> Verification.Verification -> Ruling
rulingOf decision verdict = case (Verification.verdictRefusal decision verdict, Verification.evidenceOf verdict) of
    (Just refusal, _) -> Ruled (Left refusal)
    (Nothing, Nothing) -> Ruled (Right verdict)
    (Nothing, Just evidence) -> ToQuote evidence verdict

-- | The file a quote is read in: at a commit, or none as no base commit is known.
data Quoted = NoBaseCommit | ReadAt Finding.FileAt

quoteRefusalIn ::
    Verification.Evidence -> Quoted -> Maybe Verification.VerifyRefusal
quoteRefusalIn evidence = \case
    NoBaseCommit -> Just (Verification.NoBase evidence)
    ReadAt Finding.Absent -> Just (Verification.FileAbsent evidence)
    ReadAt (Finding.Present fileLines) -> Verification.quoteRefusal evidence fileLines

-- | Why the verdicts' check read nothing: the head did not fetch.
newtype VerdictsUnread = VerdictsUnread Text
    deriving stock (Show)

instance Exception VerdictsUnread

-- | What a hand-back needs read before the lock, by the node its worker ran on.
data ReadAhead
    = NoneAhead
    | VerdictsAhead Verification.VerifierGroup Attempt.Checked
    | SectionsAhead DiffLines.Sections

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

sectionsAhead :: ReadAhead -> DiffLines.Sections
sectionsAhead = \case
    SectionsAhead sections -> sections
    NoneAhead -> mempty
    VerdictsAhead _ _ -> mempty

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

{- | A verifier's hand-back on a group of these findings, its verdicts
checked as 'checkVerdicts' checks them, against the decisions on the
group's findings alone: a verdict on any other is refused as not kept.
A head that does not fetch, or a
review that logged none, checks nothing ('Attempt.Unread'): the attempt fails.
-}
verdictsChecked ::
    (Git :> es) =>
    ReviewLog.ReviewLog ->
    NonEmpty Finding.FindingId ->
    Text ->
    Eff es Attempt.Checked
verdictsChecked review findings message = case ReviewLog.diffOf review of
    Just ReviewLog.Diff {base, headSha = Just head', files} ->
        either (\(VerdictsUnread why) -> Attempt.Unread why) Attempt.Checked
            <$> try
                ( checkVerdicts
                    head'
                    base
                    files
                    ( Map.restrictKeys
                        (ReviewLog.triagedDecisions review)
                        (Set.fromList (toList findings))
                    )
                    (Map.toList (foundVerdict <$> (Attempt.verdictsOf findings message).verdicts))
                )
    _ -> pure (Attempt.Unread "the review logged no reviewed head")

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

{- | What a verifier's hand-back tells, and the verdicts it adds, by its
group's findings and the verdicts logged before ('Attempt.settleVerdicts'):
none for a group the run lacks.
-}
verifierTold ::
    RunState ->
    ReadAhead ->
    Text ->
    Maybe ([Event], Event.Told)
verifierTold state ahead message = case ahead of
    VerdictsAhead group checks ->
        Verifier.groupFindings group state.verifiers <&> \findings ->
            Attempt.settleVerdicts findings state.review.verifications message checks
    NoneAhead -> Nothing
    SectionsAhead _ -> Nothing

-- | The requirements the run's review is checked against, where it keeps them.
reviewRequirements :: RequirementsAt ParentReview -> RunState -> Requirements
reviewRequirements at state = case at of
    OwnLog -> state.requirements
    ParentLog parent -> parent.requirements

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

{- | The run and every run below it. One whose log does not read or replay is
'Unread', never left out, and the runs below it are not looked for.
-}
memberOf :: (Log :> es) => RunId -> Eff es Member
memberOf run = either (const (Unread run)) Read <$> lineageOf run

-- | The run and every run below it, or why its own log does not read or replay.
lineageOf :: (Log :> es) => RunId -> Eff es (Either Failure Lineage)
lineageOf run = runExceptT $ do
    logged <- ExceptT (wholeLog run)
    (_, state) <- except (replayed run logged)
    lift $ Lineage logged state <$> (traverse memberOf =<< Log.children run)

-- | The run's log replayed, read without the lock.
replayedRun :: (Log :> es) => RunId -> Eff es (Either Failure RunState)
replayedRun run = (>>= fmap snd . replayed run) <$> wholeLog run

-- | The run's whole log, read without the lock: one that does not read, or holds nothing, refuses.
wholeLog :: (Log :> es) => RunId -> Eff es (Either Failure (NonEmpty Envelope))
wholeLog run =
    Log.readUntil run Nothing <&> \case
        Left unread -> Left (unreadRefusal run unread)
        Right Log.Logged {events = []} -> Left (noSuchRun run)
        Right Log.Logged {events = first : rest} -> Right (first :| rest)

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

{- | A line of any run as stored, read without the lock and cut at its seq,
so a later line this state cannot read refuses nothing.
-}
storedLine :: (Log :> es) => EventRef -> Eff es (Either Log.Unread Stored)
storedLine ref =
    fmap stored <$> Log.readUntil ref.run (Just (max 1 ref.seq))
  where
    stored logged = case logged.events of
        [] -> NoSuchRun
        events -> maybe NoSuchLine StoredLine (find ((== ref.seq) . (.seq)) events)

{- | @state gap proposed|fixed|wontfix|source|same <run:seq>@: the gap's
status, source or link event, appended to the gap's own run under its lock,
in any state the run is in, and in a run the flow's graph has changed under
since too, replayed leniently ('replayedLeniently'). A seq that is no gap,
or a gap closed already, is refused there and logged; a run the store lacks
is only told. A move or a link is decided across runs first ('movePlan',
'linkPlan'), as only the root's run says whether a link still holds.
-}
changeGap ::
    (Shell es) => EventRef -> Gap.GapChange -> Eff es (Either Failure Text)
changeGap ref change = case change of
    Gap.Moves move -> acrossRuns ref.run (movePlan ref move)
    Gap.Sources source ->
        inRunOf replayedLeniently ref (OfGap (GapSourced ref.seq source)) unknown fix
    Gap.SameAs root -> acrossRuns root.run (linkPlan ref root)
  where
    acrossRuns named plan =
        inRunWith
            (Log.appendingBeside (Log.GapLinked named) ref.run)
            replayedLeniently
            ref
            plan
            unknown
            fix
    unknown = State.UnknownGap ref.seq change []
    fix = "state resume" `commented` "it names the open gaps, each as run:seq"

{- | The move of gap @gap@, refused while it is linked to a gap that still
holds it ('GapCluster.linkedTo'), as its root moves for it. The refusal
names the cluster's root ('GapCluster.rootOf'), not the gap linked to, so
its fix line works at any chain depth. A member of a voided root is open
again and moves. The rest is the fold's to judge.
-}
movePlan ::
    EventRef ->
    Gap.GapMove ->
    [(RunId, Either Log.Unread Log.Logged)] ->
    Loaded ->
    Either Unplanned Plan
movePlan gap move others run =
    Plan [OfGap (GapMoved gap.seq move)] (const recorded)
        <$ notLinked
            (GapCluster.linksAmong (gapsAround others run.state))
            gap
            (Gap.Moving move)

{- | The link of gap @dup@ to the gap @root@ names, decided across runs
('GapCluster.decideLink') over the dup's run and the runs beside it: its
@gap_same@, nothing when the link holds already, or the refusal. A dup
linked to a root that still holds it links nowhere else; a member of a
voided root is open again. The dup's own state, open, is the fold's to
judge.
-}
linkPlan ::
    EventRef ->
    EventRef ->
    [(RunId, Either Log.Unread Log.Logged)] ->
    Loaded ->
    Either Unplanned Plan
linkPlan dup root others run =
    case GapCluster.decideLink named (`Map.lookup` statuses) dup root of
        GapCluster.Link ->
            Plan [OfGap (GapSame dup.seq root)] (const recorded)
                <$ notLinked named dup (Gap.Linking root)
        GapCluster.AlreadyHolds ->
            Right
                (heldAlready ("gap " <> eventRefText dup <> " same as " <> eventRefText root))
        GapCluster.Refused why -> Left (Refusing (LinkRefused dup root why))
  where
    statuses = gapsAround others run.state
    named = GapCluster.linksAmong statuses

-- | Refuses the change of a gap linked to one that still holds it, naming its cluster's root.
notLinked ::
    GapCluster.Links -> EventRef -> Gap.StatusChange -> Either Unplanned ()
notLinked named gap change =
    for_ (GapCluster.linkedTo named gap) $ \_ ->
        Left . Refusing . FoldRefused $
            State.GapLinked gap (GapCluster.rootOf named gap) change

{- | Every gap of this run and the runs beside it, each replayed leniently,
by its status. A run beside that does not read or replay holds no gap.
-}
gapsAround ::
    [(RunId, Either Log.Unread Log.Logged)] ->
    RunState ->
    Map EventRef Gap.GapStatus
gapsAround others current =
    Map.fromList
        [ (EventRef state.run n, tracked.status)
        | state <- current : beside
        , (n, tracked) <- state.gaps
        ]
  where
    beside =
        [ state
        | (other, Right Log.Logged {events = first : rest}) <- others
        , other /= current.run
        , Right (_, state) <- [replayedLeniently other (first :| rest)]
        ]

{- | @state record user_needed <run:seq> --done@: the need's close,
appended to the need's own run as a gap move is ('inRunOf'), when that run
shares the caller's run tree: the same root run ('rootRun'). The caller's
run is the one 'resumedRun' finds. A run outside that tree, the store lacking
it too, is refused before any append, and only told.
-}
closeNeed ::
    (Shell es) => EventRef -> Maybe NonBlank -> Eff es (Either Failure Text)
closeNeed ref note = runExceptT $ do
    caller <- except . maybe (Left noRun) Right =<< ExceptT resumedRun
    sameTree <- lift $ (==) <$> rootRun caller <*> rootRun ref.run
    Monad.unless sameTree $ do
        state <- ExceptT (replayedRun caller)
        except . Left . outsideRunTree ref caller $ State.openNeeds state
    ExceptT $
        inRunOf
            replayed
            ref
            (OfQuestion (UserNeededDone ref.seq note))
            (State.NoOpenNeed ref.seq [])
            ("state resume" `commented` "it lists what is owed to the user, each as run:seq")

{- | The run a run's tree grows from: its parent's root, else itself. A run
the store lacks, or whose first line this state cannot read, is its own root.
-}
rootRun :: (Log :> es) => RunId -> Eff es RunId
rootRun run =
    startedAs run
        >>= maybe (pure run) rootRun . (>>= parentRun . (.principal))

{- | The event for the line @ref@ names, appended to that line's run under
its lock, as this replays it, whichever run the worktree holds: refused
there and logged as any event is. A run the store lacks is only told, with
the code of @unknown@, what the run would refuse, and @fix@.
-}
inRunOf ::
    (Shell es) =>
    (RunId -> NonEmpty Envelope -> Either Failure (OpenGraph, RunState)) ->
    EventRef ->
    Event ->
    State.Refusal ->
    Text ->
    Eff es (Either Failure Text)
inRunOf replaying ref event =
    inRunWith
        (\decide -> Log.appending ref.run (decide []))
        replaying
        ref
        (\_ _ -> Right (Plan [event] (const recorded)))

{- | 'inRunOf', the plan decided under this lock of the line's run, over
the logs of the runs it reads beside it.
-}
inRunWith ::
    (Shell es) =>
    ( ( [(RunId, Either Log.Unread Log.Logged)] ->
        Either Log.Unread Log.Logged ->
        (Appending, Ran Output)
      ) ->
      Eff es (Ran Output)
    ) ->
    (RunId -> NonEmpty Envelope -> Either Failure (OpenGraph, RunState)) ->
    EventRef ->
    ([(RunId, Either Log.Unread Log.Logged)] -> Loaded -> Either Unplanned Plan) ->
    State.Refusal ->
    Text ->
    Eff es (Either Failure Text)
inRunWith lock replaying ref plan unknown fix = do
    stamp <- now
    lock (loadedBy replaying ref.run . recording stamp) <&> \case
        NoRun -> Left noSuchLine
        Ran result -> (.text) <$> result
  where
    recording stamp others run =
        Bifunctor.first eventsOnly (record stamp run (repeat Cli) (plan others run))
    noSuchLine =
        Failure
            BadInput
            ((refusalCode (FoldRefused unknown)).codeText <> " " <> eventRefText ref)
            "no such run in the run store"
            (pure fix)

readAt :: (RoFileSystem :> es) => FilePath -> Eff es (AbsPath, Contents)
readAt raw = FileSystem.absolute raw >>= \path -> (path,) <$> FileSystem.readContents path

-- | A file read before the lock, or the refusal logged for one that may not be read.
readable :: (AbsPath, Contents) -> Either Unplanned (AbsPath, ByteString)
readable (path, contents) = case contents of
    Readable bytes -> Right (path, bytes)
    Unreadable -> Left (Refusing (FileUnreadable path))

{- | @state artifact <path|url> --kind <k> [--from <seq>] [--span <seq>]
[--label <l>]... --tier <tier>@: the worktree's run registers a file or a URL. A file is read once, before
the lock, and its digest and blob come from those bytes, in the append that
logs it; a file that may not be read logs a refusal.
-}
registerArtifact ::
    (Shell es) =>
    Location FilePath ->
    Maybe Natural ->
    Maybe SpanId ->
    Set RunLabel ->
    Tier ->
    Eff es (Either Failure Text)
registerArtifact location from by labels tier = do
    named <- traverse readAt location
    fmap (.text) . orNoRun <$> appendingOn (registering named)
  where
    registering named stamp run =
        withBlobs (readBytes (toList named)) . record stamp run (repeat Cli) $ do
            found <- traverse readable named
            unlogged (registerPlan run found from by labels tier)

{- | The artifact a location read gives, derived from the run's artifact of
this seq and made by the agent of this span, if any, under these labels, at this tier. A span is any the run
started, open or ended: a lead often registers a report after its hand-back.
-}
registerPlan ::
    Loaded ->
    Location (AbsPath, ByteString) ->
    Maybe Natural ->
    Maybe SpanId ->
    Set RunLabel ->
    Tier ->
    Either Failure Plan
registerPlan run found from by labels tier = do
    for_ from derivable
    for_ by spanned
    pure $
        Plan
            [OfNote (ArtifactLogged (artifactAt found) from by labels tier)]
            (\_ -> printed . foldMap (uncurry registeredLines) . artifactsWritten)
  where
    registeredLines n logged =
        artifactLine run.state.run n logged
            <> "show: state artifact show "
            <> numberedText run.state.run n
            <> "\n"
    derivable n
        | n `elem` map fst (artifactsOf run.logged) = Right ()
        | otherwise =
            notThere "--from" n "is no artifact" "<the seq state artifact printed>"
    spanned span'
        | span' `elem` map fst (spansOf run.logged) = Right ()
        | otherwise =
            notThere
                "--span"
                span'.spanSeq
                "starts no span"
                "<the seq of the agent's span_started>"
    notThere option n why value =
        Left
            ( Failure
                BadInput
                (option <> " " <> tshow n)
                ("line " <> tshow n <> " of run " <> runIdText run.state.run <> " " <> why)
                ( pure $
                    "state artifact <path|url> --kind <k> "
                        <> tierChoice
                        <> " "
                        <> option
                        <> " "
                        <> value
                )
            )

-- | The artifact at a location, a file's named by the bytes read.
artifactAt :: Location (AbsPath, ByteString) -> Artifact
artifactAt = \case
    AtUrl kind uri -> Url kind uri
    AtPath kind (path, bytes) -> File (register kind path bytes).file

{- | @artifact 7f3a:14 plan sha256:3b9c... 14212 bytes, content stored@, or
@path only@ when its bytes are not kept; a URL's names the URL instead.
-}
artifactLine :: RunId -> Natural -> Artifact -> Text
artifactLine run n artifact =
    "artifact " <> numberedText run n <> " " <> case artifact of
        File file ->
            fileKindText file.kind
                <> " "
                <> digestText file.ref.sha256
                <> " "
                <> tshow file.ref.size.bytes
                <> " bytes, "
                <> (if snapshotted file.kind file.ref.size then "content stored" else "path only")
                <> "\n"
        Url kind uri -> urlKindText kind <> " " <> uriText uri <> "\n"

-- | The artifacts these lines log, each with its seq.
artifactsWritten :: [Written] -> [(Natural, Artifact)]
artifactsWritten written = artifactsOf [w.envelope | w <- written]

{- | The append of these lines and the blobs of the files they register,
from the bytes read before the lock: a refusal registers none.
-}
withBlobs :: [ByteString] -> ([Envelope], a) -> (Appending, a)
withBlobs bytesRead (new, result) =
    (Appending new (blobsOf bytesRead (map snd (artifactsOf new))), result)

{- | What the one re-snapshot step reads before the lock: the files the run
registered, to register again, and the session transcripts it has yet to
register once.
-}
data Reread = Reread
    { files :: [(FileArtifact, Contents)]
    , transcripts :: [(AbsPath, Contents)]
    }

{- | The newest file of each path the worktree's run registered, of a kind
that keeps its bytes, and each 'unregistered' transcript, each read now:
before the lock, as GitHub is. A run that does not load reads none: the
command's own load tells why.
-}
rereadable :: (Shell es) => Eff es Reread
rereadable =
    onRun (\_ run -> ([], Right (keptFiles run.logged, unregistered run))) >>= \case
        Ran (Right (files, transcripts)) ->
            Reread
                <$> traverse (\file -> (file,) <$> FileSystem.readContents file.ref.path) files
                <*> traverse (\path -> (path,) <$> FileSystem.readContents path) transcripts
        Ran (Left _) -> pure (Reread [] [])
        NoRun -> pure (Reread [] [])

-- | The newest file of each path these lines registered, of a kind that keeps its bytes.
keptFiles :: (Foldable t) => t Envelope -> [FileArtifact]
keptFiles logged =
    [ file
    | (_, file) <- Map.elems (newest (artifactsOf logged))
    , keepsContent file.kind
    ]

{- | The transcripts the run's sessions name that no artifact of the run
names yet: each is registered once, the first time it is read (S9).
-}
unregistered :: Loaded -> [AbsPath]
unregistered run =
    -- A set: each path once, in path order.
    Set.toList . Set.fromList $
        [ path
        | line <- toList run.logged
        , OfEngine (SessionStarted session) <- [line.event]
        , Just path <- [session.transcript]
        , Map.notMember path (newest (artifactsOf run.logged))
        ]

{- | The files to register again, from those read before the lock: each whose
bytes changed, derived from the newest artifact of its path, and the paths
that could not be read, skipped; and each transcript read that is still
'unregistered', by path and digest alone. A file registered again since it
was read waits for the next handover or end (#552 ruling 5). A transcript
not yet readable is no skip: it waits for the next one.
-}
resnapshotOf :: Loaded -> Reread -> ([Event], [AbsPath])
resnapshotOf run again =
    (rewritten <> firstRead, skipped)
  where
    rewritten =
        [ OfNote
            ( ArtifactLogged
                (File fresh.file)
                (Just from)
                Nothing
                (labelsAt from)
                (tierAt from)
            )
        | fresh <- snapshots
        , Just (from, _) <- [Map.lookup fresh.file.ref.path latest]
        ]
    firstRead =
        [ OfNote
            ( ArtifactLogged
                (File (register Transcript path bytes).file)
                Nothing
                Nothing
                mempty
                Archive
            )
        | (path, Readable bytes) <- again.transcripts
        , path `elem` unregistered run
        ]
    latest = newest (artifactsOf run.logged)
    source n = filter ((== n) . (.seq)) (toList run.logged)
    -- A snapshot keeps the labels of the one it derives from.
    labelsAt n = foldMap (Event.labelsOf . (.event)) (source n)
    {- And its tier: the latest the run gave it, else, as a voided source
    has none in the run's state, the one it was logged at. -}
    tierAt n =
        fromMaybe
            Useful
            ( Map.lookup n run.state.tiers
                <|> listToMaybe
                    [tier | line <- source n, OfNote (ArtifactLogged _ _ _ _ tier) <- [line.event]]
            )
    (snapshots, skipped) =
        resnapshot
            [ (file, contents)
            | (file, contents) <- again.files
            , (snd <$> Map.lookup file.ref.path latest) == Just file
            ]

-- | The bytes of the files read that could be read.
readBytes :: [(a, Contents)] -> [ByteString]
readBytes files = [bytes | (_, Readable bytes) <- files]

{- | 'record' with the blobs of the files it registers, its plan
'resnapshotting' first, from the files read before the lock.
-}
ending ::
    Reread ->
    [ByteString] ->
    Stamp ->
    Loaded ->
    Either Unplanned Plan ->
    (Appending, Either Failure Output)
ending again bytesRead stamp run plan =
    recordedWithBlobs
        again
        bytesRead
        stamp
        run
        (resnapshotted stamp again run <$> plan)

-- | 'record' with the blobs of the files it registers, from the files read before the lock.
recordedWithBlobs ::
    Reread ->
    [ByteString] ->
    Stamp ->
    Loaded ->
    Either Unplanned Plan ->
    (Appending, Either Failure Output)
recordedWithBlobs again bytesRead stamp run plan =
    withBlobs
        (bytesRead <> readBytes again.files)
        ( record
            stamp
            run
            (foldMap (map (plannedSource run.state.run) . (.events)) plan)
            plan
        )

{- | Who writes an event a command planned: the CLI, but a span's end is
keyed on its span as the hook keys it ('spanEndedSource'), so the store
logs it once, whoever ends the span first. A command ends only an open span
('Fold.returnOf'), never one a hand-back replaces.
-}
plannedSource :: RunId -> Event -> Source
plannedSource run event =
    maybe
        Cli
        (spanEndedSource run)
        (listToMaybe [ended | OfEngine (SpanEnded ended _ _ _) <- [event]])

-- | The plan, its events 'resnapshotting' first, saying the files skipped first.
resnapshotted :: Stamp -> Reread -> Loaded -> Plan -> Plan
resnapshotted stamp again run planned =
    let (events, skipped) = resnapshotting stamp again run planned.events
     in Plan events (\after written -> printed skipped <> planned.say after written)

{- | The events a command writes, the run's changed files registered again,
and its sessions' new transcripts registered, ahead of them when they hand the run over or end it, as it leaves its flow
or stops (R8); and the lines naming the files skipped. 'ArtifactLogged'
moves no run, so whether the events end it does not depend on them. Only
the writes an agent asks for run it: @state next@, a hook and 'handedUp'
read no file, so a flow they end re-snapshots none (a known gap).
-}
resnapshotting ::
    Stamp -> Reread -> Loaded -> [Event] -> ([Event], Text)
resnapshotting stamp again run events
    | handsOver || ends =
        let (snapshots, skipped) = resnapshotOf run again
         in (snapshots <> events, foldMap skippedLine skipped)
    | otherwise = (events, "")
  where
    handsOver = not (null [() | HandedOver _ <- events])
    ends = case commit stamp run (map (Cli,) events) of
        Right (_, after) -> not (State.over run.state) && State.over after.state
        Left _ -> False
    skippedLine path =
        "skipped " <> pathText path <> ": gone or unreadable, its last snapshot kept\n"

{- | @state handover@: the worktree's run handed over to a fresh agent. Each
registered file whose bytes changed is registered again first, in the same
append; one gone or unreadable is skipped and named, and never refuses the
handover (R7). A packet that lacks what a fresh agent needs ('missingOf') is
refused first, one fix line per item. A context handover not yet reviewed is
refused last, showing the index its successor would load ('unreviewed').
-}
handOver ::
    (Shell es) => Steps -> Handover -> Review -> Eff es (Either Failure Text)
handOver steps handover review = runExceptT $ do
    reads' <- lift (HandoverReads <$> rereadable <*> besideHere <*> relayLauncher)
    (text, gone) <-
        ExceptT . fmap orNoRun . appendingOn $ \stamp run ->
            goneAlong run handover.reason $
                handoverSettled steps reads' handover review (LockedRun stamp run)
    lift ((text <>) <$> maybe (pure "") goneUp gone)

-- | What a handover reads before the lock.
data HandoverReads = HandoverReads
    { again :: Reread
    , beside :: (Beside, [Text])
    -- ^ What the review's packet prints beside the log, and the log's rows.
    , launcher :: Maybe Text
    }

{- | The handover as the locked run takes it, or why it does not. A refusal of
its own logs no Refused event: the check guards no edge of the run's flow, so
the log has nothing to warn of, and the agent reruns once it is fixed.
-}
handoverSettled ::
    Steps ->
    HandoverReads ->
    Handover ->
    Review ->
    LockedRun ->
    (Appending, Either Failure Output)
handoverSettled steps reads' handover review (LockedRun stamp run) =
    case nonEmpty (missingOf run.state run.logged) of
        Just missing -> refusing (incomplete missing)
        Nothing -> case handover.reason of
            Event.Context -> byContext
            Event.User -> accepted
            Event.Crash -> accepted
  where
    refusing failure = (eventsOnly [], Left failure)
    accepted = recordedWithBlobs reads'.again [] stamp run (Right plan)
    byContext = case drain of
        Relay.Busy agents
            -- A fresh session would lose the agents at work: the run drains first (#649).
            | Relay.draining (keptEvents run) ->
                refusing (drainsWhileAtWork pace run.state agents)
            -- Called before the warn limit: a lead whose drain would hold it leads
            -- on; one that paces its own may hand over at any size, so it waits.
            | otherwise -> refusing $ case pace of
                Relay.HoldsNewWork -> leadsWhileAtWork agents
                Relay.LeadPaces -> drainsWhileAtWork pace run.state agents
        Relay.Drained -> case review of
            Reviewed -> accepted
            Unreviewed fix -> case commit stamp run (map (Cli,) plan.events) of
                Right (written, after) -> refusing (unreviewed (indexOf written after) fix)
                -- A handover the fold refuses is refused as the accept does, logged.
                Left _ -> accepted
    indexOf = uncurry reviewIndex reads'.beside (readBytes reads'.again.files)
    drain = drainOf steps run.state
    pace = drainPace run.state.start.flow
    -- Computed once: the review shows the log these events make, and the accept appends them.
    plan =
        resnapshotted
            stamp
            reads'.again
            run
            (handoverPlan reads'.launcher run drain handover)

{- | The handover's own events, a finished drain's end first: it finished only
once no agent is at work, whatever the reason.
-}
handoverPlan :: Maybe Text -> Loaded -> Relay.Drain -> Handover -> Plan
handoverPlan launcher run drain handover =
    Plan
        (drained <> [HandedOver handover])
        (\after -> printed . handoverTold launcher run handover.reason after)
  where
    drained =
        [ SelfResumed DrainFinished
        | Relay.draining (keptEvents run)
        , Relay.Drained <- [drain]
        ]

-- | What a handover prints: the files it registered, its own line and what to run next.
handoverTold ::
    Maybe Text -> Loaded -> Event.HandoverReason -> RunState -> [Written] -> Text
handoverTold launcher run reason after written =
    foldMap (uncurry (artifactLine run.state.run)) (artifactsWritten written)
        <> foldMap
            (\w -> "handover " <> numberedText run.state.run w.envelope.seq <> "\n")
            [w | w <- written, HandedOver _ <- [w.envelope.event]]
        <> handedOverAdvice after.run after.start ending' reason
  where
    ending' =
        relayEnding
            launcher
            after
            (worktreeOf run.state.start run.logged)
            (keptEvents run <> map (.envelope.event) written)

{- | A handover's output, and the parent it tells the run's agent is gone:
only a tasked child's parent counts its agent at work, and no child's
handover starts a successor, so its parent resumes it whatever the reason.
-}
goneAlong ::
    Loaded ->
    Event.HandoverReason ->
    (Appending, Either Failure Output) ->
    (Appending, Either Failure (Text, Maybe GoneUp))
goneAlong run reason (new, result) =
    (new, (\out -> (out.text, goneUpOf =<< handoverSeq)) <$> result)
  where
    handoverSeq = listToMaybe [e.seq | e <- new.events, HandedOver _ <- [e.event]]
    goneUpOf at = case run.state.start.principal of
        ByRole parent _ _ -> case parent.link of
            InFan (Tasked _) -> Just (GoneUp parent.run run.state.run at reason)
            InFan Untasked -> Nothing
            Direct -> Nothing
        ByUser _ -> Nothing
        ByCaller _ -> Nothing

-- | A tasked child's handover on its way up: its parent, the child, its handover's line and reason.
data GoneUp = GoneUp
    { parent :: RunId
    , child :: RunId
    , at :: Natural
    , reason :: Event.HandoverReason
    }

{- | The child's agent gone, appended to its parent's log under the parent's
lock by an id hashed from the child's run and its handover's line: the same
handover is appended once. A refusal or an outage does not fail the
handover; the child prints the lead's fix, as nothing in the parent would
notice the agent gone.
-}
goneUp :: (Shell es) => GoneUp -> Eff es Text
goneUp up =
    try (onLog append up.parent) <&> \case
        Right (Right ()) -> handback
        Right (Left failure) -> handback <> told (failure.what <> " - " <> failure.why)
        Left (e :: IOException) -> handback <> told (tshow e)
  where
    handback =
        "hand back these lines as written: your parent resumes the task with a fresh agent\n"
            <> Handback.handoverHandback up.child up.reason
    source = Hook.goneSource up.child up.at
    append stamp run
        | loggedAlready run.logged [source] = ([], Right ())
        | otherwise = case record stamp run [source] (Right (Plan [gone] mempty)) of
            -- The child tells its refusal; the parent's log does not keep it.
            (_, Left failure) -> ([], Left failure)
            (written, Right _) -> (written, Right ())
    gone = OfWorkgraph (Gone up.child (Event.HandoverBy up.reason))
    told why =
        "parent: "
            <> why
            <> "\nfix: hand back the lines above, with this line for your lead to run: "
            <> recordGone up.child
            <> "\n"

{- | The index a context handover shows before it is taken: the packet's
tiers over the log with the handover's own events written, from what was
read before the lock, so it is what the successor loads. A file registered
again prints the bytes just read.
-}
reviewIndex :: Beside -> [Text] -> [ByteString] -> [Written] -> Loaded -> Text
reviewIndex beside rows bytesRead written after =
    Text.unlines . Resume.tieredIndex $
        packetInput
            (Beside beside.notesDirs (beside.blobs <> blobsByKey bytesRead))
            (rows <> map (Log.dumpedRow . (.envelope)) written)
            after.state
            after.logged

{- | A context handover refused until its caller saw the index its successor
loads, shown above the fix: exit 2. The fix is its own command line, with
@--reviewed@. The first line says the run is not handed over yet: the index
holds a @handover <ref>@ line, which a lead that read no further took for
the handover itself.
-}
unreviewed :: Text -> Text -> Failure
unreviewed index fix =
    Showing
        { exit = BadInput
        , what =
            "not handed over yet: review the index below, which your successor loads, then run the fix line, with --reviewed"
        , why =
            "promote what it must read and demote what went stale, with state retier <seq> --tier <tier>, then hand over"
        , shown = index
        , fixes = pure fix
        }

{- | What a handover says to run next. A context handover whose launcher
starts the successor ends with the launch line @state next@ prints, so the
lead runs it with no second call: a lead under @-p@ skipped that call (live
run 11). Without a launcher it ends with 'nextLine', not a @resume with:@
line: that misled a predecessor into taking its own run over. A user's handover
leaves the session leading, so it names the init a fresh agent runs.
-}
handedOverAdvice ::
    RunId -> Start -> Relay.Ending -> Event.HandoverReason -> Text
handedOverAdvice run start ending' = \case
    Event.Context -> case ending' of
        Relay.Launches _ -> deliver Map.empty start (Advice.handedOn ending') <> "\n"
        Relay.UserResumes _ -> nextLine
        Relay.EndsByHand -> nextLine
    Event.User -> resumeLine
    Event.Crash -> resumeLine
  where
    resumeLine = "resume with: " <> resumeInit run <> "\n"

{- | A context handover refused while agents are at work, in handover mode or,
for a lead that paces its own drain, at any size: exit 2. The lead spawns
only what 'Relay.drainRule' says and hands over once they hand back, or
releases each agent that ended without a hand-back: a worker's no hook
recorded, a child's. A lead that paces its drain is told not to release a
live one: its result would be lost.
-}
drainsWhileAtWork ::
    Relay.DrainPace -> RunState -> NonEmpty Relay.AtWork -> Failure
drainsWhileAtWork pace state agents =
    stillAtWork
        "a fresh session would lose them, so the run drains first"
        ( opening
            <> Relay.drainRule pace
            <> "; rerun state handover once these agents hand back: "
            <> agentsNamed agents
            <> releasing
        )
        (foldMap released agents)
  where
    (opening, releasing) = case pace of
        Relay.HoldsNewWork -> ("you are in handover mode: ", "")
        Relay.LeadPaces ->
            ( ""
            , ". Run a line below only for one that ended with no hand-back, never for one still at work"
            )
    released = \case
        Relay.WorkerAtWork worker ->
            [ failedHandback
                (strictness state.start)
                (failedPipe (Advice.workerHandback worker))
            ]
        Relay.ChildLeadAtWork task ->
            [ recordGone child.child.run
            | Just child <- [Work.runningOn Task.kind task (Fold.taskFan state task)]
            ]

{- | A context handover refused before the context guard's warning, while
agents are at work: exit 2. Nothing drains yet, so the lead leads on. Not
for a lead that paces its own drain: it may hand over at any size.
-}
leadsWhileAtWork :: NonEmpty Relay.AtWork -> Failure
leadsWhileAtWork agents =
    stillAtWork
        "a fresh session would lose them, and the context is under its handover limit"
        ( "hand over only at the context guard's warning; keep leading. At work: "
            <> agentsNamed agents
        )
        []

-- | A context handover refused while agents are at work, why so, the @state next@ its fix runs first, then these.
stillAtWork :: Text -> Text -> [Text] -> Failure
stillAtWork why prose more =
    Showing
        { exit = BadInput
        , what = "agents are at work"
        , why = why
        , shown = ""
        , fixes = ("state next" `commented` prose) :| more
        }

agentsNamed :: NonEmpty Relay.AtWork -> Text
agentsNamed = Text.intercalate ", " . map Advice.atWorkName . toList

{- | @state chief launched@: the launch logged to the run this session leads
as chief, found in the store and not by the directory. Chief launches another
session, never its own. A session is launched once: the same launch again logs
nothing, other facts for its session are refused. The start of the roadmap item
it builds is logged with it, both or none.
-}
chiefLaunched ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    AgentLaunch -> Maybe Building -> Eff es (Either Failure Text)
chiefLaunched launch building =
    onChiefLog launched
  where
    launched stamp run chief
        | stamp.session == Just launch.session =
            ([], Left (launchedItself launch building))
        | otherwise =
            case find ((== launch.session) . (.session)) (launches kept) of
                Just known
                    | known == launch
                    , ChiefStart.buildingOf launch.session kept == building ->
                        ([], Right (saidIn chief))
                    | otherwise -> ([], Left (launchedOtherwise chief launch.session))
                Nothing -> (saidIn chief <$) <$> loggedAll stamp run (map (Cli,) events)
      where
        kept = keptEvents run
    events =
        OfEngine (Launched launch)
            : map (ChiefStart.buildingEvent launch.session) (toList building)
    saidIn chief =
        "launch of session "
            <> sessionText launch.session
            <> " is in run "
            <> runIdText chief
            <> "\n"

{- | @state chief revived@: the item of the run's lost session, told as revived.
So is the item the revive was for, such as its PR's. Called once the new session
runs, so a start that fails consumes nothing.
-}
chiefRevived ::
    (Shell es) => RunId -> SessionId -> Maybe Handle -> Eff es (Either Failure Text)
chiefRevived run session handle = runErrorNoCallStack $ do
    _ <- orStop =<< chiefHere
    root <- orStop =<< lineageOf run
    item <- traverse (orStop <=< itemOfRun reviveForm run) handle
    ""
        <$ noteActed
            (ChiefEvent.Revived run session)
            (nubOrd (Inbox.revivedKeys session root <> toList item))

{- | On the log of the run this session leads as chief, found without the lock
and decided again under it.
-}
onChiefLog ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    (Stamp -> Loaded -> RunId -> ([Envelope], Either Failure a)) ->
    Eff es (Either Failure a)
onChiefLog act = stateSession >>= (`onChiefLogOf` act)

-- | 'onChiefLog' for this session, which its lines are stamped with.
onChiefLogOf ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    Maybe SessionId ->
    (Stamp -> Loaded -> RunId -> ([Envelope], Either Failure a)) ->
    Eff es (Either Failure a)
onChiefLogOf session act = chiefRunOf session >>= either (pure . Left) (onLog leading)
  where
    leading (Stamp ts head' _) run =
        let stamp = Stamp ts head' session
         in either (([],) . Left) (act stamp run) (stillChief stamp run)

-- | The event for the run's log, or why the run refuses it.
loggedOnRun :: Stamp -> Loaded -> Event -> ([Envelope], Either Failure ())
loggedOnRun = loggedAs Cli

-- | 'loggedOnRun', from this source.
loggedAs ::
    Source -> Stamp -> Loaded -> Event -> ([Envelope], Either Failure ())
loggedAs source stamp run event = Monad.void <$> loggedAll stamp run [(source, event)]

-- | These events for the run's log, each as written with the run they leave, or why the run refuses them.
loggedAll ::
    Stamp ->
    Loaded ->
    [(Source, Event)] ->
    ([Envelope], Either Failure ([Written], Loaded))
loggedAll stamp run = loggedOr (explainIn run.g run.state) stamp run

-- | 'loggedAll', a refusal told by this.
loggedOr ::
    (State.Refusal -> Failure) ->
    Stamp ->
    Loaded ->
    [(Source, Event)] ->
    ([Envelope], Either Failure ([Written], Loaded))
loggedOr inWords stamp run events = case commit stamp run events of
    Left refusal -> ([], Left (inWords refusal))
    Right (written, after) -> (map (.envelope) written, Right (written, after))

{- | @state chief merge@: merge the PR at the head this call read, if it reads
as approved then ('ChiefMerge.verdict') and the roadmap does not hold it. A run
of the user's handed it over, or an item of chief's roadmap where no run holds
it. A change since the approval is written to a file first, for chief to judge.
-}
chiefMerge ::
    (Shell es) => PrAddress -> Maybe Judged -> Eff es (Either Failure Text)
chiefMerge pr judged = runErrorNoCallStack $ do
    runs <- orStop =<< foldedRuns Nothing
    let held =
            find ((== prKey url) . prKey . (.url) . snd)
                . Waiting.usersPrs
                . membersOf
                $ runs
    case held of
        Just (root, byRun) ->
            let handed = HandedPr (ByRun root) byRun.url
             in case byRun.claim of
                    PrMerged -> mergeBy ChiefMerge.verdictOnceLogged runs handed
                    PrReady -> mergeBy (ChiefMerge.verdict judged) runs handed
                    PrWorking -> throwError (notHandedOver url)
                    PrSetAside -> throwError (notHandedOver url)
        Nothing -> mergeBy (ChiefMerge.verdict judged) runs =<< handedOverByItem pr runs
  where
    url = Artifact.prUrl pr
    mergeBy verdict runs handed = do
        now' <- handedPullNow url runs handed
        case verdict (foundIn now') of
            ChiefMerge.Refuse why -> throwError . mergeRefused url . mergeRefusedText $ why
            ChiefMerge.AlreadyMerged head' -> pure (mergedLine url head')
            ChiefMerge.MayMerge mergeable -> do
                -- Without the lock: a log that cannot be written stops no merge.
                (_, chief) <-
                    orStop (replayed (NonEmpty.head runs.chiefLog).run runs.chiefLog)
                let item = Roadmap.itemOfPr pr chief.roadmap
                for_ item $
                    notHeldByRoadmap pr (membersOf runs) mergeable.commits.head chief.roadmap
                change <-
                    orStop
                        . Bifunctor.first (mergeFailed url . ("its change could not be read: " <>))
                        =<< changeSince pr.repo (membersOf runs) now'.mainHeads mergeable.commits
                changeJudged pr judged mergeable change
                -- The keys as the watch showed them: once merged, GitHub tells another state.
                mergeNow
                    url
                    runs
                    handed
                    mergeable
                    (mergeRecord mergeable.commits.approved item (State.autonomousNow chief))
                    (itemsShowing handed (foundIn now'))

-- | A PR that waits for chief's merge, and what handed it over.
data HandedPr = HandedPr {by :: HandedBy, url :: Artifact.Url}

data HandedBy
    = ByRun Lineage
    | -- | A live item of chief's roadmap, of a PR that no run holds.
      ByItem

-- | The watch's items of the PR. The roadmap's own events settle those of an item.
itemsShowing :: HandedPr -> Found -> [ItemKey]
itemsShowing handed found = case handed.by of
    ByRun root -> Inbox.pullKeys (PullRead root handed.url found)
    ByItem -> []

{- | The PR as its live item on chief's roadmap hands it over. Refused when any
run holds it, whoever started that one, has its branch open as an epic, or may
hold it unread, while a run of the item goes on that a session may lead which is
not proven dead, and while the item is parked, by chief or by what its log tells.
Merged already, no park of its deploy matters.
-}
handedOverByItem ::
    (Error Failure :> es, Shell es) => PrAddress -> Runs -> Eff es HandedPr
handedOverByItem pr runs = do
    item <-
        maybe (throwError (notHandedOver url)) pure $
            Monad.guard (null (Reads.holdersOf members url))
                *> Roadmap.itemOfPr pr runs.roadmap
    for_ (ChiefStart.mayHold pr roots) $ \(root, child) ->
        throwError . mergeRefused url $ maybeHeldText root child
    unread <- unreadHolders pr runs
    for_ unread $ \run ->
        throwError
            . mergeRefusedWith
                ( ("state dump " <> runIdText run)
                    `commented` "it has the event that does not read: upgrade state"
                )
                url
            $ "run " <> runIdText run <> ", which may have it, does not read"
    started <- startSessions runs.roadmap
    for_ (stoppedBeforeMerge (Roadmap.endedStarts started) item) $ \stopped ->
        throwError . mergeRefusedWith (Roadmap.retryText item stopped) url $
            "its roadmap item "
                <> Roadmap.itemIdText item
                <> " is parked ("
                <> Roadmap.stoppedText stopped
                <> ")"
    goingOn <- itemRunsGoingOn runs item
    for_ goingOn $ \ongoing ->
        throwError
            . mergeRefusedWith
                ( ("chief merge " <> Artifact.urlText url)
                    `commented` ( "once run "
                                    <> runIdText ongoing.run
                                    <> " is over or session "
                                    <> sessionText ongoing.leader
                                    <> " has ended"
                                )
                )
                url
            $ "run "
                <> runIdText ongoing.run
                <> " of its roadmap item "
                <> Roadmap.itemIdText item
                <> " goes on, and session "
                <> sessionText ongoing.leader
                <> " leads it and "
                <> ongoing.how
    shown <-
        orStop
            . Bifunctor.first (mergeFailed url . ("GitHub did not tell its branch: " <>))
            =<< gitHubTells (ChiefStart.prQuery pr) ChiefStart.parsePullRequest
    for_ shown $ \pull ->
        for_ (ChiefStart.epicOpenOn pr.repo pull.head roots) $ \run ->
            throwError . mergeRefused url $
                "run "
                    <> runIdText run
                    <> " is not over and has its branch "
                    <> Artifact.branchText pull.head
                    <> " open as an epic"
    pure (HandedPr ByItem url)
  where
    url = Artifact.prUrl pr
    members = membersOf runs
    roots = [root | Read root <- members]
    stoppedBeforeMerge ended item =
        [ stopped
        | Roadmap.Unmerged _ <- [Roadmap.progressOf runs.roadmap item]
        , Just (Roadmap.Parked stopped) <- [Roadmap.standing ended runs.roadmap item]
        ]

{- | Each root run that does not read and may have the PR: it names the PR, or a
session that led it is not proven dead.
-}
unreadHolders :: (Sessions :> es) => PrAddress -> Runs -> Eff es [RunId]
unreadHolders pr runs =
    map (.run) <$> Monad.filterM mayHave (unreadRootsOf runs)
  where
    mayHave root =
        (Reads.namesPr pr root ||) . any (/= Dead) <$> traverse sessionState root.leads

-- | A run that goes on, a session that may lead it, and how that one stands.
data GoingOn = GoingOn {run :: RunId, leader :: SessionId, how :: Text}

{- | The runs that the sessions of this item's starts opened, still going on, each
with every session that may lead it and is not proven dead. One may be about to
log the item's PR. Known gap: a run opened after a @/clear@, by a session that no
start names, is not found here.
-}
itemRunsGoingOn ::
    (Sessions :> es) => Runs -> Roadmap.ItemId -> Eff es [GoingOn]
itemRunsGoingOn runs item =
    catMaybes
        <$> traverse
            (\(run, leader) -> fmap (GoingOn run leader) . unlessDead <$> sessionState leader)
            goingOn
  where
    goingOn =
        [ (root.state.run, leader)
        | session <- itemSessions runs.roadmap item
        , Read root <- membersOf runs
        , (NonEmpty.head root.logged).session == Just session
        , not (State.over root.state)
        , leader <- maybe [session] toList (nonEmpty (DeadRuns.leadSessions root.logged))
        ]
    unlessDead = \case
        Dead -> Nothing
        Idle -> Just "is idle"
        AtWork _ -> Just "is at work"
        CannotTell why -> Just ("may be at work: " <> why)

-- | That this child run of this root run may have a PR.
maybeHeldText :: RunId -> RunId -> Text
maybeHeldText root child =
    "run "
        <> runIdText root
        <> " is not over, and its child run "
        <> runIdText child
        <> ", which may have it, does not read"

notHandedOver :: Artifact.Url -> Failure
notHandedOver url = mergeRefused url "no run holds it handed over"

-- | Why the merge is right: the head approved, the PR's item if it has one, and the mode's line if it is on.
mergeRecord ::
    Artifact.Sha -> Maybe Roadmap.ItemId -> Maybe Natural -> ChiefEvent.MergeRecord
mergeRecord approved item mode =
    ChiefEvent.MergeRecord
        { approved
        , mergedAs = maybe ChiefEvent.OutsideRoadmap ChiefEvent.AsItem item
        , mode = maybe ChiefEvent.WithUser ChiefEvent.Autonomous mode
        }

{- | A PR of this item that the roadmap holds at this head ends the merge, and so
does one it cannot tell of.
-}
notHeldByRoadmap ::
    (Error Failure :> es, Shell es) =>
    PrAddress ->
    [Member] ->
    Artifact.Sha ->
    Roadmap.Roadmap ->
    Roadmap.ItemId ->
    Eff es ()
notHeldByRoadmap pr members head' roadmap item = do
    held <-
        orStop
            . Bifunctor.first
                (mergeFailed url . ("what its branch holds could not be read: " <>))
            =<< MergeGuard.mergeGuard (branchHoldsIn pr.repo members head') roadmap item
    for_ held $ throwError . mergeHeld url (Roadmap.finalHeads roadmap item)
  where
    url = Artifact.prUrl pr

-- | 'MergeGuard.branchHolds', the branch's head first, in a worktree of the repository that still stands.
branchHoldsIn ::
    (Git :> es, RoFileSystem :> es) =>
    Repo ->
    [Member] ->
    Artifact.Sha ->
    Artifact.Sha ->
    Eff es (Either Text Roadmap.Holds)
branchHoldsIn repo members head' lower = runExceptT $ do
    top <- ExceptT (standingWorktree repo members)
    ExceptT (gitIn top (MergeGuard.branchHolds head' lower))

{- | Chief's judgement of the change since the approval, noted if there is one: a
change it did not judge ends the merge.
-}
changeJudged ::
    (Error Failure :> es, Shell es) =>
    PrAddress -> Maybe Judged -> Mergeable -> Maybe Change -> Eff es ()
changeJudged pr judged mergeable change = case ChiefMerge.going judged change of
    ChiefMerge.MergeNow -> pure ()
    ChiefMerge.NoteThenMerge why -> orStop =<< noteJudged pr mergeable.commits why
    ChiefMerge.AskJudged unjudged -> throwError =<< askJudged pr mergeable unjudged

{- | The merge at the head that was read, then what a new read of the PR tells of
it. One that landed is logged in chief's run, with the items its approval showed.
-}
mergeNow ::
    (Error Failure :> es, Shell es) =>
    Artifact.Url ->
    Runs ->
    HandedPr ->
    Mergeable ->
    ChiefEvent.MergeRecord ->
    [ItemKey] ->
    Eff es Text
mergeNow url runs handed mergeable why approved = do
    gh <- Gh.prMerge handed.url head'
    after' <- handedPullNow url runs handed
    case ChiefMerge.landed head' (foundIn after') of
        ChiefMerge.Landed ->
            (wordsText mergeable.words <> mergedLine url head')
                <$ noteActed (ChiefEvent.Merged url head' (ChiefEvent.Recorded why)) approved
        ChiefMerge.LandedOther other ->
            throwError . mergeFailed url $
                "it merged at another head, " <> Artifact.shaText other
        ChiefMerge.NotLanded state ->
            throwError . mergeRefused url $
                mergeRefusedText (ChiefMerge.NotApproved state)
                    <> " now (gh said: "
                    <> gh
                    <> ")"
        ChiefMerge.Unexplained -> throwError (mergeUnexplained url gh)
  where
    head' = mergeable.commits.head

-- | Where the PR handed over stands on GitHub now, or the failure that it did not tell.
handedPullNow ::
    (Error Failure :> es, Shell es) =>
    Artifact.Url -> Runs -> HandedPr -> Eff es (Reads.Replied Found)
handedPullNow url runs handed =
    orStop
        . Bifunctor.first (mergeFailed url . ("GitHub did not tell where it stands: " <>))
        =<< readPull runs handed

foundIn :: Reads.Replied Found -> Found
foundIn = fromMaybe NotFound . listToMaybe . (.pulls)

mergedLine :: Artifact.Url -> Artifact.Sha -> Text
mergedLine url head' = "merged " <> Artifact.urlText url <> " " <> Artifact.shaText head' <> "\n"

-- | The value, or the failure ends the steps it is in.
orStop :: (Error e :> es, Show e) => Either e a -> Eff es a
orStop = either throwError pure

-- | What changed since the approval beyond main taken in, whole and per file.
data Change = Change {patch :: Text, stat :: Text}

{- | Nothing: no change. Or why it cannot be told. It is read in a worktree of
the repository that still stands, wherever this is called.
-}
changeSince ::
    (Git :> es, RoFileSystem :> es) =>
    Repo ->
    [Member] ->
    [(Repo, Artifact.Sha)] ->
    Commits ->
    Eff es (Either Text (Maybe Change))
changeSince repo members mains commits
    | commits.approved == commits.head = pure (Right Nothing)
    | otherwise = case mains of
        [(_, main')] -> runExceptT $ do
            top <- ExceptT (standingWorktree repo members)
            ExceptT . FileSystem.inDirectory (absPathText top) . runErrorNoCallStack $
                readIn main'
        _ -> pure (Left "its default branch's head is unknown")
  where
    readIn main' = do
        for_ [commits.approved, commits.head, main'] $ \sha ->
            git (Git.fetchCommit sha Git.ShaOnOrigin)
        merged <-
            git (Git.mergeTree (Git.Reapply commits.approved commits.head main'))
        headTree <- git (Git.treeOf commits.head)
        for (ChiefMerge.changedFrom merged headTree) $ \tree ->
            let diff shape =
                    ChiefMerge.underConflicts merged
                        <$> git (Git.treeDiff shape tree commits.head)
             in Change <$> diff Git.Patch <*> diff Git.Stat
    git call = call >>= orStop

-- | The first worktree of the repository that still stands, or that none does.
standingWorktree ::
    (Git :> es, RoFileSystem :> es) =>
    Repo -> [Member] -> Eff es (Either Text AbsPath)
standingWorktree repo = standing . ChiefMerge.worktreesOf repo
  where
    standing [] =
        pure (Left ("no worktree of " <> Artifact.repoText repo <> " stands here"))
    standing (path : more) = do
        let top = absPathText path
        there <- FileSystem.exists top
        origin <-
            if there then FileSystem.inDirectory top originRepoHere else pure Nothing
        if fmap Artifact.repoKey origin == Just (Artifact.repoKey repo)
            then pure (Right path)
            else standing more

{- | The change in a file of chief's notes dir, and the call that merges once it
is judged: @chief@'s, as @state@ alone cannot ask whether a session is idle.
-}
askJudged ::
    (Shell es) => PrAddress -> Mergeable -> Change -> Eff es Failure
askJudged pr mergeable change =
    onChiefLog (\_ run _ -> ([], Right run.state.start.notes))
        >>= either pure written
  where
    url = Artifact.urlText (Artifact.prUrl pr)
    written notes = do
        let file = notes </> ChiefMerge.changeFile pr mergeable.commits
        FileSystem.createDirectory notes
        -- Atomic: its temp file, which only the owner can read, becomes this one.
        FileSystem.writeTextAtomic file change.patch
        pure (unjudged file)
    unjudged file =
        Showing
            { exit = BadInput
            , what = url
            , why = "its head changed since the approval, so nothing was merged"
            , shown =
                Text.unlines
                    [ "change: " <> Text.pack file
                    , "size: " <> tshow (BS.length (encodeUtf8 change.patch)) <> " bytes"
                    ]
                    <> change.stat
                    <> wordsText mergeable.words
            , fixes =
                pure
                    ( Text.unwords
                        [ "chief merge"
                        , url
                        , "--judged"
                        , Artifact.shaText mergeable.commits.head
                        , Commands.slot Commands.WhySlot
                        ]
                        `commented` "once you read the whole change"
                    )
            }

-- | That chief judged the change, on its run's log: once, however often it is said.
noteJudged ::
    (Shell es) => PrAddress -> Commits -> NonBlank -> Eff es (Either Failure ())
noteJudged pr commits why = onChiefLog $ \stamp run _ ->
    if note `elem` [(topic, text) | OfNote (Noted topic text _ _) <- keptEvents run]
        then ([], Right ())
        else
            loggedOnRun
                stamp
                run
                (OfNote (uncurry Noted note mempty Useful))
  where
    note = ("chief-merge", ChiefMerge.judgedNote pr commits why)

-- | What the approver wrote at the approval or later, each line quoted.
wordsText :: [Pull.Said] -> Text
wordsText = foldMap $ \said ->
    "the approver wrote at "
        <> tshow (Pull.lastTouched said)
        <> ":\n"
        <> Text.unlines (map ("> " <>) (foldMap Text.lines said.texts))

mergeRefusedText :: ChiefMerge.Refused -> Text
mergeRefusedText = \case
    ChiefMerge.NotShown -> "GitHub does not show it to this account"
    ChiefMerge.NotApproved state -> "it reads as " <> pullStateText state <> ", not as approved"
    ChiefMerge.OnlyLogged state ->
        "a run logged it as merged, but on GitHub it is " <> pullStateText state
    ChiefMerge.JudgedOther head' ->
        "its head is " <> Artifact.shaText head' <> " now, not the one judged"

-- | Nothing was merged, and the same call again would say the same.
mergeRefused :: Artifact.Url -> Text -> Failure
mergeRefused =
    mergeRefusedWith
        ("chief watch" `commented` "it prints a PR that can be merged as approved")

-- | The roadmap holds the PR for this, given the final heads its branch must hold.
mergeHeld ::
    Artifact.Url -> Map Roadmap.ItemId Artifact.Sha -> Roadmap.HeldWhy -> Failure
mergeHeld url heads why =
    maybe mergeRefused mergeRefusedWith (Roadmap.heldFix heads why) url $
        Roadmap.heldWhyText heads why

-- | Nothing was merged, and this is the way on.
mergeRefusedWith :: Text -> Artifact.Url -> Text -> Failure
mergeRefusedWith fix url why =
    Failure
        BadInput
        (Artifact.urlText url)
        (why <> ", so nothing was merged")
        (pure fix)

-- | Nobody can tell that the PR is merged at the head asked for.
mergeFailed :: Artifact.Url -> Text -> Failure
mergeFailed = mergeOutage "safe to run again: it reads where the PR stands first"

-- | Nothing read tells why gh did not merge it: worth one more try, never a loop.
mergeUnexplained :: Artifact.Url -> Text -> Failure
mergeUnexplained url gh =
    mergeOutage
        "try once more. If it is not merged then either, show the user"
        url
        ("it is not merged. gh said: " <> gh)

mergeOutage :: Text -> Artifact.Url -> Text -> Failure
mergeOutage advice url why =
    Failure
        Outage
        (Artifact.urlText url)
        why
        (pure (("chief merge " <> Artifact.urlText url) `commented` advice))

{- | @state chief watch@: wait until something is open for chief to act on
('Inbox.openAt'), and print it. Each tick reads the store and the sessions, and
makes at most one call to GitHub after it, so a slow GitHub delays no question
by more than one call. What that call told of an item's PR is logged at once, so
the next tick wakes chief for it. Only a store that fails, or a session that is
chief no more, ends it with nothing to print.
-}
chiefWatch ::
    ( Clock :> es
    , Console :> es
    , Environment :> es
    , Error OpenRefusal :> es
    , Gh :> es
    , Git :> es
    , Log :> es
    , RoFileSystem :> es
    , Sessions :> es
    ) =>
    Eff es Told
chiefWatch = ticking Nothing Nothing Reads.freshPaces
  where
    ticking before blind known =
        outageAware (refusalAware (Right <$> tick before blind known)) >>= \case
            -- Exit 2 says that this session is not chief, so a store or a disk that fails exits 1.
            Left failure ->
                pure (Unwatched (failureText "chief" failure <> "watch: error\n"))
            Right (Left ended) -> pure ended
            Right (Right (runs, blind', known')) ->
                Clock.sleep 10 *> ticking (Just runs) blind' known'
    notChiefNow failure = Woken (failureText "chief" failure <> "watch: not chief\n")
    -- What ends the watch, or what the next tick starts from.
    tick before blind known =
        foldedRuns before >>= \case
            Left failure -> pure (Left (notChiefNow failure))
            Right runs -> do
                listing <- liveSessions
                at <- Clock.now
                judged <- itemsJudged runs known
                let sessions = sessionsTold at blind listing
                    prs = Waiting.readyPrs (membersOf runs)
                    sighted = judged runs.roadmap
                found <- openNow at runs sessions prs sighted known
                case nonEmpty found of
                    Nothing ->
                        Bifunctor.bimap notChiefNow (runs,blindSince sessions,)
                            <$> gitHubAsked at runs prs (Map.toList sighted.toRead) known
                    -- Logged first: it settles no item, so one killed before the print shows it again.
                    Just showings ->
                        Left
                            <$> ( logShown showings
                                    >>= either (pure . notChiefNow) (const (wakeFor (toList showings)))
                                )
    wakeFor showings = do
        plans <- traverse planNow (Inbox.plansIn showings)
        pure (Said (InboxText.wake (catMaybes plans) showings))
    sessionsTold at blind = \case
        LiveSessions.Whole live -> Inbox.AllTold live
        LiveSessions.Partial why told -> Inbox.NotAllTold (fromMaybe at blind) why told
    blindSince = \case
        Inbox.AllTold _ -> Nothing
        Inbox.NotAllTold since _ _ -> Just since
    logShown showings =
        onChiefInbox . ItemsShown $
            sconcat (fmap (fmap (Inbox.shownAs . snd) . (.items)) showings)

-- | What a watch knows between two calls of the PRs, and of what the items' branches hold.
type GitHubKnown = Paces RoadmapWatch.HeadPair Roadmap.Holds

{- | What is open for chief now, by the runs, the sessions, GitHub's last good
replies and what those come to on the roadmap.
-}
openNow ::
    (Environment :> es, Log :> es, RoFileSystem :> es, Sessions :> es) =>
    UTCTime ->
    Runs ->
    Inbox.Sessions ->
    [(Lineage, HeldPr)] ->
    RoadmapWatch.Sightings ->
    GitHubKnown ->
    Eff es [Inbox.Showing]
openNow at runs listing prs sighted known = do
    named <- approverNamed
    let (latest, before) = Reads.nowAndBefore named prs (Reads.ofRuns known)
    atWork <- ownersAtWork runs latest.pulls
    roadmap <- roadmapNow at named runs sighted.settled known
    let gitHub told =
            Inbox.GitHub
                { approver = told.approver
                , redMains = told.redMains
                , pulls = map (settledBy atWork) told.pulls
                , failing =
                    Reads.failingSince
                        prs
                        (RoadmapWatch.openPrs runs.roadmap)
                        (Map.keys sighted.toRead)
                        known
                }
        facts =
            Inbox.Facts
                { chief = runs.chief
                , chiefRun = (NonEmpty.head runs.chiefLog).run
                , launched = startedBy (map (.launch) runs.launched)
                , launchedHere = startedBy (launchesIn (toList runs.chiefLog))
                , members = membersOf runs
                , unreadRoots = unreadRootsOf runs
                , listing
                , github = gitHub latest
                , roadmap
                }
    pure . Inbox.openAt at runs.chief (keptOf runs.chiefLog) $
        Inbox.itemsToldTwice at facts (gitHub before)
  where
    -- By the rule that lets chief answer on proof, and revive unasked.
    startedBy launches' =
        Set.fromList
            [ root.state.run
            | Read root <- membersOf runs
            , isRight (ProvenAnswer.launchedBy launches' ownOf root)
            ]
    ownOf session = Map.findWithDefault Caller.NoOwnRun session owns
    owns = Map.fromList [(agent.launch.session, agent.own) | agent <- runs.launched]

{- | What the roadmap of chief's run needs now, by its log, the items whose
PR it is up to date on ('settled') and GitHub's last good replies.
-}
roadmapNow ::
    (Log :> es, Sessions :> es) =>
    UTCTime ->
    Approver ->
    Runs ->
    Set Roadmap.ItemId ->
    GitHubKnown ->
    Eff es Inbox.RoadmapNow
roadmapNow at named runs settled known = do
    started <- startSessions runs.roadmap
    let ended = Roadmap.endedStarts started
        next = Roadmap.nextStepOf runs.roadmap started
        lastChanged item = (.ts) <$> Inbox.lastRoadmapEvent item (toList runs.chiefLog)
        (latest, before) = itemsTold named runs.roadmap known
        asked =
            Reads.askedSince (RoadmapWatch.openPrs runs.roadmap) (Reads.ofItems known)
    pure
        Inbox.RoadmapNow
            { wakes =
                map
                    (\woken -> (woken, next woken.item))
                    ( RoadmapWatch.wakesOf
                        at
                        lastChanged
                        (Reads.ancestryTold known)
                        (Map.restrictKeys asked settled)
                        (Roadmap.runEnds started)
                        ended
                        runs.roadmap
                    )
            , prs =
                Map.fromList
                    [(item.id, pr) | item <- Roadmap.items runs.roadmap, Just pr <- [item.pr]]
            , unshown = filter (`elem` notShown before) (notShown latest)
            }
  where
    notShown told = [pr.url | ((_, pr), Nothing) <- told.pulls]

-- | What GitHub's last replies, and those before them, tell of the PRs of the items not merged yet.
itemsTold ::
    Approver ->
    Roadmap.Roadmap ->
    Paces pair answer ->
    ( Reads.Replied ((Roadmap.ItemId, RoadmapWatch.ItemPr), Maybe Reads.Stands)
    , Reads.Replied ((Roadmap.ItemId, RoadmapWatch.ItemPr), Maybe Reads.Stands)
    )
itemsTold named roadmap paces =
    Reads.nowAndBefore named (RoadmapWatch.openPrs roadmap) (Reads.ofItems paces)

{- | The one call that is due, if any, and what it told. What it told of the
items' PRs is logged, unless this session is not chief any more.
-}
gitHubAsked ::
    ( Clock :> es
    , Console :> es
    , Environment :> es
    , Gh :> es
    , Git :> es
    , Log :> es
    , RoFileSystem :> es
    , Sessions :> es
    ) =>
    UTCTime ->
    Runs ->
    [(Lineage, HeldPr)] ->
    [(RoadmapWatch.HeadPair, PrAddress)] ->
    GitHubKnown ->
    Eff es (Either Failure GitHubKnown)
gitHubAsked at runs prs unread known =
    case Reads.tickCall at prs items unread known of
        Nothing -> pure (Right known)
        Just Reads.CheckLimit -> do
            limit <- Gh.rateLimit
            done <- Clock.now
            let spent = [told.resetsAt | Right told <- [limit], told.remaining == 0]
            pure (Right (Reads.limitToldBoth done (listToMaybe spent) known))
        Just (Reads.ReadPulls list key _ query) -> do
            told <- gitHubTells query.request (parserOf query.numbers list)
            done <- Clock.now
            let after' = Reads.listAnswered done list key (Reads.Heard at <$> told) known
            case list of
                Reads.OfRuns -> pure (Right after')
                Reads.OfItems -> sightingsLogged runs after'
        Just (Reads.ReadAncestry pair pr) -> ancestryRead runs known pair pr
  where
    items = RoadmapWatch.openPrs runs.roadmap
    parserOf numbers = \case
        Reads.OfRuns -> fmap (fmap Known) . parsePulls numbers
        Reads.OfItems -> parseItemPulls numbers

-- | Git's answer to this open question, or that it gave none, which is said on stderr too.
ancestryRead ::
    ( Clock :> es
    , Console :> es
    , Environment :> es
    , Git :> es
    , Log :> es
    , RoFileSystem :> es
    , Sessions :> es
    ) =>
    Runs ->
    GitHubKnown ->
    RoadmapWatch.HeadPair ->
    PrAddress ->
    Eff es (Either Failure GitHubKnown)
ancestryRead runs known pair pr =
    branchHoldsIn pr.repo (membersOf runs) pair.branch pair.lower >>= \case
        Right answer ->
            sightingsLogged runs (Reads.ancestryAnswered pair answer known)
        Left why -> do
            let said =
                    Artifact.urlText (Artifact.prUrl pr)
                        <> ": what its branch holds could not be read: "
                        <> why
            Console.err ("watch: " <> said <> "\n")
            done <- Clock.now
            pure (Right (Reads.ancestryFailed done pair said known))

{- | What two replies agree on of the items' PRs, logged where it changes the
roadmap: judged here first, so a tick with no news takes no lock, then once
more under it, on the roadmap as it is there.
-}
sightingsLogged ::
    ( Clock :> es
    , Environment :> es
    , Git :> es
    , Log :> es
    , RoFileSystem :> es
    , Sessions :> es
    ) =>
    Runs -> GitHubKnown -> Eff es (Either Failure GitHubKnown)
sightingsLogged runs known = do
    judged <- itemsJudged runs known
    let logged stamp run _ =
            Monad.void <$> loggedAll stamp run (map (Cli,) (changes run))
        changes run = map Event.Roadmap (judged run.state.roadmap).toLog
    (known <$)
        <$> if null (judged runs.roadmap).toLog then pure (Right ()) else onChiefLog logged

{- | What the last two replies on the items' PRs and git's answers come to on a
roadmap: the sightings to log, and the ancestry reads still to make.
-}
itemsJudged ::
    (Environment :> es, RoFileSystem :> es, Sessions :> es) =>
    Runs ->
    GitHubKnown ->
    Eff es (Roadmap.Roadmap -> RoadmapWatch.Sightings)
itemsJudged runs known = do
    named <- approverNamed
    let (latest, before) = itemsTold named runs.roadmap known
    atWork <- ownersAtWork runs latest.pulls
    let looks told =
            Map.fromList
                [ (item, RoadmapWatch.Look pr.address stands.head (seenAs state))
                | ((item, pr), Just stands) <- told.pulls
                , let state = stateBy atWork pr.url stands.gated
                ]
    pure $
        RoadmapWatch.sightings
            (EventRef (NonEmpty.head runs.chiefLog).run 0)
            (Reads.ancestryTold known)
            (RoadmapWatch.agreed (looks before) (looks latest))

{- | @state chief open@: what is open now ('Open.openRows'), the PRs those of
these repositories and of each run that handed one over. Read only. A part that
could not be read is a row, and the exit is then 1.
-}
chiefOpen :: (Shell es) => [Repo] -> Eff es (Either Failure Told)
chiefOpen named = runErrorNoCallStack $ do
    (session, _) <- orStop =<< chiefHere
    runs <- orStop =<< foldedRuns Nothing
    listing <- liveSessions
    pulls <-
        maybe
            (pure Open.NoRepo)
            openPulls
            (nonEmpty (Open.reposAsked named (membersOf runs)))
    at <- Clock.now
    pure . told $
        Open.openRows
            at
            session
            named
            (membersOf runs)
            (unreadRootsOf runs)
            listing
            pulls
  where
    told rows
        | null [() | Open.ErrorRow _ <- rows] = Said (shown rows)
        | otherwise = Partly Outage (shown rows) ""
    shown rows =
        Log.terminalLines (map OpenText.row rows)
            <> Text.unlines (map ("fix: " <>) (OpenText.fixes rows))

-- | @state chief acts@: what chief did ('actsDone'). Read only, and of its own log alone.
chiefDid :: (Environment :> es, Log :> es) => Eff es (Either Failure Text)
chiefDid = runErrorNoCallStack $ do
    run <- orStop =<< chiefRunHere
    logged <- orStop =<< wholeLog run
    pure . Log.terminalLines . map ActsText.row . actsDone $ keptOf logged

-- | What GitHub tells of the open PRs of these repositories.
openPulls :: (Gh :> es) => NonEmpty Repo -> Eff es Open.Pulls
openPulls repos =
    either Open.NoAnswer Open.Answered
        <$> gitHubTells (openPrsQuery repos) (parseOpenPrs repos)

-- | GitHub's answer to this query as it parses, or why there is none.
gitHubTells ::
    (Gh :> es) =>
    Gather.GraphQl ->
    (Aeson.Value -> Either String answer) ->
    Eff es (Either Text answer)
gitHubTells query parse =
    try (Gh.graphql query) <&> \answer ->
        Bifunctor.first Text.strip $
            Bifunctor.first (\(Gh.GhOutage why) -> why) answer
                >>= Bifunctor.first Text.pack . parse

-- | Every root run of the store, as read at this position, chief's own log, and each agent a fleet run launched.
data Runs = Runs
    { position :: Maybe Position
    , chief :: SessionId
    , chiefLog :: NonEmpty Envelope
    , roadmap :: Roadmap.Roadmap
    -- ^ As chief's log leaves it.
    , launched :: [ChiefStart.Launched]
    , roots :: [(RunId, Root)]
    }

-- | A root run as its log reads, or its rows when it does not.
data Root = ReadRoot Lineage | UnreadableRoot Reads.UnreadRoot

membersOf :: Runs -> [Member]
membersOf runs = map (member . snd) runs.roots
  where
    member = \case
        ReadRoot root -> Read root
        UnreadableRoot root -> Unread root.run

unreadRootsOf :: Runs -> [Reads.UnreadRoot]
unreadRootsOf runs = [root | (_, UnreadableRoot root) <- runs.roots]

{- | The runs, each root read again only when it moved since these: a store
that stands still has the same chief too. The position is read first, so an
event logged while they are read is seen by the next read. The launches come
before the members, so an agent whose run starts in between is in both, never
in neither.
-}
foldedRuns ::
    (Environment :> es, Log :> es) => Maybe Runs -> Eff es (Either Failure Runs)
foldedRuns before = do
    position <- Log.lastPosition
    case before of
        Just runs | runs.position == position -> pure (Right runs)
        _ -> readAnew position
  where
    readAnew position = runExceptT $ do
        chief <-
            ExceptT $ maybe (Left (notChief Caller.NoSession)) Right <$> stateSession
        chiefRun <- ExceptT chiefRunHere
        chiefLog <- ExceptT (wholeLog chiefRun)
        (_, state) <- except (replayed chiefRun chiefLog)
        launched <- lift $ traverse withOwnRun =<< fleetLaunches
        still <- lift (unmovedSince before)
        roots <-
            lift $
                traverse (\run -> (run,) <$> maybe (rootRead run) pure (Map.lookup run still))
                    =<< Log.roots
        pure Runs {position, chief, chiefLog, roadmap = state.roadmap, launched, roots}
    unmovedSince = \case
        Just runs | Just at <- runs.position -> do
            moved <- Log.rootsMovedSince at
            pure (Map.withoutKeys (Map.fromList runs.roots) (Set.fromList moved))
        _ -> pure Map.empty
    rootRead run =
        lineageOf run >>= \case
            Left _ -> UnreadableRoot . Reads.unreadRoot run <$> Log.rows run
            Right root -> pure (ReadRoot root)

-- | Where this PR stands now, or why GitHub did not answer for its repository.
readPull ::
    (Environment :> es, Gh :> es, RoFileSystem :> es, Sessions :> es) =>
    Runs -> HandedPr -> Eff es (Either Text (Reads.Replied Found))
readPull runs handed = do
    named <- approverNamed
    replies <- runErrorNoCallStack (traverse (uncurry asked) (Reads.pullsAsked prs))
    for (Reads.replied named prs <$> replies) $ \told ->
        (<$> told) . foundBy <$> ownersAtWork runs told.pulls
  where
    prs = [(handed.by, handed)]
    asked repo query =
        fmap (repo,)
            . orStop
            . Bifunctor.first ((Artifact.repoText repo <> ": ") <>)
            =<< gitHubTells query.request (parsePulls query.numbers)

-- | The PR where it stands, given who may be at work on each approved one.
settledBy ::
    [(Artifact.Url, OwnerAtWork)] ->
    ((Lineage, HeldPr), Maybe Reads.Stands) ->
    PullNow
settledBy atWork pull@((owner, pr), stands) =
    PullNow (PullRead owner pr.url (foundBy atWork pull)) ((.awaited) =<< stands)

-- | What GitHub shows of the PR, given who may be at work on each approved one.
foundBy ::
    (HasField "url" pr Artifact.Url) =>
    [(Artifact.Url, OwnerAtWork)] ->
    ((owner, pr), Maybe Reads.Stands) ->
    Found
foundBy atWork ((_, pr), stands) =
    maybe
        NotFound
        (\found -> Found found.head (stateBy atWork pr.url found.gated))
        stands

-- | How far this PR's gates let it, given who may be at work on each approved one.
stateBy :: [(Artifact.Url, OwnerAtWork)] -> Artifact.Url -> Gated -> PullState
stateBy atWork url =
    stateUnder . fromMaybe (OnHold SessionUnreadable) $ lookup url atWork

-- | How far a PR's gates let it, given who may be at work on it.
stateUnder :: OwnerAtWork -> Gated -> PullState
stateUnder owner = \case
    Settled known -> known
    NeedsOwner approvable -> settle approvable owner

-- | Who may be at work on each approved PR. Its sessions are asked for only when nothing else holds it up.
ownersAtWork ::
    (HasField "url" pr Artifact.Url, Sessions :> es) =>
    Runs ->
    [((owner, pr), Maybe Reads.Stands)] ->
    Eff es [(Artifact.Url, OwnerAtWork)]
ownersAtWork runs pulls =
    sequenceA
        [ (pr.url,)
            <$> maybe
                (ownerAtWork <$> sessionsNow approvable.branch pr.url)
                (pure . OnHold)
                (Reads.holdInLogs (membersOf runs) pr.url)
        | ((_, pr), Just stands) <- pulls
        , NeedsOwner approvable <- [stands.gated]
        ]
  where
    -- Nothing for a run no session took over.
    sessionsNow ::
        (Sessions :> es) => Branch -> Artifact.Url -> Eff es [Maybe SessionState]
    sessionsNow branch url =
        traverse (traverse sessionState) $
            map (fmap (.session)) (Reads.leadsOf (membersOf runs) url)
                <> map
                    Just
                    ( foldMap
                        (Reads.unloggedOn runs.launched (unreadRootsOf runs) branch)
                        (prAddress url)
                    )

{- | Whether one of the sessions that may work on a PR is at work: only
one idle or proven dead is not. A run no session took over tells nothing.
-}
ownerAtWork :: [Maybe SessionState] -> OwnerAtWork
ownerAtWork =
    maybe NobodyAtWork OnHold
        . listToMaybe
        . mapMaybe (maybe (Just SessionUnreadable) holdOf)
  where
    holdOf = \case
        Idle -> Nothing
        Dead -> Nothing
        AtWork _ -> Just SomeoneAtWork
        CannotTell _ -> Just SessionUnreadable

{- | The approver in the file @STATE_APPROVER_FILE@ names, which the installed
@state@'s wrapper sets: an agent's own value never counts.
-}
approverNamed :: (Environment :> es, RoFileSystem :> es) => Eff es Approver
approverNamed =
    lookupEnv "STATE_APPROVER_FILE"
        >>= fmap parseApprover . maybe (pure Nothing) FileSystem.readText

{- | @state answer@ by chief: the user's words, or chief's own answer on proof,
written into the root run that asked, then down to the child that asked it there. Every
question is resolved before the first write, and judged again under its run's
lock. No transaction spans runs, so a refusal or an outage of one stops no
other, and the same command again adds only what is missing. Nothing is logged
of a refusal: the run's agent did not make it.
-}
relayAnswers ::
    ( Clock :> es
    , Environment :> es
    , Error OpenRefusal :> es
    , Git :> es
    , Log :> es
    , RoFileSystem :> es
    ) =>
    Relayed -> Eff es (Either Failure Told)
relayAnswers = fmap (fmap (answersTold "" . map snd)) . answersRelayed

-- | Each answer, and what was recorded of it or why it was not.
answersRelayed ::
    ( Clock :> es
    , Environment :> es
    , Error OpenRefusal :> es
    , Git :> es
    , Log :> es
    , RoFileSystem :> es
    ) =>
    Relayed -> Eff es (Either Failure [(RelayedAnswer.Relay, Either Failure Text)])
answersRelayed relayed = runExceptT $ do
    chief <- ExceptT chiefRunHere
    members <- lift (traverse memberOf =<< Log.roots)
    let resolved reach = except . RelayedAnswer.resolve reach members
    case relayed of
        InTheirWords said answers -> do
            relays <- resolved RelayedAnswer.SentUp answers
            lift (toList <$> traverse (written (UserSaid said) "") relays)
        OnProof claim to picked -> do
            relay :| _ <-
                resolved
                    RelayedAnswer.InTriageToo
                    (pure (to, Ask.Chose (ProvenAnswer.pickedText picked)))
            (proof, line) <- ExceptT (outageAware (provenFor chief claim picked relay))
            lift (pure <$> written (ByProof proof) (Proven.evidenceLine proof line) relay)
  where
    written decider note relay = (relay,) <$> answerWritten decider note relay

{- | One answer, written into the root run that asked, then on down: its line
there with this note, then what a run below did not take.
-}
answerWritten ::
    (Clock :> es, Environment :> es, Error OpenRefusal :> es, Git :> es, Log :> es) =>
    Decider -> Text -> RelayedAnswer.Relay -> Eff es (Either Failure Text)
answerWritten decider note relay =
    outageAware (refusalAware (onLog (writtenAtRoot decider relay) relay.root)) >>= \case
        Left failure -> pure (Left (RelayedAnswer.notRecorded relay Nothing failure))
        Right (Left failure) -> pure (Left failure)
        Right (Right (line, asker)) ->
            Right . ((line <> note) <>)
                <$> maybe (pure "") (relayedDown decider relay) asker

{- | The answer as the locked root run logs it, its line and the child that
asked it there; or, inside, why the run did not take it, told already with the
run's state. A proof was judged before this lock. The fold refuses a question
closed since; only one parked since still takes the answer.
-}
writtenAtRoot ::
    Decider ->
    RelayedAnswer.Relay ->
    Stamp ->
    Loaded ->
    ([Envelope], Either Failure (Either Failure (Text, Maybe RunId)))
writtenAtRoot decider relay stamp run = case landed of
    Left failure ->
        ([], Right (Left (RelayedAnswer.notRecorded relay (Just run.state) failure)))
    Right (new, after) ->
        ( new
        , Right . Right $
            ( RelayedAnswer.recordedLine relay after (map (.event) new)
            , askerBelow run.state.run run.logged qid
            )
        )
  where
    qid = relay.question.qid
    landed =
        RelayedAnswer.takesUsers
            (RelayedAnswer.reachOf decider)
            run.state
            run.logged
            qid
            *> relayedInto decider relay stamp run

-- | What was recorded, then this, and why each other answer was not.
answersTold :: Text -> [Either Failure Text] -> Told
answersTold after results = case partitionEithers results of
    ([], landed) -> Said (Text.concat landed <> after)
    (failures, landed) ->
        Partly
            (if all ((== BadInput) . (.exit)) failures then BadInput else Outage)
            (Text.concat landed <> after)
            (foldMap (failureText "answer") failures)

{- | @state chief answer@: 'relayAnswers', then for each answer recorded where
its agent takes messages and what to send it. The answer is stored whatever the
session does, so one that is gone fails nothing.
-}
chiefAnswer :: (Shell es) => Relayed -> Eff es (Either Failure Told)
chiefAnswer relayed = runErrorNoCallStack $ do
    each <- orStop =<< answersRelayed relayed
    after <- traverse toSend [relay | (relay, Right _) <- each]
    pure (answersTold (Text.concat after) (map snd each))
  where
    toSend relay = do
        root <- orStop =<< lineageOf relay.root
        reach <- leadReach root
        let qid = relay.question.qid
            (asked, untold) = Inbox.answerKeys qid root
            given = Acts.answerGiven root qid
            message = InboxText.answerMessage qid
        for_ given $ \answer -> noteActed (ChiefEvent.Answered answer) asked
        (foldMap (planLine . (.by)) given <>) <$> case reach of
            Reach.ReachedAt address -> do
                noteActed
                    ( ChiefEvent.Told
                        (ChiefEvent.LeadOf relay.root address)
                        (Ask.knownVerbatim message)
                    )
                    untold
                pure (messageText address message)
            Reach.Gone -> goneText relay.root <$> reviveFixOf root Nothing
            Reach.Unreached why -> pure (unreachedText relay.root message why)
    goneText run fix' =
        "the session of run "
            <> runIdText run
            <> " is gone: the answer waits in its run\nfix: "
            <> fix'
            <> "\n"
    unreachedText run message why =
        "the answer is stored, but where run "
            <> runIdText run
            <> " takes messages is not known: "
            <> onOneLine why
            <> "\nfix: "
            <> Commands.tellLine (runIdText run) Nothing message
            <> "\n"
    planLine = \case
        ChiefEvent.PlanPermission plan -> "plan: " <> pathText plan.path <> "\n"
        ChiefEvent.ChiefsProof -> ""
        ChiefEvent.UsersWords -> ""

{- | @state chief tell@: the address and the message for the session that leads
the run, read just now, logged as told first, with its item if there is one. A
session that is gone is told nothing: the revive named is for the item.
-}
chiefTell ::
    (Shell es) => RunId -> Maybe Handle -> Verbatim -> Eff es (Either Failure Text)
chiefTell run handle text = runErrorNoCallStack $ do
    _ <- orStop =<< chiefHere
    root <- orStop =<< lineageOf run
    Monad.when (null (Waiting.usersRoots [Lineage.Read root])) $
        throwError notUsers
    item <- traverse (orStop <=< itemOfRun Commands.tellForm root.state.run) handle
    leadReach root >>= \case
        Reach.ReachedAt address -> do
            let told = ChiefEvent.Told (ChiefEvent.LeadOf root.state.run address) text
            orStop =<< onChiefInbox (Acted (Did told (maybeToList item)))
            pure (messageText address (verbatimText text))
        Reach.Gone -> throwError . gone =<< reviveFixOf root (InboxText.handleText <$> item)
        Reach.Unreached why -> throwError (unreached why)
  where
    what = "run " <> runIdText run
    notUsers = Failure BadInput what "no session of the user's leads it" (pure "chief open")
    gone =
        Failure BadInput what "its session is gone, so there is nobody to tell" . pure
    unreached why =
        Failure
            Outage
            what
            ("where it takes messages is not known: " <> why)
            (pure "run the same command again")

{- | A message this session sent, logged in the run it leads as chief unless a
command logged it. Where the leads take messages is asked before the lock. A
lead whose place is not known is not there: a message logged twice is better
than one lost.
-}
chiefSent ::
    (Shell es) => Maybe SessionId -> Hook.Send -> Eff es (Either Failure ())
chiefSent session sent = runErrorNoCallStack $ do
    run <- orStop =<< chiefRunOf session
    logged <- orStop =<< wholeLog run
    at <- Clock.now
    let told = Acts.toldByCommand at (keptOf logged) sent.message
    ledThere <-
        if Acts.isSendOf sent.to [] told
            then pure []
            else Monad.filterM takesItNow (nubOrd [to | ChiefEvent.LeadOf to _ <- told])
    orStop =<< onChiefLogOf session (unlessTold ledThere)
  where
    takesItNow run =
        lineageOf run >>= either (const (pure False)) (fmap isThere . leadReach)
    isThere = \case
        Reach.ReachedAt address -> ChiefEvent.Recipient address.addressText == sent.to
        Reach.Gone -> False
        Reach.Unreached _ -> False
    unlessTold ledThere stamp run chief
        | byCommand = ([], Right ())
        | otherwise =
            loggedAs
                (Hook.chiefSentSource chief sent.toolCall)
                stamp
                run
                (Event.Chief (Acted (Did deed [])))
      where
        byCommand =
            Acts.isSendOf sent.to ledThere $
                Acts.toldByCommand stamp.ts (keptLines run) sent.message
    deed = ChiefEvent.Told (ChiefEvent.SentTo sent.to) sent.message

{- | How the run's work goes on once its session is gone: a revive if its gate
takes one, on chief's own word only if chief started it, else what that gate says.
The revive is for the item of this handle, if there is one.
-}
reviveFixOf ::
    (Environment :> es, Error Failure :> es, Log :> es) =>
    Lineage -> Maybe Text -> Eff es Text
reviveFixOf root item = do
    own <- orStop =<< chiefRunHere
    case ChiefStart.revivable own root.state root.logged of
        Left refusal ->
            NonEmpty.head . (.fixes)
                <$> reviveRefused reviveHelp root.state.run refusal
        Right _ -> do
            agents <- fleetLaunches
            first' <-
                maybe
                    (pure Caller.NoOwnRun)
                    ownRunOf
                    (NonEmpty.head root.logged).session
            pure $ case ProvenAnswer.launchedBy agents (const first') root of
                Right () -> command
                Left _ ->
                    command
                        `commented` "chief did not start it: show the user first, and run this on their word"
  where
    command = reviveForm (runIdText root.state.run) item

-- | Where the session that leads the run takes messages just now: the first of 'leadsToTell' not gone.
leadReach :: (Sessions :> es) => Lineage -> Eff es Reach.Reach
leadReach root = case nonEmpty (DeadRuns.leadsToTell root.logged) of
    Nothing -> pure (Reach.Unreached "no session took it over yet")
    Just toTry -> foldr1 orElse <$> traverse sessionReach toTry
  where
    orElse first' next' = case first' of
        Reach.Gone -> next'
        Reach.ReachedAt _ -> first'
        Reach.Unreached _ -> first'

messageText :: Address -> Text -> Text
messageText address text = "address: " <> address.addressText <> "\ntext:\n" <> text <> "\n"

{- | @state chief seen@ and @take@: the items these handles name, marked
so, all or none.
-}
chiefActs ::
    (Shell es) => ChiefEvent.Mark -> NonEmpty Handle -> Eff es (Either Failure Text)
chiefActs mark handles =
    fmap (Text.unlines . map line . toList) <$> markedAs mark handles
  where
    line key = ChiefEvent.markText mark <> " " <> InboxText.handleText key

markedAs ::
    (Shell es) =>
    ChiefEvent.Mark -> NonEmpty Handle -> Eff es (Either Failure (NonEmpty ItemKey))
markedAs mark handles = onChiefLog $ \stamp run _ ->
    case traverse (itemNamed (toList run.logged)) handles of
        Left failure -> ([], Left failure)
        Right keys -> (keys <$) <$> loggedOnRun stamp run (Event.Chief (Acted (Marked mark keys)))

-- | @state chief autonomous@: the user's words logged as what they switch the mode to.
chiefSwitchesMode ::
    (Shell es) => Autonomous.Command -> Eff es (Either Failure Text)
chiefSwitchesMode command = onChiefLog $ \stamp run _ ->
    let before = linesInForce run.state
     in case modeSwitch before command of
            Left refusal -> ([], Left (switchRefused before command refusal))
            Right (done, event) ->
                fmap (switchedText done . snd)
                    <$> loggedAll stamp run (map (Cli,) (toList event))
  where
    switchedText done after =
        Autonomous.outcomeText (linesInForce after.state) command done

-- | What the command does to the mode, and the line it logs, if any.
modeSwitch ::
    Autonomous.InForce ->
    Autonomous.Command ->
    Either Autonomous.Refusal (Autonomous.Outcome, Maybe Event)
modeSwitch inForce command =
    Autonomous.switched inForce command <&> \done -> (done, lineFor done)
  where
    lineFor = \case
        Autonomous.LogsMode replaces -> Just (said AutonomousInstruction replaces)
        Autonomous.LogsRule mode -> Just (said RuleInstruction (Just mode))
        Autonomous.AlreadyOn -> Nothing
        Autonomous.AlreadyOff -> Nothing
    said kind = OfNote . Instructed (Instruction kind command.words Nothing)

-- | The user's instructions in force, as the switch of the mode reads them.
linesInForce :: RunState -> Autonomous.InForce
linesInForce state = switchLine <$> state.instructions
  where
    switchLine (Instruction kind text _) = Autonomous.Line (switchKind kind) text
    switchKind = \case
        AutonomousInstruction -> Autonomous.TheMode
        RuleInstruction -> Autonomous.Rule
        GoalInstruction -> Autonomous.AnotherKind
        ScopeInstruction -> Autonomous.AnotherKind
        PermissionInstruction -> Autonomous.AnotherKind

switchRefused ::
    Autonomous.InForce -> Autonomous.Command -> Autonomous.Refusal -> Failure
switchRefused inForce command refusal =
    Failure
        BadInput
        "autonomous mode"
        (Autonomous.refusalWhy refusal)
        (Autonomous.fixTexts inForce command refusal)

{- | The item a command to this run is for, read only: refused for an item about
another run, which the act would hide, naming the same command to that one.
-}
itemOfRun ::
    (Shell es) =>
    (Text -> Maybe Text -> Text) ->
    RunId ->
    Handle ->
    Eff es (Either Failure ItemKey)
itemOfRun form to = itemWhere $ \logged key ->
    for_ (Inbox.runShownFor logged key) $ \run ->
        Monad.when (run /= to) . Left $
            Failure
                BadInput
                ("item " <> InboxText.handleText key)
                ("it is about run " <> runIdText run <> ", so nothing was logged")
                (pure (form (runIdText run) (Just (InboxText.handleText key))))

-- | The item a round on this PR is for, read only: refused for one that is not about it.
itemOfPr :: (Shell es) => PrAddress -> Handle -> Eff es (Either Failure ItemKey)
itemOfPr pr = itemWhere $ \logged key ->
    Monad.unless (Inbox.shownForPr logged url key) . Left $
        Failure
            BadInput
            ("item " <> InboxText.handleText key)
            ("it is not about " <> Artifact.urlText url <> ", so nothing was started")
            (pure "name the item of that PR, or leave --item out")
  where
    url = Artifact.prUrl pr

itemWhere ::
    (Shell es) =>
    ([Envelope] -> ItemKey -> Either Failure ()) ->
    Handle ->
    Eff es (Either Failure ItemKey)
itemWhere allowed handle = onChiefLog $ \_ run _ ->
    let logged = toList run.logged
     in ( []
        , do
            key <- itemNamed logged handle
            key <$ allowed logged key
        )

-- | The item this handle names in chief's log, or why it names none.
itemNamed :: [Envelope] -> Handle -> Either Failure ItemKey
itemNamed logged handle@(Handle typed) =
    Bifunctor.first unresolved (Inbox.resolved logged handle)
  where
    unresolved = \case
        Inbox.Unknown known -> refused "chief watch printed no such item" known
        Inbox.Ambiguous meant -> refused "it is the start of several items" (toList meant)
    refused why known =
        Failure
            BadInput
            ("item " <> onOneLine (nonBlankText typed))
            (why <> ", so nothing was logged")
            ( pure
                ( if null known
                    then "chief watch"
                    else "one of " <> Text.intercalate ", " (map InboxText.handleText known)
                )
            )

{- | A deed that is done, logged in chief's run. One not logged undoes nothing: it
is told on stderr, and its items show again if their cause still holds.
-}
noteActed :: (Shell es) => ChiefEvent.Deed -> [ItemKey] -> Eff es ()
noteActed deed items =
    outageAware (refusalAware (onChiefInbox (Acted (Did deed items))))
        >>= either (Console.err . failureText "chief") pure

-- | Logged in chief's run, but for a deed it holds already: a command run again.
onChiefInbox ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    ChiefEvent -> Eff es (Either Failure ())
onChiefInbox event = onChiefLog $ \stamp run _ ->
    if held stamp.ts (keptLines run)
        then ([], Right ())
        else loggedOnRun stamp run (Event.Chief event)
  where
    held at kept = case event of
        ItemsShown _ -> False
        Acted (Marked _ _) -> False
        Acted (Did deed items) -> Acts.isRepeat at kept deed items

{- | The relayed answer, written into the child that asked the question of the
run above, then on down to the run that asked it first. What goes down is the
reply given here, not the answer the run above holds: it may only have logged the
words beside that. A child that has the words logs nothing and is still walked
through, so a relay run again reaches what a crash left out. The answer landed
at the root, so a child that did not take it fails nothing: it is told.
-}
relayedDown ::
    (Clock :> es, Environment :> es, Error OpenRefusal :> es, Git :> es, Log :> es) =>
    Decider -> RelayedAnswer.Relay -> RunId -> Eff es Text
relayedDown decider relay child =
    outageAware (refusalAware (onLog write child)) >>= \case
        Left failure -> pure (RelayedAnswer.unwrittenBelow child failure)
        Right (untold, asker) -> (untold <>) <$> maybe (pure "") (relayedDown decider relay) asker
  where
    qid = relay.question.qid
    write stamp run =
        let (new, untold) = case logged stamp run of
                Left why -> ([], RelayedAnswer.refusedBelow qid run.state why)
                Right (events, _) -> (events, "")
         in (new, Right (untold, askerBelow child run.logged qid))
    logged stamp run = do
        RelayedAnswer.heldBelow run.logged qid
        Bifunctor.first
            (\failure -> failure.what <> " - " <> failure.why)
            (relayedInto decider relay stamp run)

{- | The proof that chief's pick answers the question, and the line its quote
stands on. An answer the root holds by proof already keeps its own: the same
command again only finishes the walk down.
-}
provenFor ::
    (Git :> es, Log :> es, RoFileSystem :> es) =>
    RunId ->
    ProvenAnswer.Claim ->
    ProvenAnswer.Picked ->
    RelayedAnswer.Relay ->
    Eff es (Either Failure (Event.Proof, Maybe Text))
provenFor chief claim picked relay = runExceptT $ do
    -- Both are read, even when the first does not.
    (own, root) <-
        ExceptT $
            (\own root -> (,) <$> own <*> root) <$> lineageOf chief <*> lineageOf relay.root
    case heldProof root of
        Just proof -> pure (proof, Nothing)
        Nothing -> do
            startedThere <-
                lift (maybe (pure []) firstEventsOf (NonEmpty.head root.logged).session)
            plan <- lift (maybe (pure Nothing) planNow (ProvenAnswer.planPath root))
            let judged searched =
                    ProvenAnswer.prove
                        Evidence {chief = own, root, startedThere, searched, plan}
                        qid
                        picked
                        claim.quote
            searched <- case claim.from of
                ProvenAnswer.UsersOwnLine -> pure ProvenAnswer.InstructedLines
                -- Any refusal but the quote's stands whatever the file holds: it needs no fetch.
                ProvenAnswer.FileOnMain path
                    | judged ProvenAnswer.FileUnread == Left ProvenAnswer.QuoteNotFound ->
                        ExceptT (fileOnMain qid root path)
                    | otherwise -> pure ProvenAnswer.FileUnread
            except
                . bimap
                    (Proven.refused qid (State.heldAnswer root.state qid) claim)
                    (\proven -> (proven.proof, Just proven.line))
                . judged
                $ searched
  where
    qid = relay.question.qid
    heldProof root =
        listToMaybe
            [ proof
            | Just Decided {reply, decider = ByProof proof} <-
                [Map.lookup qid (newestDecided root.state root.logged)]
            , reply == relay.reply
            ]

-- | The plan file as it is now, if it reads.
planNow ::
    (RoFileSystem :> es) =>
    AbsPath -> Eff es (Maybe ChiefEvent.PlanFile)
planNow path =
    FileSystem.readContents path <&> \case
        Readable bytes -> Just (ChiefEvent.PlanFile path (sha256Of bytes))
        Unreadable -> Nothing

{- | The file as origin's main holds it now, read in the asking run's worktree.
Origin itself names the commit, so no local ref is trusted. One that does not
answer is an outage.
-}
fileOnMain ::
    (Git :> es, RoFileSystem :> es) =>
    Ask.QId -> Lineage -> Path -> Eff es (Either Failure ProvenAnswer.Searched)
fileOnMain qid root path = case placeOf root.state.start (Lineage.keptLines root) of
    (_, Nothing) -> pure (Left (Proven.noRepo qid))
    (top, Just repo) ->
        toplevelAt (absPathText top) >>= \case
            Nothing -> pure (Left (Proven.worktreeGone qid top))
            Just _ -> FileSystem.inDirectory (absPathText top) (readHere top repo)
  where
    readHere top repo = do
        origin <- originRepoHere
        if any (Artifact.sameRepo repo) origin
            then
                tipHere >>= \case
                    Left why -> pure (Left (Proven.notFetched qid why))
                    Right tip -> Right . ProvenAnswer.FileLines repo tip path <$> Git.fileAt tip path
            else pure (Left (Proven.otherRepo qid top repo))
    tipHere = runExceptT $ do
        tip <- ExceptT (Git.originTip mainBranch)
        tip <$ ExceptT (Git.fetchCommit tip Git.ShaOnOrigin)

-- | The reply, as this run logs it by who decided it, and the state it reaches.
relayedInto ::
    Decider ->
    RelayedAnswer.Relay ->
    Stamp ->
    Loaded ->
    Either Failure ([Envelope], RunState)
relayedInto decider relay stamp run =
    bimap (explainIn run.g run.state) (bimap (map (.envelope)) (.state)) $
        logWith
            (commit stamp run . map (Cli,))
            (toLog run.state run.logged relay.question.qid relay.reply decider)

-- | The locked run, if the caller's session still leads it as chief.
stillChief :: Stamp -> Loaded -> Either Failure RunId
stillChief stamp run =
    Bifunctor.first
        notChief
        (Caller.chiefRun stamp.session [Caller.replayed run.state run.logged])

{- | @state chief archive@: whether chief may end the session that leads the
run, as the one JSON object the wrapper reads; or, the session ended, the
worktrees chief locked for it unlocked and its end logged. After the end a run
another session took over still refuses, but no open work does: a worktree that
is not safe keeps its lock, and the line says so.
-}
chiefArchive ::
    (Shell es) => RunId -> Maybe ChiefArchive.Ended -> Eff es (Either Failure Text)
chiefArchive run ended = runErrorNoCallStack $ do
    (session, launched) <- orStop =<< chiefHere
    root <- orStop =<< lineageOf run
    aim <- orStop (refusedOn targetOf session root)
    bound <- traverse memberOf =<< Log.ofSession (ChiefArchive.leadingSession aim)
    let scope = ChiefArchive.scopeOf aim bound launched
    (prs, work) <- toEnd scope
    case ended of
        Nothing ->
            orStop . bimap archiveRefused ((<> "\n") . ChiefArchive.passJson) $
                ChiefArchive.gate scope prs work
        Just gone -> do
            kept <- unlockedOf scope work
            endObserved scope
            for_ (ChiefArchive.closedRoots scope) $ \closed ->
                noteActed
                    (ChiefEvent.Archived closed.state.run gone.session)
                    (Inbox.runKeys closed)
            pure (ChiefArchive.outputLine scope gone.how kept <> "\n")
  where
    targetOf = maybe ChiefArchive.target (ChiefArchive.endedTarget . (.session)) ended
    refusedOn check session = Bifunctor.first (archiveRefused . pure) . check session

{- | @state chief archive --dead@: every run 'DeadRuns.closable' closed, one
line each. The line is out before the next run is closed: no later sweep says
it again, should this one be cut short. A failure in one leaves the others to
go on.
-}
chiefArchiveDead :: (Shell es) => Eff es (Either Failure Told)
chiefArchiveDead = runErrorNoCallStack $ do
    (_, launched) <- orStop =<< chiefHere
    live <-
        liveSessions >>= \case
            LiveSessions.Whole live -> pure live
            LiveSessions.Partial why _ -> throwError (cannotJudge why)
    members <- traverse memberOf =<< Log.roots
    at <- Clock.now
    let dead = DeadRuns.deadRuns at live members
    told dead . partitionEithers <$> traverse (closing launched) dead.closable
  where
    closing launched aim =
        outageAware (refusalAware (closeDead launched aim)) >>= \case
            Left failure -> pure (Left (notClosed aim.named.state.run failure))
            Right (done, line) ->
                Right (DeadRuns.canRevive aim.named.state.start.flow done)
                    <$ (Console.out (line <> "\n") *> consumed aim done)
    consumed aim = \case
        DeadRuns.StoppedNow -> archived aim
        DeadRuns.WasOver -> archived aim
        DeadRuns.WentOn -> pure ()
    archived :: (Shell es) => DeadRuns.DeadRun -> Eff es ()
    archived aim =
        noteActed
            (ChiefEvent.Archived aim.named.state.run aim.session)
            (Inbox.runKeys aim.named)
    cannotJudge why =
        Failure
            BadInput
            "no run was closed: whether each session runs is not known"
            why
            (pure "end the session it names, then run chief archive --dead again")
    notClosed run failure =
        onOneLine
            ("failed " <> runIdText run <> ": " <> failure.what <> " - " <> failure.why)
            <> "\n"
    told dead = \case
        ([], []) ->
            Said $
                "no run to close, "
                    <> tshow (length dead.young)
                    <> " dead for less than "
                    <> DeadRuns.graceText
                    <> "\n"
        ([], revivable) -> Said (reviveFix revivable)
        (failures, revivable) ->
            Partly
                Outage
                (reviveFix revivable)
                ( Text.concat failures
                    <> "fix: run chief archive --dead again: it closes those left\n"
                )
    reviveFix revivable
        | or revivable =
            "fix: to bring one back: " <> reviveForm "<run>" Nothing <> "\n"
        | otherwise = ""

{- | One dead run closed, as 'Outcome' says, and its line. Its worktrees, and
those of the runs below it, are unlocked first, then its session's end and its
stop are logged in one append, so the next sweep finishes one cut short: a run
over whose session's end is logged is dead no more. It is read again before the
unlock, and once more under the lock of the append, as its user may have resumed
it since it was judged. No run beside it is written to or loses its worktree's
lock, though the same session leads it.

Known gap: git's unlock is outside the store's lock, so a run resumed during it
is left alone with its worktree unlocked. A run below it that goes on during the
unlock while the closed one logs nothing is not seen: a session resumed logs its
start there first.
-}
closeDead ::
    (Shell es) =>
    [AgentLaunch] ->
    DeadRuns.DeadRun ->
    Eff es (Either Failure (DeadRuns.Outcome, Text))
closeDead launched aim = runErrorNoCallStack $ do
    let scope = ChiefArchive.treeOf aim.named aim.session launched
    (prs, work) <- toEnd scope
    found <- orStop =<< lineageOf run
    let said kept done = (done, DeadRuns.outcomeLine found prs kept done)
    if DeadRuns.asJudged aim found
        then do
            kept <- unlockedOf scope work
            said kept <$> (orStop =<< onLog (closed found) run)
        else pure (said [] DeadRuns.WentOn)
  where
    run = aim.named.state.run
    closed found stamp loaded
        | DeadRuns.asJudged aim (Lineage loaded.logged loaded.state found.children) =
            either
                (([],) . Left . explainIn loaded.g loaded.state)
                (bimap (map (.envelope)) Right)
                (closedBy stamp loaded)
        | otherwise = ([], Right DeadRuns.WentOn)
    closedBy stamp loaded = do
        (ended, after) <-
            commit (Stamp stamp.ts stamp.head (Just aim.session)) loaded (endOf loaded)
        if State.over after.state
            then Right (ended, DeadRuns.WasOver)
            else do
                -- By chief's session: a later line of the dead one would undo its end.
                (stop, _) <-
                    commit
                        stamp
                        after
                        [
                            ( Cli
                            , OfEngine (Stopped (Event.Stop Event.ClosedByChief (DeadRuns.closeWhy aim)))
                            )
                        ]
                Right (ended <> stop, DeadRuns.StoppedNow)
    endOf loaded =
        [ ( Cli
          , Observed (Observation.SessionEnded Observation.EndedByChiefsClose Nothing)
          )
        | not (Lineage.endClosedIn loaded.logged aim.session)
        ]

-- | Chief's own session, which must be the caller's, and what chief launched.
chiefHere ::
    ( Clock :> es
    , Environment :> es
    , Error OpenRefusal :> es
    , Git :> es
    , Log :> es
    , RoFileSystem :> es
    ) =>
    Eff es (Either Failure (SessionId, [AgentLaunch]))
chiefHere =
    chiefRunHere
        >>= either (pure . Left) (onLog (\stamp loaded -> ([], known stamp loaded)))
  where
    known stamp loaded = do
        session <- maybe (Left (notChief Caller.NoSession)) Right stamp.session
        (session, launches (keptEvents loaded)) <$ stillChief stamp loaded

-- | The PRs and the worktrees of the scope as they are now.
toEnd ::
    (Shell es) =>
    ChiefArchive.Scope ->
    Eff
        es
        ( [(Event.Url, ChiefArchive.PrState)]
        , Map AbsPath ChiefArchive.LocalWork
        )
toEnd scope = do
    prs <- traverse (\url -> (url,) <$> prStateOf url) (ChiefArchive.prsToAsk scope)
    work <-
        Map.fromList
            <$> traverse
                (\place -> (place.path,) <$> localWorkAt (mergedHeads prs) place)
                (ChiefArchive.placesToCheck scope)
    pure (prs, work)
  where
    mergedHeads prs =
        [ (sha, pr.number)
        | (url, ChiefArchive.PrMerged sha) <- prs
        , Just pr <- [prAddress url]
        ]

-- | The session's end logged, unless it is.
endObserved :: (Shell es) => ChiefArchive.Scope -> Eff es ()
endObserved scope = Monad.unless (ChiefArchive.endLogged scope) $ do
    at <- Clock.now
    observedInSession
        (encodeUtf8 (Hook.archivedInput session at))
        (Just session)
        (pure (Observation.SessionEnded Observation.EndedOtherwise Nothing))
        >>= Console.err
  where
    session = ChiefArchive.sessionOf scope

{- | The session's worktrees unlocked, but for these, each with why it stays
locked or the work it holds.
-}
unlockedOf ::
    (Shell es) =>
    ChiefArchive.Scope ->
    Map AbsPath ChiefArchive.LocalWork ->
    Eff es [(AbsPath, ChiefArchive.Kept)]
unlockedOf scope work = do
    uses <- Map.fromList <$> traverse (\path -> (path,) <$> useOf path) standing
    theirs <- Map.fromList <$> traverse runsOf (ChiefArchive.sharers scope)
    let decided = ChiefArchive.unlocks scope work uses theirs
    failed <- catMaybes <$> traverse unlocked decided.unlock
    pure (decided.kept <> failed)
  where
    runsOf sharer =
        (sharer.session,) <$> (traverse memberOf =<< Log.ofSession sharer.session)
    standing = [path | (path, found) <- Map.toList work, found /= ChiefArchive.LeftOut]
    useOf path =
        ChiefArchive.Use
            <$> lockOn path
            <*> (traverse memberOf =<< Log.activeAt (absPathText path))
    lockOn path =
        gitIn path (Git.lockAt (absPathText path)) <&> \case
            Left why -> ChiefArchive.LockUnreadable why
            Right Git.NotLocked -> ChiefArchive.NotLocked
            Right Git.LockedNoReason -> ChiefArchive.LockedOtherwise Nothing
            Right (Git.LockedFor reason)
                | reason == byChief -> ChiefArchive.LockedByChief
                | otherwise -> ChiefArchive.LockedOtherwise (Just (reasonText reason))
    unlocked path =
        gitIn path (Git.worktreeUnlock byChief (absPathText path)) <&> \case
            Left why -> Just (path, ChiefArchive.UnlockFailed why)
            Right Git.Unlocked -> Nothing
            Right Git.WasNotLocked -> Nothing
            Right (Git.KeptLocked reason) ->
                Just (path, ChiefArchive.NotChiefs (reasonText <$> reason))
    reasonText (Git.LockReason reason) = reason

-- | Why a worktree chief starts a session in is locked, and the one lock chief takes off.
byChief :: Git.LockReason
byChief = Git.LockReason "chief"

-- | Where GitHub says the PR stands now; unknown when it does not answer.
prStateOf :: (Gh :> es) => Event.Url -> Eff es ChiefArchive.PrState
prStateOf url = case prAddress url of
    Nothing -> pure (ChiefArchive.PrUnknown "its URL names no pull request")
    Just pr ->
        try (Gh.graphql (ChiefArchive.prStateQuery pr)) <&> \case
            Left (Gh.GhOutage why) -> ChiefArchive.PrUnknown (Text.strip why)
            Right reply -> ChiefArchive.parsePrState reply

{- | What only this worktree holds, given the heads of merged PRs. A head this
repository cannot get is no head of its own PRs, so it is left out.
-}
localWorkAt ::
    (Git :> es, RoFileSystem :> es) =>
    [(Sha, Natural)] -> ChiefArchive.Place -> Eff es ChiefArchive.LocalWork
localWorkAt merged place =
    FileSystem.exists (absPathText place.path) >>= \case
        False -> pure ChiefArchive.LeftOut
        True -> either ChiefArchive.Unreadable id <$> gitIn place.path (Right <$> looked)
  where
    looked = case place.check of
        ChiefArchive.IfThere -> held
        ChiefArchive.IfLinked ->
            checkout >>= \case
                Just ChiefArchive.LinkedWorktree -> held
                Just ChiefArchive.MainCheckout -> pure ChiefArchive.LeftOut
                Nothing -> pure ChiefArchive.LeftOut
    -- A main checkout's own git dir is the repo's common one. None outside a repo.
    checkout = do
        top <- Git.toplevel
        fmap (checkoutOf (fromRight "" top </> ".git")) <$> Git.commonDir
    checkoutOf ownDir common
        | common == ownDir = ChiefArchive.MainCheckout
        | otherwise = ChiefArchive.LinkedWorktree
    held = do
        here <- Monad.filterM (fmap isRight . fetched) merged
        Git.localWork (map fst here) >>= \case
            Git.NoLocalWork -> pure ChiefArchive.NoLocalWork
            Git.Holds what -> pure (ChiefArchive.Holds what)
            Git.NoRemote ->
                ChiefArchive.NoRemote . fromMaybe ChiefArchive.LinkedWorktree <$> checkout
            Git.Unreadable why -> pure (ChiefArchive.Unreadable why)
    fetched (sha, number) = Git.fetchCommit sha (Git.PullHead number)

-- | What git answers in this worktree, or why it could not be entered or git not run.
gitIn ::
    (RoFileSystem :> es) =>
    AbsPath -> Eff es (Either Text a) -> Eff es (Either Text a)
gitIn path ask =
    try (FileSystem.inDirectory (absPathText path) ask)
        <&> either (\(e :: IOException) -> Left (tshow e)) id

-- | Every reason chief may not end the session, the first one's as the failure's own.
archiveRefused :: NonEmpty ChiefArchive.Refusal -> Failure
archiveRefused refusals =
    Showing
        { exit = BadInput
        , what = first'.what
        , why = first'.why
        , shown =
            foldMap (\more -> "also " <> more.what <> " - " <> more.why <> "\n") others
        , fixes = ChiefArchive.fixLines (sconcat ((.fixes) <$> said))
        }
  where
    said@(first' :| others) = ChiefArchive.worded <$> refusals

{- | @state chief close-issue@: the issue closed on GitHub, then its one public
line posted, in a repository an instruction in force names in chief's run. The
run is read under its lock, as another session may have taken it over since it
was found. An issue already closed succeeds and gets no line.
-}
chiefCloseIssue ::
    (Shell es) =>
    CloseIssue.Closing -> Eff es (Either Failure Text)
chiefCloseIssue closing = runErrorNoCallStack $ do
    run <- orStop =<< chiefRunHere
    orStop
        =<< onLog (\stamp loaded -> ([], stillChief stamp loaded *> mayClose loaded)) run
    issue <- issueAt closing.issue
    case issue.standing of
        CloseIssue.IsClosed -> pure (shown <> " is already closed: nothing posted\n")
        CloseIssue.InArchivedRepo ->
            refused
                "its repository is archived, so GitHub takes no change"
                "tell the user"
        CloseIssue.NoRightToClose ->
            refused
                "this GitHub account may not close it"
                "ask the user to close it, or to give this account the triage role"
        CloseIssue.CanClose -> do
            closeOnGitHub closing issue.id
            -- Before the comment: one that fails leaves the issue closed.
            noteActed (ChiefEvent.IssueClosed (CloseIssue.issueUrl closing.issue)) []
            postReason closing $> (shown <> " is closed, its reason posted\n")
  where
    repo = closing.issue.repo
    shown = CloseIssue.issueRefText closing.issue
    refused why = throwError . Failure BadInput shown why . pure
    mayClose loaded
        | any
            ((`CloseIssue.namedIn` repo) . verbatimText . (.text))
            (State.besidesMode loaded.state) =
            Right ()
        | otherwise = Left (repoNotNamed loaded.state.run repo)

-- | The issue closed for its reason, a duplicate's target read first.
closeOnGitHub ::
    (Error Failure :> es, Gh :> es) =>
    CloseIssue.Closing -> CloseIssue.IssueId -> Eff es ()
closeOnGitHub closing issue = do
    reason <-
        traverse
            (fmap (.id) . issueAt . CloseIssue.IssueRef closing.issue.repo)
            closing.reason
    try (Gh.graphql (CloseIssue.closeMutation issue reason)) >>= \case
        Left (Gh.GhOutage why) ->
            throwError
                ( outage
                    ("it may be closed, no comment posted: " <> Text.strip why)
                    (commentByHand closing "only if it is closed: else run the close again")
                )
        Right reply -> case CloseIssue.parseCloseReply reply of
            CloseIssue.Closed -> pure ()
            CloseIssue.NotClosed why ->
                throwError
                    (outage ("not closed: " <> why) "run it again once GitHub allows it")
  where
    outage why = Failure Outage (CloseIssue.issueRefText closing.issue) why . pure

-- | The one public line of a closed issue, posted.
postReason ::
    (Error Failure :> es, Gh :> es) => CloseIssue.Closing -> Eff es ()
postReason closing =
    Gh.restPost
        ( Rest.inRepo
            closing.issue.repo
            ("issues/" <> tshow closing.issue.number <> "/comments")
        )
        (Aeson.object ["body" Aeson..= CloseIssue.commentText closing.why])
        >>= \case
            Responded response
                | response.status.statusCode == 201 -> pure ()
                | otherwise ->
                    throwError
                        ( unposted
                            ("closed, comment not posted: HTTP " <> tshow response.status.statusCode)
                            "posts it"
                        )
            RestTimeout -> throwError (unheard "no reply in time")
            RestFailed why -> throwError (unheard (Text.strip why))
  where
    -- No reply is no proof that nothing was posted, and the line must never stand there twice.
    unheard why =
        unposted
            ("closed, comment perhaps not posted: " <> why)
            "only if the issue does not show it yet"
    unposted why =
        Failure Outage (CloseIssue.issueRefText closing.issue) why
            . pure
            . commentByHand closing

-- | The fix that posts the closed issue's line, and when to run it.
commentByHand :: CloseIssue.Closing -> Text -> Text
commentByHand closing when' =
    Text.unwords
        [ "gh issue comment"
        , tshow closing.issue.number
        , "--repo " <> Artifact.repoText closing.issue.repo
        , "--body " <> shellWord (CloseIssue.commentText closing.why)
        ]
        `commented` when'

-- | The issue GitHub has at this reference, else why it can be neither closed nor a duplicate's target.
issueAt ::
    (Error Failure :> es, Gh :> es) =>
    CloseIssue.IssueRef -> Eff es CloseIssue.Issue
issueAt ref =
    try (Gh.graphql (CloseIssue.issueQuery ref)) >>= \case
        Left (Gh.GhOutage why) -> throwError (unread why)
        Right reply -> either (throwError . unusable) pure (CloseIssue.parseIssue ref reply)
  where
    shown = CloseIssue.issueRefText ref
    refused why fix = Failure BadInput shown why (pure fix)
    unread why =
        Failure
            Outage
            shown
            ("not read, nothing closed: " <> Text.strip why)
            (pure "run it again once gh reads GitHub")
    unusable = \case
        CloseIssue.NoSuchRepo ->
            refused
                "GitHub shows this account no repository of that name, or it was renamed"
                "ask the user for the repository's name now"
        CloseIssue.NoSuchNumber -> refused "it does not exist" anIssue
        CloseIssue.IsPullRequest -> refused "it is a pull request, not an issue" anIssue
        CloseIssue.MovedTo home ->
            refused
                ("it moved to " <> Artifact.repoText home)
                "ask the user whether to close it there"
        CloseIssue.Unread why -> unread why
    anIssue =
        ("gh issue list --repo " <> Artifact.repoText ref.repo)
            `commented` "pick an issue's number"

-- | A repository no instruction in force names: only the user can name it.
repoNotNamed :: RunId -> Artifact.Repo -> Failure
repoNotNamed run repo =
    Failure
        BadInput
        ("repo " <> Artifact.repoText repo)
        ( "no instruction in force in run "
            <> runIdText run
            <> " names it: ask the user which repository, record the answer, then run this again"
        )
        ( pure
            ( "state record instructed permission '<the user's words, which name "
                <> Artifact.repoText repo
                <> ">'"
            )
        )

-- | A launch that names chief's own session as the launched agent's.
launchedItself :: AgentLaunch -> Maybe Building -> Failure
launchedItself launch building =
    Failure
        BadInput
        ("session " <> sessionText launch.session)
        "it is this session, chief's own, not the launched agent's"
        ( pure
            ( Text.unwords
                ( [ "state chief launched"
                  , "--repo " <> Artifact.repoText launch.repo
                  , "--worktree " <> shellWord (pathText launch.worktree)
                  , "--branch " <> shellWord (Artifact.branchText launch.branch)
                  , "--title " <> shellWord (nonBlankText launch.title)
                  , "--session " <> Commands.slot Commands.IdSlot
                  ]
                    <> foldMap itemFlags building
                )
                `commented` "the launched agent's session id"
            )
        )
  where
    itemFlags built =
        itemFlag "--roadmap-item " built.item
            : map (itemFlag "--base ") (toList built.bases)
    itemFlag flag item = flag <> shellWord (Roadmap.itemIdText item)

-- | A launch of a session the run already logged with another repo, worktree, branch, title or roadmap item.
launchedOtherwise :: RunId -> SessionId -> Failure
launchedOtherwise run session =
    Failure
        BadInput
        ("session " <> sessionText session)
        ("run " <> runIdText run <> " logged its launch with other facts")
        ( pure
            ( ("state dump " <> runIdText run)
                `commented` "its launched line, and its roadmap_item_building line if it has one: repeat those facts, or name the session launched now"
            )
        )

{- | @state chief start new@: a new agent's session, as the JSON object its
launcher starts it from, its worktree placed and locked. Every fact is read,
and every refusal made, before git makes anything. The launcher runs one start
at a time, as two at once could place one branch.
-}
chiefStartsNew :: (Shell es) => NewAgent -> Eff es (Either Failure Text)
chiefStartsNew agent = runErrorNoCallStack $ do
    _ <- orStop =<< chiefRunHere
    _ <- orStop =<< storedArtifact ask.brief
    base <- branchTyped "--base" agent.base
    branch <- branchTyped "--branch" agent.branch
    (mainCheckout, repo) <- orStop =<< repositoryAt asking ask.dir
    path <- FileSystem.resolved (ChiefStart.chiefWorktree mainCheckout branch)
    found <- inRepo (branchFound mainCheckout branch)
    there <- inRepo (atPath path)
    placed <- Log.lastAt (absPathText path)
    earlier <- launchedOn repo branch
    placing <-
        allowed branch path (ChiefStart.placeNew path found there placed earlier)
    case placing of
        ChiefStart.CutsBranch -> pure ()
        ChiefStart.ReusesLeftover -> atBase base branch path
    session <- newSession
    prompt <-
        orStop . Bifunctor.first (promptTooLong asking) $
            ChiefStart.newPrompt session repo base branch agent.lead ask.brief ask.goal
    inRepo . onWorktree path $ \at -> case placing of
        ChiefStart.CutsBranch ->
            Git.worktreePlace byChief at (Git.NewBranch Git.Cut {branch, base})
        ChiefStart.ReusesLeftover -> Git.worktreeLock byChief at
    pure
        (launchText session ask.title repo path prompt earlier branch Nothing Nothing)
  where
    ask = agent.ask
    asking = "chief start new --help"
    -- The leftover worktree is reused only while it stands at the base's tip.
    atBase base branch path = do
        tip <-
            orGitFailed ("--base " <> Artifact.branchText base)
                =<< inRepo (Git.originTip base)
        at <- FileSystem.inDirectory (absPathText path) Git.headSha
        allowed branch path (ChiefStart.leftoverAt base tip at)
    allowed ::
        (Error Failure :> es') =>
        Branch -> AbsPath -> Either ChiefStart.NewRefusal a -> Eff es' a
    allowed branch path =
        orStop . Bifunctor.first (newRefused asking ask.dir branch path)
    inRepo :: (RoFileSystem :> es') => Eff es' a -> Eff es' a
    inRepo = FileSystem.inDirectory (absPathText ask.dir)
    branchTyped option raw = maybe (throwError (noSuchName option raw)) pure =<< Git.branchNamed raw
    noSuchName option raw =
        startRefused asking (option <> " " <> raw) "git takes no such branch name"

{- | @state chief start round@: an engineer's session on an open PR's head
branch, as 'chiefStartsNew' prints one. Its worktree is reused while its
directory stands, else made anew.

A branch here that is behind origin stays so, in a new worktree too: moving
it could lose commits only it has, so the prompt tells the engineer to pull.

Known gap: an active root run whose own log does not read is passed over, so
a round can start on a PR it has.
-}
chiefStartsRound :: (Shell es) => Round -> Eff es (Either Failure Text)
chiefStartsRound asked = runErrorNoCallStack $ do
    _ <- orStop =<< chiefRunHere
    item <- traverse (orStop <=< itemOfPr asked.pr) asked.item
    _ <- orStop =<< storedArtifact ask.brief
    (mainCheckout, repo) <- orStop =<< repositoryAt roundHelp ask.dir
    branches <- roundBranches onPr asked.pr repo
    let branch = branches.head
    (path, placing) <- roundPlacing onPr ask.dir mainCheckout branch
    earlier <- launchedOn repo branch
    session <- newSession
    prompt <-
        orStop
            ( Bifunctor.first
                (promptTooLong roundHelp)
                ( ChiefStart.roundPrompt
                    session
                    repo
                    branches
                    (Artifact.prUrl asked.pr)
                    asked.fuel
                    ask.brief
                    ask.goal
                )
            )
    worktree <- inRepo (roundPlaced path branch placing)
    pure
        (launchText session ask.title repo worktree prompt earlier branch item Nothing)
  where
    ask = asked.ask
    onPr =
        StartOn
            { asking = roundHelp
            , subject = "--pr " <> urlText (Artifact.prUrl asked.pr)
            }
    inRepo :: (RoFileSystem :> es') => Eff es' a -> Eff es' a
    inRepo = FileSystem.inDirectory (absPathText ask.dir)

{- | @state chief start item@: an agent on the draft PR of a roadmap item, as
'chiefStartsNew' prints one. What the item builds on goes into the PR's branch
on GitHub before git places the worktree, so a start that ends in between is
finished by a rerun: GitHub answers that it holds those heads already.

It logs no launch and no building, as the session does not run yet: @state
chief launched@ logs both from the JSON.
-}
chiefStartsItem ::
    (Shell es) => ChiefStart.ItemStart -> Eff es (Either Failure Told)
chiefStartsItem asked =
    fmap (uncurry SaidWith)
        <$> onChiefsItem
            asked.item
            (\run item -> (,[]) <$> itemStarted asked run item)

{- | The start of this item's agent, as its launcher reads it. Every fact is
read, and every refusal made that can be, before the first merge on GitHub.
Only a conflict lets it go on with a head missing.
-}
itemStarted ::
    (Error Failure :> es, Shell es) =>
    ChiefStart.ItemStart -> Loaded -> Roadmap.Item -> Eff es Text
itemStarted asked run item = do
    ended <- Roadmap.endedStarts <$> startSessions roadmap
    atWork <- runAtWork ended (Roadmap.progressOf roadmap item.id)
    let allowed ::
            (Error Failure :> es') => Either RoadmapStart.StartRefusal a -> Eff es' a
        allowed = orStop . Bifunctor.first (startRefusal item atWork)
    startable <-
        maybe
            (throwError (itemRefused run (Work.Unknown item.id)))
            (allowed . RoadmapStart.mayStart item.pr)
            (Roadmap.standing ended roadmap item.id)
    lead <- orStop (Bifunctor.first otherFuel (itemLead item.role asked.fuel))
    title <-
        maybe (throwError (startRefused itemHelp subject Relay.titleRule)) pure $
            Relay.parseTitle ("Item " <> Roadmap.itemIdText item.id)
    _ <- orStop =<< storedArtifact item.brief
    (mainCheckout, repo) <- orStop =<< repositoryAt itemHelp asked.dir
    let onItem =
            StartOn
                { asking = itemHelp
                , subject = subject <> ", its PR " <> urlText (Artifact.prUrl startable.pr)
                }
    branches <- roundBranches onItem startable.pr repo
    shown <-
        orStop . Bifunctor.first (prUnread onItem.subject)
            =<< gitHubTells (RoadmapStart.shownQuery repo branches.head) RoadmapStart.parseShown
    leads <-
        allowed $
            RoadmapStart.leadOn
                shown.main.name
                branches
                item.role
    (path, placing) <- roundPlacing onItem asked.dir mainCheckout branches.head
    earlier <- launchedOn repo branches.head
    provenDead onItem.subject (ChiefStart.maybeLive earlier)
    planned <- withHidden onItem startable
    session <- newSession
    let building =
            ChiefStart.Building
                { item = item.id
                , bases = Map.keysSet (RoadmapStart.openHeads roadmap item)
                }
    _ <- orStop (takesBuilding session building)
    let promptWith conflicts =
            orStop . Bifunctor.first tooLong
                $ ChiefStart.itemPrompt
                    session
                    repo
                    branches
                    lead
                    item.brief
                    item.id
                    item.issues
                $ RoadmapStart.startLines
                    RoadmapStart.StartBrief
                        { conflicts
                        , pr = planned.pr
                        , branch = branches.head
                        , cause = planned.cause
                        , lead = leads
                        }
    -- One too long even with no conflict to name is refused before GitHub changes.
    _ <- promptWith []
    merged <-
        Merging.mergeAll
            (uncurry Gh.restPost . RoadmapStart.mergeOf shown.repo branches.head)
            (RoadmapStart.baseHeads shown.main.sha roadmap item)
    conflicts <- case merged of
        Merging.AllIn Merging.NewCommits -> pure []
        Merging.AllIn Merging.NothingNew ->
            [] <$ allowed (RoadmapStart.mayBringNothing roadmap item planned)
        Merging.ConflictAt first left -> pure (first : left)
        Merging.Stopped notDone -> stopsNotDone stopped notDone
    prompt <- promptWith conflicts
    worktree <-
        FileSystem.inDirectory
            (absPathText asked.dir)
            (roundPlaced path branches.head placing)
    pure
        . launchText session title repo worktree prompt earlier branches.head Nothing
        $ Just building
  where
    roadmap = run.state.roadmap
    -- The log judges the bases only once the session runs, after the merges.
    takesBuilding session building =
        Bifunctor.first (explainIn run.g run.state . State.RoadmapRefused) $
            Roadmap.decide
                (EventRef run.state.run (nextSeq run))
                (Roadmap.ItemBuilding building.item session building.bases)
                roadmap
    subject = "item " <> Roadmap.itemIdText item.id
    otherFuel fixed =
        startRefused
            itemHelp
            ("--fuel " <> fuelName asked.fuel)
            ( "the Fuel of a "
                <> Roadmap.roleText item.role
                <> " is always "
                <> fuelName fixed
            )
    tooLong size =
        startRefused
            "state roadmap change --help"
            subject
            (overLimit size <> ": name fewer issues on the item")
    stopped why =
        Failure Outage ("the start of " <> subject) why . pure $
            Text.unwords
                [ "chief start item"
                , shellWord (Roadmap.itemIdText item.id)
                , "--repo " <> shellWord (pathText asked.dir)
                , "--fuel " <> fuelName asked.fuel
                ]
                `commented` "it does only what is missing"

itemHelp :: Text
itemHelp = "chief start item --help"

{- | Refused unless each of these sessions is proven dead, as its launcher asks
again before the start: a merge would change the branch under a live agent.
-}
provenDead ::
    (Error Failure :> es, Sessions :> es) => Text -> [SessionId] -> Eff es ()
provenDead subject = traverse_ $ \session ->
    let named = "session " <> sessionText session
        refused why = throwError . Failure BadInput subject why . pure
        stillWorks =
            refused
                (named <> " still works on this")
                "message that session, or end it first"
     in sessionState session >>= \case
            Dead -> pure ()
            Idle -> stillWorks
            AtWork _ -> stillWorks
            CannotTell why ->
                refused
                    ("cannot tell whether " <> named <> " still works on this: " <> why)
                    "run the same command again"

-- | The start, for what the conflict the watch saw hides, if that is work for an agent.
withHidden ::
    (Environment :> es, Error Failure :> es, Gh :> es, RoFileSystem :> es) =>
    StartOn -> RoadmapStart.Planned -> Eff es RoadmapStart.Planned
withHidden on start
    | not (RoadmapStart.onlyConflicts start.cause) = pure start
    | otherwise = do
        named <- approverNamed
        reply <-
            orStop . Bifunctor.first (prUnread on.subject)
                =<< gitHubTells query.request (parsePulls query.numbers)
        case [ gatesBehindConflict named facts pull
             | PullsRead facts answers <- [reply]
             , (_, PullAnswer.Told pull) <- answers
             ] of
            [] -> throwError (roundRefused on ChiefStart.NoSuchPr)
            gated : _ ->
                -- Each earlier session is proven dead by now, and no live run holds the PR.
                pure $
                    RoadmapStart.behindConflict (seenAs (stateUnder NobodyAtWork gated)) start
  where
    query =
        NonEmpty.head (pullsQueries start.pr.repo (NonEmpty.singleton start.pr.number))

-- | The item's lead at this Fuel, or the one Fuel its role takes.
itemLead :: Roadmap.Role -> Fuel -> Either Fuel ChiefStart.Lead
itemLead role fuel = case ChiefStart.leadOf starts (Just fuel) of
    Left fixed
        | fixed == fuel -> ChiefStart.leadOf starts Nothing
        | otherwise -> Left fixed
    Right lead -> Right lead
  where
    starts = case role of
        Roadmap.Engineer -> ChiefStart.EngineerRole
        Roadmap.TenXEngineer -> ChiefStart.TenXRole

-- | The own run of the newest start that did not end, if it opened one that reads.
runAtWork ::
    (Log :> es) =>
    Map SessionId Roadmap.Ended -> Roadmap.Progress -> Eff es (Maybe RunId)
runAtWork ended = \case
    Roadmap.Landed _ -> pure Nothing
    Roadmap.Unmerged underway ->
        case find
            (`Map.notMember` ended)
            (map (.session) (Roadmap.allStarts underway.starts)) of
            Nothing -> pure Nothing
            Just session ->
                ownRunOf session <&> \case
                    Caller.OwnRun run -> Just run
                    Caller.OwnRunUnread -> Nothing
                    Caller.NoOwnRun -> Nothing

-- | Why the item gets no agent now, given the run still at work on it, if one is known.
startRefusal ::
    Roadmap.Item -> Maybe RunId -> RoadmapStart.StartRefusal -> Failure
startRefusal item atWork = \case
    RoadmapStart.StillAtWork ->
        refused
            "its agent is still at work"
            ( maybe
                ("chief sessions live" `commented` "find its session")
                reviveOnceDead
                atWork
            )
    RoadmapStart.ChecksStillRun ->
        refused
            "its PR's checks still run: start it once they ended"
            (onPr ("gh pr checks " <>))
    RoadmapStart.NeedsFirst needed ->
        refused ("it waits for " <> RoadmapStart.itemNames needed) seeRoadmap
    RoadmapStart.HasNoPr ->
        refused
            "it has no draft PR"
            ("chief roadmap draft " <> itemWord <> " --repo '<owner/name>'")
    RoadmapStart.ReadyToMerge ->
        refused
            "its PR can merge: nothing is left to build"
            (onPr ("chief merge " <>))
    RoadmapStart.IsParked parked ->
        refused
            ("it is parked: " <> parkedWhy parked)
            ("chief roadmap retry --help" `commented` "once what stopped it is gone")
    RoadmapStart.IsMerged -> refused "its PR is merged" seeRoadmap
    RoadmapStart.NothingToBring needed ->
        refused
            ( "its PR only conflicts with main, which goes in once "
                <> RoadmapStart.itemNames needed
                <> " merged: a start changes nothing until then"
            )
            seeRoadmap
    RoadmapStart.TargetsOther base defaultBranch ->
        refused
            ("its PR is to " <> Artifact.branchText base <> ", not to the default branch")
            ( onPr $ \url ->
                "gh pr edit "
                    <> url
                    <> " --base "
                    <> shellWord (Artifact.branchText defaultBranch)
            )
    RoadmapStart.NoEpicBranch branch ->
        refused
            ( "a 10x-engineer builds an epic, and its PR's branch "
                <> Artifact.branchText branch
                <> " names none, as epic-<name> does"
            )
            ("state roadmap change --help" `commented` "set a PR whose branch does")
  where
    refused why fix =
        Failure BadInput ("item " <> Roadmap.itemIdText item.id) why (pure fix)
    itemWord = shellWord (Roadmap.itemIdText item.id)
    seeRoadmap = "state roadmap" `commented` "where each item stands"
    onPr command = maybe seeRoadmap (command . urlText . Artifact.prUrl) item.pr
    parkedWhy = \case
        Roadmap.ByUserStep step -> "the user has to do this: " <> onOneLine (nonBlankText step)
        Roadmap.ByFailure (Roadmap.SaidFailed why) -> "it failed: " <> onOneLine (nonBlankText why)
        Roadmap.ByFailure Roadmap.ClosedUnmerged -> "its PR was closed without a merge"
        Roadmap.ByFailure Roadmap.OutOfStarts -> "too many starts ended with no finished PR"

-- | What a start on an open PR is of, as its refusals name it, and the help they point to.
data StartOn = StartOn {asking :: Text, subject :: Text}

-- | The branches of the PR, once GitHub shows it can take a round and no run at work holds it.
roundBranches ::
    (Error Failure :> es, Shell es) =>
    StartOn -> PrAddress -> Repo -> Eff es PrBranches
roundBranches on pr repo = do
    roundAllowed on (ChiefStart.ofRepository repo pr)
    branches <-
        roundAllowed on . ChiefStart.takesRound repo
            =<< orStop
            =<< prShown on.subject pr
    -- An active root alone can hold the PR, and only its log says so: to replay every root takes seconds.
    members <- traverse memberOf =<< Log.activeRoots
    roundAllowed
        on
        (ChiefStart.notHeld pr branches.head [root | Read root <- members])
    pure branches

-- | Where the worktree of the PR's head goes, in the repository of this directory, and how it gets there.
roundPlacing ::
    (Error Failure :> es, Shell es) =>
    StartOn ->
    AbsPath ->
    FilePath ->
    Branch ->
    Eff es (AbsPath, ChiefStart.RoundPlacing)
roundPlacing on dir mainCheckout branch = do
    path <- FileSystem.resolved (ChiefStart.chiefWorktree mainCheckout branch)
    (found, there) <-
        FileSystem.inDirectory (absPathText dir) $
            (,) <$> branchFound mainCheckout branch <*> atPath path
    working <- workingAt found
    (path,) <$> roundAllowed on (ChiefStart.placeRound path there found working)

{- | The root of the live run at the worktree that has the PR's branch: a run may
have it checked out before it logs the PR.
-}
workingAt :: (Log :> es) => ChiefStart.BranchFound -> Eff es (Maybe RunId)
workingAt = \case
    ChiefStart.StandingAt at -> traverse rootRun =<< liveAt (absPathText at)
    ChiefStart.GoneAt _ -> pure Nothing
    ChiefStart.InMainCheckout _ -> pure Nothing
    ChiefStart.InNoWorktree -> pure Nothing
    ChiefStart.NoBranch -> pure Nothing

-- | The round's worktree, git run in the repository: the one that stands locked, or a new one made at the path.
roundPlaced ::
    (Error Failure :> es, Git :> es) =>
    AbsPath -> Branch -> ChiefStart.RoundPlacing -> Eff es AbsPath
roundPlaced path branch = \case
    ChiefStart.Reuses at -> at <$ onWorktree at (Git.worktreeLock byChief)
    ChiefStart.Places -> made
    ChiefStart.Replaces gone -> do
        onWorktree gone (`Git.worktreeRemove` Git.RecordOnly)
        made
  where
    made =
        path
            <$ onWorktree
                path
                (\at -> Git.worktreePlace byChief at (Git.Existing (Git.OnBranch branch)))

roundAllowed ::
    (Error Failure :> es) =>
    StartOn -> Either ChiefStart.RoundRefusal a -> Eff es a
roundAllowed on = orStop . Bifunctor.first (roundRefused on)

roundHelp :: Text
roundHelp = "chief start round --help"

{- | @state chief start revive@: a new session for a run whose own is dead, as
'chiefStartsNew' prints one, in the worktree the run's log last names. It is
used as it stands, on whatever branch, or made anew at the same path. A run
chief closed is reopened first, unless another live run is at its worktree by
now. One that goes on is logged as revived. Either is refused if it changed by
now, and keeps @chief archive --dead@ off the run until the new session's own
@state init --resume@ takes the run over. Nothing else is logged.

Known gap: a run that changed meanwhile is refused after git's part, so its
worktree stays locked, or made anew, until an archive unlocks it.
-}
chiefStartsRevive :: (Shell es) => Revive -> Eff es (Either Failure Text)
chiefStartsRevive asked = runErrorNoCallStack $ do
    own <- orStop =<< chiefRunHere
    item <- traverse (orStop <=< itemOfRun reviveForm asked.run) asked.item
    logged <- orStop =<< wholeLog asked.run
    (_, state) <- orStop (replayed asked.run logged)
    revival <- reviveAllowed asked.run (ChiefStart.revivable own state logged)
    launched <- launchOfSession (NonEmpty.head logged).session
    at <- Clock.now
    named' <- traverse repositoryNamed asked.dir
    let (worktree, placedRepo) = revival.place
        known = placedRepo <|> (.repo) <$> launched
        branch = ((.branch) <$> state.drafted) <|> ((.branch) <$> launched)
    reviveUnheld asked.run worktree revival.from
    isWorktree worktree >>= \case
        True -> reviveStanding asked.run worktree known named'
        False -> reviveGone asked.run worktree known named' branch
    -- After every refusal above, as it opens the run and its questions again. A launch
    -- that fails after it leaves a run that merely goes on, which a revive again takes.
    goesOnAgain
        asked.run
        worktree
        (\run -> ChiefStart.unchangedSince own revival run.state run.logged)
        revival.from
    session <- newSession
    pure
        ( startText
            ChiefStart.Starting
                { session
                , title = revivedTitle state logged placedRepo launched at
                , worktree
                , prompt = ChiefStart.revivePrompt revival.flow asked.run
                , dead = [revival.leader]
                , item
                , kind = ChiefStart.TakesOver asked.run revival.successors
                }
        )

-- | The repository a revive names, by a directory in it.
data NamedRepo = NamedRepo
    { dir :: AbsPath
    , mainCheckout :: FilePath
    , repo :: Repo
    }

repositoryNamed ::
    (Error Failure :> es, Git :> es, RoFileSystem :> es) =>
    AbsPath -> Eff es NamedRepo
repositoryNamed dir =
    uncurry (NamedRepo dir) <$> (orStop =<< repositoryAt reviveHelp dir)

-- | The title its dead session was launched with, else one made of the run's log at this time.
revivedTitle ::
    RunState ->
    NonEmpty Envelope ->
    Maybe Repo ->
    Maybe AgentLaunch ->
    UTCTime ->
    Relay.Title
revivedTitle state logged placedRepo launched at =
    fromMaybe
        ( Relay.sessionTitle
            (runFlowName state.start.flow)
            state.start.notes
            ((.name) <$> placedRepo)
            state.run
            (utctDay at)
            (Relay.restarts (map (.event) (keptOf logged)))
        )
        (Relay.parseTitle . nonBlankText . (.title) =<< launched)

{- | Refused if another live run is at the worktree of a run to reopen. Before git
locks or makes anything, as a refusal must leave nothing behind. The reopen
judges it again under the store's lock.
-}
reviveUnheld ::
    (Error Failure :> es, Log :> es) =>
    RunId -> AbsPath -> ChiefStart.RevivedFrom -> Eff es ()
reviveUnheld run worktree = \case
    ChiefStart.FromActive -> pure ()
    ChiefStart.FromClosed -> do
        live <- heldAt (absPathText worktree)
        for_ (Place.heldBy run live) $
            throwError . placeRefused (revivedText run) . Place.HeldBy

{- | The standing worktree locked as it is. No repository has to be known: a
10x's run directory has none.
-}
reviveStanding ::
    (Error Failure :> es, Git :> es, Log :> es, RoFileSystem :> es) =>
    RunId -> AbsPath -> Maybe Repo -> Maybe NamedRepo -> Eff es ()
reviveStanding run worktree known named' =
    FileSystem.inDirectory (absPathText worktree) $ do
        for_ named' $ \other -> do
            origin <- originRepoHere
            for_ (known <|> origin) $ \repo ->
                reviveAllowed run (ChiefStart.reviveRepo (Just repo) other.repo)
        onWorktree worktree (Git.worktreeLock byChief)

-- | The gone worktree made anew in the repository named, which must be the run's.
reviveGone ::
    (Error Failure :> es, Git :> es, Log :> es, RoFileSystem :> es) =>
    RunId -> AbsPath -> Maybe Repo -> Maybe NamedRepo -> Maybe Branch -> Eff es ()
reviveGone run worktree known named' branch = do
    occupied <- FileSystem.exists (absPathText worktree)
    Monad.when occupied (reviveAllowed run (Left ChiefStart.NoWorktreeThere))
    other <- reviveAllowed run (maybe (Left ChiefStart.NeedsRepo) Right named')
    reviveAllowed run (ChiefStart.reviveRepo known other.repo)
    remade run other worktree branch

{- | The gone worktree made anew, on what git records it was on, else on the
branch the log names. The record comes first: it is where the worktree truly
was, and commits a detached HEAD alone held would else be left to git's garbage
collection.
-}
remade ::
    (Error Failure :> es, Git :> es, Log :> es, RoFileSystem :> es) =>
    RunId -> NamedRepo -> AbsPath -> Maybe Branch -> Eff es ()
remade run named' worktree branch = FileSystem.inDirectory (absPathText dir) $ do
    path <- FileSystem.resolved (absPathText worktree)
    headThere <- onWorktree path Git.worktreeRecord
    (holder, start) <- case headThere <|> (Git.OnBranch <$> branch) of
        Just (Git.OnBranch on) -> do
            holder <-
                reviveAllowed run . ChiefStart.dropsHolder on
                    =<< branchFound named'.mainCheckout on
            pure (holder, Git.Existing (Git.OnBranch on))
        Just at@(Git.Detached _) -> pure (Nothing, Git.Existing at)
        Nothing ->
            (Nothing,) . Git.AtOrigin
                <$> (orGitFailed "origin's default branch" =<< Git.defaultBranch)
    for_ (Set.fromList (toList holder <> (path <$ toList headThere))) $ \gone ->
        onWorktree gone (`Git.worktreeRemove` Git.RecordOnly)
    placed <- Git.worktreePlace byChief (absPathText path) start
    let refused = case headThere of
            Just (Git.Detached sha) -> commitUnnamed run dir path sha
            Just (Git.OnBranch on) -> branchUnnamed dir path on
            Nothing -> worktreeFailed path
    orStop (Bifunctor.first refused placed)
  where
    dir = named'.dir

{- | The run goes on, logged as revived, or reopened if chief closed it: refused
if this check of its log, read under the lock, refuses it.
-}
goesOnAgain ::
    (Error Failure :> es, Shell es) =>
    RunId ->
    AbsPath ->
    (Loaded -> Either ChiefStart.ReviveRefusal ()) ->
    ChiefStart.RevivedFrom ->
    Eff es ()
goesOnAgain run worktree unchanged = \case
    ChiefStart.FromActive -> reviveAllowed run =<< orStop =<< onLog revivedNow run
    ChiefStart.FromClosed ->
        Monad.void . reviveAllowed run
            =<< orStop
            =<< relocatedIf unchanged (revivedText run) run (Just "chief revived it") worktree
  where
    revivedNow stamp loaded = case unchanged loaded of
        Left refusal -> ([], Right (Left refusal))
        Right () -> fmap Right <$> loggedOnRun stamp loaded (SelfResumed Revived)

reviveAllowed ::
    (Error Failure :> es, Log :> es) =>
    RunId -> Either ChiefStart.ReviveRefusal a -> Eff es a
reviveAllowed run = either (throwError <=< reviveRefused reviveHelp run) pure

reviveHelp :: Text
reviveHelp = "chief start revive --help"

-- | The run as a refusal of its revival names it.
revivedText :: RunId -> Text
revivedText run = "run " <> runIdText run

{- | Why git placed no worktree at this commit, once its record of the gone one
there was dropped: the fixes name the commit again, as a retry reads no record.
-}
commitUnnamed :: RunId -> AbsPath -> AbsPath -> Sha -> Text -> Failure
commitUnnamed run dir path sha why =
    (worktreeFailed path (why <> dropped))
        { fixes =
            ( git (Text.unwords ["branch", kept, Artifact.shaText sha])
                `commented` "first, or git's garbage collection may take it"
            )
                :| [placedByHand dir path kept]
        }
  where
    dropped =
        "; git's record of the gone one is dropped, and it may have been all that named its commit "
            <> Artifact.shaText sha
    kept = "kept-" <> runIdText run
    git = gitCommandIn dir

{- | Why git placed no worktree on this branch, once its record of the gone one
there was dropped: the fix names the branch again, as a retry reads no record
and may start on another.
-}
branchUnnamed :: AbsPath -> AbsPath -> Branch -> Text -> Failure
branchUnnamed dir path branch why =
    (worktreeFailed path (why <> dropped))
        { fixes = placedByHand dir path (shellWord name) :| []
        }
  where
    dropped =
        "; git's record of the gone one is dropped, and it may have been all that named its branch "
            <> name
    name = Artifact.branchText branch

-- | The fix that places the worktree on this branch, a shell word, so that a retry finds it standing.
placedByHand :: AbsPath -> AbsPath -> Text -> Text
placedByHand dir path branch =
    gitCommandIn
        dir
        (Text.unwords ["worktree add", shellWord (pathText path), branch])
        `commented` "once what git says is fixed: then run the same command again"

-- | This git command as run in the directory from anywhere.
gitCommandIn :: AbsPath -> Text -> Text
gitCommandIn dir command = Text.unwords ["git -C", shellWord (pathText dir), command]

-- | The launch of this session, as a fleet run logged it last, if one did.
launchOfSession :: (Log :> es) => Maybe SessionId -> Eff es (Maybe AgentLaunch)
launchOfSession session =
    find ((== session) . Just . (.session)) . reverse <$> fleetLaunches

reviveRefused ::
    (Log :> es) => Text -> RunId -> ChiefStart.ReviveRefusal -> Eff es Failure
reviveRefused asking run = \case
    ChiefStart.IsCallers -> pure (ofRun "it is this session's own")
    ChiefStart.IsChildOf parent -> do
        root <- rootRun parent
        pure
            ( fixedBy
                ( "it is a child of run "
                    <> runIdText root
                    <> ", whose lead resumes it: revive that"
                )
                (reviveForm (runIdText root) Nothing)
            )
    ChiefStart.HasStopped stop ->
        pure
            ( fixedBy
                ("it stopped: " <> stopText (Event.Gave <$> stop))
                ( reopenInit run (Commands.slot Commands.WhySlot)
                    `commented` "only the user reopens it: ask first"
                )
            )
    ChiefStart.HasFinished ->
        pure
            ( fixedBy
                "it finished: start a new agent"
                ( "chief start round --help"
                    `commented` "a round if its PR is open, else chief start new"
                )
            )
    ChiefStart.ChangedMeanwhile ->
        pure
            ( fixedBy
                "it changed while this revived it, so its agent may be alive"
                (reviveOnceDead run)
            )
    ChiefStart.HasNoLead -> pure (ofRun "it is a review, which no lead resumes: start a new one")
    ChiefStart.LedByNone ->
        pure (ofRun "its log names no session, so none can be checked to be over")
    ChiefStart.NeedsRepo ->
        pure
            (ofRun "its worktree is gone: name a directory of its repository with --repo")
    ChiefStart.RepoUnknown ->
        pure (ofRun "neither its log nor its launch names its repository")
    ChiefStart.RunElsewhere repo ->
        pure
            ( ofRun
                ( "it is of "
                    <> Artifact.repoText repo
                    <> ", not of --repo's repository: name a directory of its own"
                )
            )
    ChiefStart.NoWorktreeThere ->
        pure
            (ofRun "something that is no worktree is at its worktree's path: move it away")
    ChiefStart.BranchLost branch ->
        pure
            ( ofRun
                ( "its worktree is gone, and its branch "
                    <> Artifact.branchText branch
                    <> " is neither here nor on origin: restore it, as its work may be lost"
                )
            )
    ChiefStart.BranchHeldAt branch holder ->
        pure
            ( ofRun
                ( "its worktree is gone, and its branch "
                    <> Artifact.branchText branch
                    <> " is checked out in the worktree "
                    <> pathText holder
                    <> ": switch that to another branch"
                )
            )
  where
    ofRun = startRefused asking ("run " <> runIdText run)
    fixedBy why fix = (ofRun why) {fixes = pure fix}

-- | The fix for a run whose session may live.
reviveOnceDead :: RunId -> Text
reviveOnceDead run = reviveForm (runIdText run) Nothing `commented` "when its session is dead"

-- | The PR as GitHub shows it, if it does; or that GitHub gave no answer that reads.
prShown ::
    (Gh :> es) =>
    Text -> PrAddress -> Eff es (Either Failure (Maybe ChiefStart.PullRequest))
prShown subject pr =
    Bifunctor.first (prUnread subject)
        <$> gitHubTells (ChiefStart.prQuery pr) ChiefStart.parsePullRequest

-- | That GitHub gave no answer that reads, and why.
prUnread :: Text -> Text -> Failure
prUnread subject why =
    Failure
        Outage
        subject
        why
        (pure "run the same command again once GitHub and gh work")

roundRefused :: StartOn -> ChiefStart.RoundRefusal -> Failure
roundRefused on = \case
    ChiefStart.PrElsewhere repo ->
        onPr
            ( "--repo is of "
                <> Artifact.repoText repo
                <> ": name a directory of the PR's repository"
            )
    ChiefStart.NoSuchPr -> onPr "GitHub shows no such PR"
    ChiefStart.PrIsClosed -> onPr "it is closed: a start needs an open PR"
    ChiefStart.PrIsMerged -> onPr "it is merged: a start needs an open PR"
    ChiefStart.HeadElsewhere at ->
        onPr
            ( "its head is in "
                <> maybe "a repository that is gone" Artifact.repoText at
                <> ": a start needs it in the PR's own repository"
            )
    ChiefStart.HeldByRun run ->
        heldBy
            run
            ("run " <> runIdText run <> " has it and is not over: message its session")
    ChiefStart.MaybeHeldBy run child ->
        heldBy run (maybeHeldText run child <> ": message its session")
    ChiefStart.InMain at ->
        onPr
            ( "its head is checked out in the main checkout "
                <> pathText at
                <> ": switch that to another branch"
            )
    ChiefStart.HeadMissing -> onPr "its head branch is neither here nor on origin"
    ChiefStart.PlaceTaken ->
        onPr
            "something else is at the path of its worktree, or git records one there: remove it"
  where
    onPr = startRefused on.asking on.subject
    heldBy run why =
        (onPr why)
            { fixes =
                pure (reviveOnceDead run)
            }

{- | @state chief admin@: the start of the one admin session, as the JSON
object its launcher starts it from. It logs nothing. Chief's run is read under
its lock, as 'chiefCloseIssue' reads it.
-}
chiefStartsAdmin ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es, Random :> es) =>
    ChiefAdmin.Ask -> Eff es (Either Failure Text)
chiefStartsAdmin ask = runErrorNoCallStack $ do
    run <- orStop =<< chiefRunHere
    session <- newSession
    start <-
        orStop =<< onLog (\stamp loaded -> ([], decided session stamp loaded)) run
    pure (jsonText (ChiefAdmin.startJson start) <> "\n")
  where
    decided session stamp loaded = do
        run <- stillChief stamp loaded
        Bifunctor.first
            adminRefused
            ( ChiefAdmin.admitted
                session
                run
                loaded.state.roadmap
                loaded.state.instructions
                ask
            )

adminRefused :: ChiefAdmin.Refusal -> Failure
adminRefused = \case
    ChiefAdmin.NotInForce order ->
        onOrder
            order
            "no instruction in force has this seq: name the user's line that asks for the session"
    ChiefAdmin.NoDeployAsked order ->
        onOrder
            order
            ( "the autonomous mode's line starts only a deploy of the roadmap: the prompt must end with exactly '"
                <> ChiefAdmin.deploySentence
                <> "'"
            )
    ChiefAdmin.NotDeploying order item ->
        onOrder
            order
            ( "the autonomous mode's line starts only a deploy the roadmap waits for: that of "
                <> Roadmap.itemIdText item
                <> " is not logged as requested, is live already, or is parked"
            )
    ChiefAdmin.TooLong tooLong ->
        startRefused
            "state chief admin --help"
            "the prompt"
            ( overLimit tooLong
                <> ": shorten it, or log the user's line that asks for the session alone"
            )
  where
    onOrder order why =
        Failure
            BadInput
            ("--order " <> eventRefText order)
            why
            ( pure
                ( "state record instructed permission '<the user's words that ask for it>'"
                    `commented` "only once the user said them: then --order its seq"
                )
            )

-- | The start of a launch on this branch, as its launcher reads it, by the earlier launches there.
launchText ::
    SessionId ->
    Relay.Title ->
    Repo ->
    AbsPath ->
    ChiefStart.Prompt ->
    [ChiefStart.Launched] ->
    Branch ->
    Maybe ItemKey ->
    Maybe Building ->
    Text
launchText session title repo worktree prompt earlier branch item building =
    startText
        ChiefStart.Starting
            { session
            , title
            , worktree
            , prompt
            , dead = ChiefStart.maybeLive earlier
            , item
            , kind = ChiefStart.Launch repo branch building
            }

-- | The start as the one JSON line its launcher reads.
startText :: ChiefStart.Starting -> Text
startText start = jsonText (ChiefStart.startingJson start) <> "\n"

-- | The main checkout of the repository a directory is in, and its GitHub repo.
repositoryAt ::
    (Git :> es, RoFileSystem :> es) =>
    Text -> AbsPath -> Eff es (Either Failure (FilePath, Repo))
repositoryAt asking dir =
    FileSystem.exists (absPathText dir) >>= \case
        False -> pure (refused "no such directory")
        True -> FileSystem.inDirectory (absPathText dir) $ do
            common <- Git.commonDir
            repo <- originRepoHere
            pure $ case (common, repo) of
                (Just gitDir, Just found)
                    | takeFileName gitDir == ".git" -> Right (takeDirectory gitDir, found)
                    | otherwise ->
                        refused "its repository has no main checkout to place a worktree under"
                (Nothing, _) -> refused "it is in no git repository"
                (Just _, Nothing) -> refused "its origin is no GitHub repository"
  where
    refused = Left . startRefused asking ("--repo " <> pathText dir)

{- | What each fleet run logged as launched on this branch, with the run its
session started: a leftover may be an earlier chief's.
-}
launchedOn :: (Log :> es) => Repo -> Branch -> Eff es [ChiefStart.Launched]
launchedOn repo branch =
    traverse withOwnRun . filter (ChiefStart.launchedTo repo branch)
        =<< fleetLaunches

withOwnRun :: (Log :> es) => AgentLaunch -> Eff es ChiefStart.Launched
withOwnRun launch = ChiefStart.Launched launch <$> ownRunOf launch.session

-- | The run this launched session started for itself, as its log tells.
ownRunOf :: (Log :> es) => SessionId -> Eff es Caller.OwnRun
ownRunOf session = Caller.ownRun session <$> firstEventsOf session

-- | The first event of each run the session started or bound, oldest first, as 'Caller.ownRun' takes them.
firstEventsOf ::
    (Log :> es) => SessionId -> Eff es [Either Log.Unread Envelope]
firstEventsOf session =
    catMaybes <$> (traverse Log.firstEvent =<< Log.ofSession session)

{- | What each fleet run logged as launched. A fleet run whose log does not
read is passed over, as one old broken log would else block every start.
-}
fleetLaunches :: (Log :> es) => Eff es [AgentLaunch]
fleetLaunches = do
    fleets <- Monad.filterM isFleet =<< Log.roots
    foldMap (launchesIn . toList) . rights <$> traverse wholeLog fleets

-- | Whether the run was started as a fleet run.
isFleet :: (Log :> es) => RunId -> Eff es Bool
isFleet run = any ((== Leads Fleet) . (.flow)) <$> startedAs run

launchesIn :: [Envelope] -> [AgentLaunch]
launchesIn = launches . map (.event) . fst . Fold.unvoided

newRefused ::
    Text -> AbsPath -> Branch -> AbsPath -> ChiefStart.NewRefusal -> Failure
newRefused asking dir branch path = \case
    ChiefStart.BranchTaken -> onBranch "it exists, here or on origin: name a new one"
    ChiefStart.BranchHeld holder ->
        onBranch
            ("it exists, in the worktree " <> pathText holder <> ": name a new one")
    ChiefStart.PathTaken ->
        onPath
            "something is there already, or git records a worktree there: name another branch"
    ChiefStart.RunStartedThere run ->
        onPath ("run " <> runIdText run <> " started there: name another branch")
    ChiefStart.MaybeStartedThere session ->
        onPath
            ( "a run of session "
                <> sessionText session
                <> ", launched there, does not read: upgrade state, or name another branch"
            )
    ChiefStart.NotAtBase base ->
        ( onPath
            ( "an earlier start left it, not at the tip of origin's "
                <> Artifact.branchText base
                <> ": name another branch, or remove it"
            )
        )
            { fixes =
                -- No @--force@ and no @-D@: git then says so where it holds work.
                pure
                    ( Text.intercalate
                        " && "
                        [ gitCommandIn dir ("worktree unlock " <> shellWord (pathText path))
                        , gitCommandIn dir ("worktree remove " <> shellWord (pathText path))
                        , gitCommandIn dir ("branch -d " <> shellWord (Artifact.branchText branch))
                        ]
                    )
            }
  where
    onBranch = startRefused asking ("--branch " <> Artifact.branchText branch)
    onPath = startRefused asking ("worktree " <> pathText path)

promptTooLong :: Text -> ChiefStart.PromptTooLong -> Failure
promptTooLong asking tooLong =
    startRefused
        asking
        "--goal"
        (overLimit tooLong <> ": shorten it and put the rest in the brief")

overLimit :: ChiefStart.PromptTooLong -> Text
overLimit (ChiefStart.PromptTooLong size) =
    "the prompt would be "
        <> tshow size
        <> " bytes, over "
        <> tshow ChiefStart.maxPromptBytes

-- | A refusal whose fix is this command's help.
startRefused :: Text -> Text -> Text -> Failure
startRefused asking what why = Failure BadInput what why (pure asking)

{- | Where git, run in the repository, finds the branch, and whether the
worktree it is in stands.
-}
branchFound ::
    (Error Failure :> es, Git :> es, RoFileSystem :> es) =>
    FilePath -> Branch -> Eff es ChiefStart.BranchFound
branchFound mainCheckout branch =
    Git.findBranch branch
        >>= orGitFailed ("branch " <> Artifact.branchText branch)
        >>= \case
            Git.Nowhere -> pure ChiefStart.NoBranch
            Git.NotCheckedOut -> pure ChiefStart.InNoWorktree
            Git.OnlyOnOrigin -> pure ChiefStart.InNoWorktree
            Git.InWorktree holder -> do
                mainAt <- FileSystem.resolved mainCheckout
                at <- FileSystem.resolved holder
                stands <- FileSystem.exists (absPathText at)
                pure $ case (at == mainAt, stands) of
                    (True, _) -> ChiefStart.InMainCheckout at
                    (False, True) -> ChiefStart.StandingAt at
                    (False, False) -> ChiefStart.GoneAt at

-- | What is at the path a new worktree would go to, git run in the repository.
atPath ::
    (Error Failure :> es, Git :> es, RoFileSystem :> es) =>
    AbsPath -> Eff es ChiefStart.AtPath
atPath path =
    FileSystem.exists (absPathText path) >>= \case
        True -> pure ChiefStart.Occupied
        False ->
            maybe ChiefStart.Free (const ChiefStart.Recorded)
                <$> onWorktree path Git.worktreeRecord

-- | What git gave for the worktree at this path, or the refusal that it failed there.
onWorktree ::
    (Error Failure :> es) =>
    AbsPath -> (FilePath -> Eff es (Either Text a)) -> Eff es a
onWorktree path run =
    orStop . Bifunctor.first (worktreeFailed path) =<< run (absPathText path)

-- | That git failed at the worktree at this path, and why.
worktreeFailed :: AbsPath -> Text -> Failure
worktreeFailed path = gitFailed ("worktree " <> pathText path)

-- | What git gave, or the refusal that it failed at this.
orGitFailed :: (Error Failure :> es) => Text -> Either Text a -> Eff es a
orGitFailed what = orStop . Bifunctor.first (gitFailed what)

-- | That git failed at this, and why.
gitFailed :: Text -> Text -> Failure
gitFailed what why =
    Failure
        Outage
        what
        why
        (pure "fix what git says, then run the same command again")

{- | The run this session leads as chief ('Caller.chiefRun'), read without the
lock. Each run's first event tells its flow, so only a fleet run's log is
loaded whole, and one whose first event does not read.
-}
chiefRunHere ::
    (Environment :> es, Log :> es) => Eff es (Either Failure RunId)
chiefRunHere = chiefRunOf =<< stateSession

-- | 'chiefRunHere' for this session.
chiefRunOf :: (Log :> es) => Maybe SessionId -> Eff es (Either Failure RunId)
chiefRunOf session = do
    candidates <- traverse candidate =<< maybe (pure []) Log.ofSession session
    pure (Bifunctor.first notChief (Caller.chiefRun session candidates))
  where
    candidate run =
        startedAs run
            >>= maybe (fleetRun run) pure . (>>= Caller.otherFlow run . (.flow))
    fleetRun run =
        wholeLog run <&> \logged ->
            either Caller.unreadable id $ do
                events <- logged
                (_, state) <- replayed run events
                pure (Caller.replayed state events)

{- | Why this session is not chief, and how it can be. A run is taken over by
@state init --resume@ run alone: its bind is read off its output.
-}
notChief :: Caller.NotChief Failure -> Failure
notChief = \case
    Caller.NoSession ->
        refused
            "no session"
            "STATE_SESSION names none, so no run is known to be this session's"
            (pure "run it from the agent session that leads the fleet run")
    Caller.NoFleetRun session others ->
        refused
            ("session " <> sessionText session)
            ( "it started or took over no fleet run"
                <> case others of
                    [] -> ""
                    _ : _ ->
                        ", only "
                            <> Text.intercalate
                                ", "
                                [ runIdText run <> " (" <> flowText (runFlowName flow) <> ")"
                                | (run, flow) <- others
                                ]
            )
            (resumeCleared :| [startOne])
    Caller.CannotTell unread -> unread
    Caller.NotUsers run ->
        ofRun run "another run or a caller started it, not the user" (pure startOne)
    Caller.RunOver run (Caller.Halted stop) ->
        ofRun
            run
            ("it stopped: " <> stopText stop)
            (pure (reopenInit run (Commands.slot Commands.WhySlot) `commented` "run alone"))
    Caller.RunOver run Caller.Finished -> ofRun run "it finished" (pure startOne)
    Caller.Unbound run ->
        ofRun
            run
            "no session took it over"
            (pure (resumeInit run `commented` "run alone"))
    Caller.LedBySession run other ->
        ofRun
            run
            ("session " <> sessionText other <> " leads it")
            (pure (resumeInit run `commented` "run alone, to take it over from that session"))
    Caller.LedBySubagent run agent ->
        ofRun
            run
            ("subagent " <> agent.agentIdText <> " of this session took it over")
            ( pure
                ( resumeInit run
                    `commented` "run alone in a new session: in this one it changes nothing"
                )
            )
  where
    refused = Failure BadInput
    ofRun run = refused ("run " <> runIdText run)
    resumeCleared =
        ("state init --resume " <> Commands.slot Commands.RunSlot)
            `commented` ( "run alone, when this session was cleared while it led one: find its id with "
                            <> fleetRunsQuery
                        )
    -- The log links no cleared session to the one it was, so the query lists every live fleet run.
    fleetRunsQuery =
        "state sql \"SELECT id, notes_dir FROM runs LEFT JOIN run_states ON run_id = id WHERE flow = '"
            <> flowText (runFlowName (Leads Fleet))
            <> "' AND coalesce(status, 'active') = 'active' ORDER BY created_at DESC\""
    startOne = ("/" <> leadSkillName (flowSkill Fleet)) `commented` "starts a fleet run"

{- | @state relay successor@: whether a successor session may take the
worktree's run on ("Processes.Handover.Logic.Relay"), and the launch or refusal
logged. A refusal exits 2, as does a run with no handover left to relay.
A launch names the successor's session ('Relay.sessionTitle') and the
directory it starts in ('successorDir').
-}
relaySuccessor ::
    (Shell es) => Steps -> LaunchSite -> Eff es (Either Failure Text)
relaySuccessor steps site = do
    relayed <- orNoRun <$> onRun relaying
    for relayed $ \((run, origin, worktree), text) ->
        (text <>) <$> successorDir run origin worktree
  where
    -- A refusal to relay is told, and what the relay decided is logged all the same.
    relaying stamp run =
        (*> ((starting,) <$> relayOutcome run.state.run title decided))
            <$> loggedAll
                stamp
                run
                [(Cli, SelfResumed step) | step <- Relay.relayLogged successor decided events]
      where
        starting = (run.state.run, Relay.origin events, worktreeOf started run.logged)
        events = keptEvents run
        decided = Relay.relay (State.standingOf run.state) (drainOf steps run.state) events
        started = run.state.start
        title =
            Relay.titleText
                . Relay.sessionTitle
                    (runFlowName started.flow)
                    started.notes
                    ((.name) <$> started.repo)
                    run.state.run
                    (utctDay stamp.ts)
        successor restart = Successor (title restart) site.tmux site.platform

{- | The line naming the directory a successor starts in, as
'Place.successorDir' decides it from what git finds at the run's origin,
the repo it names and the run's worktree. The relay's own worktree is
added where it starts there, or found from an earlier restart; where git
cannot add it, the run's worktree, as before there was one, and why.
-}
successorDir ::
    (Git :> es, RoFileSystem :> es) =>
    RunId -> Maybe AbsPath -> AbsPath -> Eff es Text
successorDir run launched worktree = do
    origin <-
        maybe (pure Place.NoOrigin) (\dir -> Place.originAt dir <$> topAt dir) launched
    repo <- maybe (pure Nothing) repoAt (Place.originRepo origin)
    common <- commonDirAt worktree
    case Place.successorDir run (Place.RunWorktree worktree common) origin repo of
        Place.AtOrigin dir -> pure (successorDirLine dir)
        Place.AtRunWorktree dir -> pure (successorDirLine dir)
        Place.AtRelay root dir ->
            FileSystem.inDirectory (absPathText root) $ do
                fetched <- relayBaseFetched dir
                added <- worktreeAdded dir =<< Git.commitAt relayBase
                pure . (fetched <>) $ case added of
                    Right () -> successorDirLine dir
                    Left notAdded ->
                        "relay worktree "
                            <> pathText dir
                            <> " not added: "
                            <> whyNotAdded relayBase notAdded
                            <> "\n"
                            <> successorDirLine worktree
  where
    successorDirLine dir = "successor dir: " <> pathText dir <> "\n"
    topAt dir = (absPath =<<) <$> toplevelAt (absPathText dir)
    repoAt root =
        isWorktree root >>= \case
            False -> pure Nothing
            True -> fmap (Place.Repo root) <$> commonDirAt root
    commonDirAt dir = fmap Place.CommonDir <$> gitAt (absPathText dir) Git.commonDir

{- | Origin's main fetched before the relay's own worktree is added, so it
starts at origin's latest; nothing for one that stands, which a restart
reuses as it is. Best effort: where the fetch fails, the worktree starts
at the local @origin/main@, and the line says so.
-}
relayBaseFetched :: (Git :> es, RoFileSystem :> es) => AbsPath -> Eff es Text
relayBaseFetched dir =
    isWorktree dir >>= \case
        True -> pure ""
        False ->
            Git.fetchBranch mainBranch <&> \case
                Right () -> ""
                Left why ->
                    "relay worktree "
                        <> pathText dir
                        <> " starts at the local "
                        <> Artifact.branchText relayBase
                        <> ", as its fetch failed: "
                        <> why
                        <> "\n"

-- | The branch of origin a relay's own worktree starts at, and chief's proof quotes.
mainBranch :: Branch
mainBranch = Branch "main"

-- | The commit a relay's own worktree starts at: origin's main as the last fetch left it ('relayBaseFetched').
relayBase :: Branch
relayBase = Branch ("origin/" <> Artifact.branchText mainBranch)

-- | What @state relay successor@ prints, or why it refuses.
relayOutcome ::
    RunId -> (Natural -> NonBlank) -> Relay.Relay -> Either Failure Text
relayOutcome run title = \case
    Relay.Relay n ->
        Right
            ( "relay: restart "
                <> tshow n
                <> " of run "
                <> runIdText run
                <> "\nsession name: "
                <> nonBlankText (title n)
                <> "\nresume with: "
                <> resumeInit run
                <> "\n"
            )
    Relay.NothingToRelay ->
        Left
            ( Failure
                BadInput
                ("no handover to relay in run " <> runIdText run)
                "a successor starts once per handover"
                ( pure
                    "state handover --reason context --summary \"<s>\" --next \"<step>\", then rerun"
                )
            )
    Relay.Refuse why ->
        Left
            ( uncurry
                (Failure BadInput ("no successor for run " <> runIdText run))
                (refusalOf why)
            )
  where
    refusalOf = \case
        StoppedRun ->
            ( "the run is stopped (state stop)"
            , pure ("the user resumes it by hand, if at all: " <> reopenInit run "\"<why>\"")
            )
        FinishedRun -> ("the run finished", pure "nothing to resume")
        AgentsAtWork ->
            ( "agents are at work: a fresh session would lose them"
            , pure "wait for their hand-backs, record them, then rerun"
            )
        RestartCap ->
            ( "the run restarted " <> tshow Relay.maxRestarts <> " times, the most it relays"
            , pure ("ask the user: they resume it by hand with " <> resumeInit run)
            )

{- | @state relay ended <run>@: the predecessor session ended, logged once per
successor launched. By the run's id: the predecessor's worktree may be gone
once it ended.
-}
relayEnded :: (Shell es) => RunId -> Eff es (Either Failure Text)
relayEnded named = orNoSuchRun named <$> onRunLog end named
  where
    end stamp run =
        fmap (endedText . fst)
            <$> loggedAll
                stamp
                run
                [(Cli, SelfResumed step) | step <- Relay.predecessorEnded (keptEvents run)]
    endedText = \case
        [] -> "no successor launched since the last predecessor ended: nothing recorded\n"
        written -> recordedLines written

{- | @state relay await bound|idle --seconds N@: polls the worktree's run
every 'relayPoll' until what the relay's end step waits for holds
('Relay.endWaitHolds'), exit 0, or the seconds run out, exit 1. It logs
nothing. Each poll takes the run's lock and releases it before it sleeps:
the sessions it waits on log meanwhile.
-}
relayAwait ::
    (Shell es) => Relay.EndWait -> Natural -> Eff es (Either Failure Told)
relayAwait wait seconds =
    runExceptT . poll . addUTCTime (fromIntegral seconds) =<< Clock.now
  where
    poll ends =
        ExceptT (orNoRun <$> onRun holding) >>= \case
            True -> pure (Said (held <> "\n"))
            False -> do
                at <- lift Clock.now
                if at >= ends
                    then pure (Unwatched (notYet <> " in " <> tshow seconds <> "s\n"))
                    else lift (Clock.sleep (min relayPoll (diffUTCTime ends at))) *> poll ends
    holding _ run = ([], Right (Relay.endWaitHolds wait (keptLines run)))
    (held, notYet) = case wait of
        Relay.Bound -> ("the successor bound the run", "the successor did not bind the run")
        Relay.Idle -> ("the predecessor's turn ended", "the predecessor's turn did not end")

-- | How long @state relay await@ sleeps between two polls of the run.
relayPoll :: NominalDiffTime
relayPoll = 1

{- | @state wake arm|ended|check@, on the run 'resumedRun' names: the
session's, else the worktree's. Arming logs @wake_armed@ in a live run; a run
over, or none, needs no sleeper and logs nothing. @ended@ logs nothing, as a
sleeper polls it: it names the span 'Wake.childEnded' finds, else exits 1. A
check logs its @wake_checked@ in any run, and wakes the lead when 'Wake.wake'
says so.
-}
wake :: (Shell es) => WakeStep -> Eff es (Either Failure Told)
wake step =
    runExceptT $
        ExceptT resumedRun >>= \case
            Nothing -> pure (Unwatched "no run here: no lead to wake\n")
            Just found -> ExceptT (ranOn found <$> onRunLog act found)
  where
    ranOn found = \case
        NoRun ->
            Right
                (Unwatched ("run " <> runIdText found <> " logged nothing: no lead to wake\n"))
        Ran result -> result
    act stamp run = case step of
        Arm -> case State.standingOf run.state of
            Lifecycle.RunActive -> logged stamp run (Observation.WakeArmed (quietOf stallAfter)) Said
            Lifecycle.RunStopped _ -> ([], Right (Unwatched (ended run "is stopped")))
            Lifecycle.RunFinished -> ([], Right (Unwatched (ended run "finished")))
        Poll -> ([], Right (polled run.state.run (Wake.childEnded run.logged)))
        Check ->
            let quiet = quietOf (Wake.quietFor stamp.ts run.logged)
                decision =
                    Wake.wake
                        stamp.ts
                        stallAfter
                        ( Wake.WakeInputs
                            (State.standingOf run.state)
                            (Advice.waitedOn run.state)
                            run.logged
                        )
             in logged stamp run (Observation.WakeChecked decision quiet) $ \line ->
                    case decision of
                        Observation.Woke reason -> Woken (Wake.reminder quiet reason <> "\n")
                        Observation.Slept _ -> Said line
    polled run = \case
        Just (SpanId spanSeq) -> Said ("span " <> tshow spanSeq <> " ended since the wake armed\n")
        Nothing ->
            Unwatched
                ( "run "
                    <> runIdText run
                    <> ": no span the lead spawned ended since the wake armed\n"
                )
    logged stamp run observation told =
        (told (Observation.observationLine observation <> "\n") <$)
            <$> loggedOnRun stamp run (Observed observation)
    ended run how = "run " <> runIdText run.state.run <> " " <> how <> ": no lead to wake\n"
    quietOf = Observation.Quiet . floor

{- | @state await@: polls the worktree's run while a reviewer's resume is
awaited ('Advice.awaitStep'), for at most 'awaitFor', then prints the next
step as @state next@ does, but for each RESUME: the lead sent those
before it awaits, so it awaits again ('Advice.resumesSent'). A resume
past its window is stopped first, a @reviewer_stopped@ per reviewer, so
that step sends its successor. Each poll takes the run's lock and releases
it before it sleeps: the resumed agent's hooks append its hand-back
meanwhile.
-}
awaitResumes :: (Shell es) => Steps -> Eff es (Either Failure Told)
awaitResumes steps = Clock.now >>= saying . runExceptT . poll . addUTCTime awaitFor
  where
    poll ends =
        ExceptT (orNoRun <$> onRun polled) >>= \case
            Just stopped -> (stopped <>) <$> next
            Nothing -> do
                at <- lift Clock.now
                if at >= ends
                    then next
                    else lift (Clock.sleep (min awaitPoll (diffUTCTime ends at))) *> poll ends
    next = ExceptT (nextStep steps Advice.resumesSent NextLines)
    polled stamp run = case Advice.awaitStep stamp.ts run.logged run.state of
        Advice.Landed -> ([], Right (Just ""))
        Advice.InWindow -> ([], Right Nothing)
        Advice.Expired slots ->
            fmap (Just . recordedLines . fst)
                <$> loggedAll
                    stamp
                    run
                    [(Cli, OfReview (ReviewerMoved slot ReviewerStopped)) | slot <- toList slots]

{- | @state next@: records what is due, then prints the next step's advice,
as 'shown' leaves it, or the ready list.
-}
nextStep ::
    (Shell es) =>
    Steps -> (Advice -> Advice) -> NextFormat -> Eff es (Either Failure Text)
nextStep steps shown format = do
    -- Read before the lock: GitHub may take its whole timeout.
    (facts, told) <- readFacts
    starts <- startsHere
    top <- either (const Nothing) Just <$> Git.toplevel
    tools <- harnessTools
    -- Next reads no registered file: what it decides comes from the fold.
    runExceptT $ do
        (gathered, gatherTold) <- ExceptT gatheredHere
        let shownAfter stamp written after = case format of
                NextLines ->
                    let (new, advice, out) =
                            adviceOf
                                steps
                                shown
                                facts
                                (told <> gatherTold <> chiefsHub starts after.state)
                                top
                                tools
                                stamp
                                after
                     in ( new
                        , Right
                            ( printed (recordedLines written)
                                <> out
                                <> printed (fuelSetText after)
                                <> printed (gatheredText advice.gathered)
                            )
                        )
                ReadyList ->
                    fmap (printed . (<> "\n") . jsonText) <$> readyOf steps facts stamp after
        ExceptT . fmap orNoRun . handingBack steps $ \stamp run -> case untaken stamp run of
            Just failure -> (eventsOnly [], Left failure)
            Nothing -> case loggedAll stamp run (map (Cli,) (stillAtGather run.state gathered)) of
                (logged, Left failure) -> (eventsOnly logged, Left failure)
                (logged, Right (written, after)) ->
                    Bifunctor.first (eventsOnly . (logged <>)) (shownAfter stamp written after)

{- | The sessions of the starts in the roadmap of chief's run here, read without
the lock. Any other run has no hub to show them, so its log is not replayed. A
log that does not replay has none: the locked read tells it.
-}
startsHere :: (Shell es) => Eff es (Map SessionId Roadmap.StartSession)
startsHere = runHere >>= maybe (pure mempty) startsOf
  where
    startsOf run =
        isFleet run >>= \case
            True ->
                either (const (pure mempty)) (startSessions . (.roadmap)) =<< replayedRun run
            False -> pure mempty

-- | Where chief's roadmap stands and what each item needs next, in chief's own run alone.
chiefsHub :: Map SessionId Roadmap.StartSession -> RunState -> [Text]
chiefsHub starts state
    | Fold.leadsFleet state =
        Roadmap.hubLines state.roadmap starts (State.autonomousNow state)
    | otherwise = []

{- | The longest one @state await@ blocks: under a typical agent shell's
foreground timeout, so the call returns in the foreground and the lead
calls it again.
-}
awaitFor :: NominalDiffTime
awaitFor = 100

-- | How long @state await@ sleeps between two polls of the run.
awaitPoll :: NominalDiffTime
awaitPoll = 5

-- | A handover refused for what its packet lacks: exit 2, a fix line per item.
incomplete :: NonEmpty Missing -> Failure
incomplete missing =
    Showing
        { exit = BadInput
        , what =
            "the packet lacks "
                <> Text.intercalate " and " (toList (missingName <$> missing))
        , why = "a fresh agent resumes from the packet alone"
        , shown = ""
        , fixes = missingFix <$> missing
        }
  where
    missingName = \case
        NoGoal -> "the run's goal"
        NoPlan _ -> "the plan file"

{- | @state artifact show <run:seq>@: the stored bytes of a file artifact,
once the store checked they hash to its key, or a URL artifact's URL. A file
whose bytes were not stored exits 3 and a line that is no artifact 4
(#552's Appendix B E). The bytes go out as stored, in no encoding.
-}
showArtifact :: (Shell es) => EventRef -> Eff es (Either Failure Text)
showArtifact ref =
    storedArtifact ref >>= traverse shown
  where
    shown = \case
        StoredUrl uri -> pure (uriText uri <> "\n")
        StoredFile (Blob bytes) -> Console.outBytes bytes $> ""

-- | What an artifact line's artifact reads as from the store alone.
data StoredArtifact = StoredUrl Uri | StoredFile Blob

{- | The artifact a line names, read from the store: any run's, from any
worktree. Refused as 'showArtifact' says.
-}
storedArtifact ::
    (Shell es) => EventRef -> Eff es (Either Failure StoredArtifact)
storedArtifact ref = Bifunctor.first refused <$> artifactOf ref
  where
    refused = \case
        LogUnread unread -> unreadRefusal ref.run unread
        NoArtifact why ->
            Failure
                NotAnArtifact
                ("artifact " <> eventRefText ref)
                why
                (pure "state resume")
        BytesUnstored file ->
            Failure
                NotStored
                (pathText file.path)
                ( digestText file.sha256
                    <> ", its bytes not stored: a transcript, or over the cap"
                )
                (pure ("read the file at " <> pathText file.path))

-- | Why a line gives no artifact to read.
data NoneStored
    = LogUnread Log.Unread
    | -- | The line is no artifact, or there is none, and why.
      NoArtifact Text
    | -- | The file was logged by its path and digest alone.
      BytesUnstored FileRef

artifactOf ::
    (Shell es) => EventRef -> Eff es (Either NoneStored StoredArtifact)
artifactOf ref = runExceptT $ do
    stored <- ExceptT (Bifunctor.first LogUnread <$> storedLine ref)
    artifact <- except . Bifunctor.first NoArtifact $ case stored of
        NoSuchRun -> Left "no such run in the run store"
        NoSuchLine -> Left "the run has no such line"
        StoredLine line ->
            maybe
                (Left ("it is a " <> eventType line.event <> " line"))
                Right
                ( listToMaybe
                    [artifact | OfNote (ArtifactLogged artifact _ _ _ _) <- [line.event]]
                )
    case artifact of
        Url _ uri -> pure (StoredUrl uri)
        File file ->
            ExceptT $
                maybe (Left (BytesUnstored file.ref)) (Right . StoredFile)
                    <$> Log.blob file.ref.sha256

{- | @state tasks@: the worktree's run's reviewers, then a line per child
run in the store, with how long ago it last logged an event. Only a child
whose agent ended with no hand-back gets resume advice: the store links no
other's agent to its run.
-}
tasks :: (Shell es) => Eff es (Either Failure Text)
tasks = do
    time <- Clock.now
    runExceptT $ do
        state <- ExceptT (orNoRun <$> onRun (\_ run -> ([], Right run.state)))
        children <- lift (Log.children state.run)
        lines' <- lift (traverse (childLine time state.start) children)
        pure . Text.unlines $
            ("notes " <> Text.pack state.start.notes)
                : map ("reviewer " <>) (View.reviewerLines state)
                    <> lines'
  where
    childLine time start child =
        either (\failure -> "child " <> runIdText child <> ": " <> failure.why) id
            <$> onLog
                ( \_ run ->
                    ( []
                    , Right
                        (childTold start (View.minutesSince time (NonEmpty.last run.logged).ts) run.state)
                    )
                )
                child

{- | A child run's line in @state tasks@, its last event this long ago: under
the parent's start, the resume advice of one whose agent ended first.
-}
childTold :: Start -> Text -> RunState -> Text
childTold parent since child = case (State.over child, child.agentEnded) of
    (True, _) -> line <> " over at " <> at
    (False, Nothing) -> line <> " at " <> at
    (False, Just _) ->
        line
            <> " stopped, no hand-back at "
            <> at
            <> "\n  "
            <> deliver
                Map.empty
                parent
                ( Advice.resumeFresh
                    child.run
                    "stopped, no hand-back"
                    (Role.role flow).name
                    ("from its notes " <> Text.pack child.start.notes)
                )
  where
    flow = runFlowName child.start.flow
    line = "child " <> runIdText child.run <> " " <> flowText flow
    at = stateNameText (askedAt child) <> ", last event " <> since <> " ago"

{- | @state dump <run>@: the run's rows as stored, one JSON Lines line each in
seq order, read in one statement without the lock. A row of any type or
version prints, so dump never fails on a row.
-}
dump :: (Log :> es) => RunId -> Eff es (Either Failure Text)
dump run =
    Log.rows run <&> \case
        [] -> Left (noSuchRun run)
        lines' -> Right (dumpText lines')

-- | The rows as @state dump@ prints them: one line each.
dumpText :: [Text] -> Text
dumpText = foldMap (<> "\n")

noSuchRun :: RunId -> Failure
noSuchRun run =
    Failure
        BadInput
        ("run " <> runIdText run)
        "no such run in the run store"
        (pure "state show names the worktree's run")

{- | @state resume [<run>] [--until <seq>]@: the packet a fresh agent takes
the run up from ("App.Resume"), of the run named, else the run the
session (@STATE_SESSION@) is bound to, else the worktree's. Read in one
statement without the lock, and cut at @--until@ before any line is read: a
line this state cannot read refuses the packet only when the cut keeps it.
Each child run's notes dir is read from its first line alone, so a child's
unreadable line refuses nothing here.
-}
resumePacket ::
    (Shell es) => Maybe RunId -> Maybe Until -> Eff es (Either Failure Text)
resumePacket named k = runExceptT $ do
    run <-
        maybe (except . maybe (Left noRun) Right =<< ExceptT resumedRun) pure named
    stored <-
        ExceptT
            (Bifunctor.first (unreadRefusal run) <$> Log.readUntil run ((.seq) <$> k))
    logged <- except (maybe (Left (noSuchRun run)) Right (nonEmpty stored.events))
    (_, state) <- except (replayed run logged)
    beside <- lift (besideOf state logged)
    dumped <- maybe id (take . fromIntegral . (.seq)) k <$> lift (Log.rows run)
    pure (Resume.packet (packetInput beside dumped state logged))

{- | What a packet reads beside its log: each child run's notes dir, from its
first line, and the stored bytes of the core files, under their keys.
-}
data Beside = Beside {notesDirs :: Map RunId FilePath, blobs :: Map Sha256 Blob}

besideOf :: (Shell es) => RunState -> NonEmpty Envelope -> Eff es Beside
besideOf state logged = do
    notesDirs <-
        found
            (\child -> fmap ((child,) . (.notes)) <$> startedAs child)
            [c.child.run | fan <- Map.elems state.fans, c <- fan.children]
    blobs <-
        found
            (\(_, file) -> fmap (file.ref.sha256,) <$> Log.blob file.ref.sha256)
            (Resume.coreFiles state logged)
    pure Beside {notesDirs, blobs}
  where
    found read' = fmap (Map.fromList . catMaybes) . traverse read'

{- | 'besideOf' the worktree's run, and its rows as @state dump@ prints them,
read before the lock: none with no run, whose handover the lock refuses.
-}
besideHere :: (Shell es) => Eff es (Beside, [Text])
besideHere =
    onRun (\_ run -> ([], Right run)) >>= \case
        Ran (Right run) ->
            (,) <$> besideOf run.state run.logged <*> Log.rows run.state.run
        Ran (Left _) -> pure (Beside mempty mempty, [])
        NoRun -> pure (Beside mempty mempty, [])

{- | The packet's input over this log and these rows: each core file prints
the bytes stored under its key, if read.
-}
packetInput :: Beside -> [Text] -> RunState -> NonEmpty Envelope -> Resume.Input
packetInput beside rows state logged =
    Resume.Input
        { state
        , logged
        , notesDirs = beside.notesDirs
        , bodies =
            Map.fromList
                [ (n, blob)
                | (n, file) <- Resume.coreFiles state logged
                , Just blob <- [Map.lookup file.ref.sha256 beside.blobs]
                ]
        , logBytes = utf8Bytes (dumpText rows)
        }

-- | The run the session is bound to, else the worktree's run, if any.
resumedRun :: (Shell es) => Eff es (Either Failure (Maybe RunId))
resumedRun =
    stateSession
        >>= (`slotFor` Main)
        >>= slotBinding
        >>= \case
            Just run -> pure (Right (Just run))
            Nothing -> worktreeHere >>= traverse runAt

-- | What a command appends, and what it prints from the state reached and the lines written.
data Plan = Plan {events :: [Event], say :: RunState -> [Written] -> Output}

-- | What a command prints, the hand-back it delivers, and the answer it writes down, if any.
data Output = Output {text :: Text, handback :: Maybe Text, down :: Maybe Down}

instance Semigroup Output where
    Output a first firstDown <> Output b second secondDown = Output (a <> b) (first <|> second) (firstDown <|> secondDown)

instance Monoid Output where
    mempty = Output "" Nothing Nothing

-- | Text that delivers no hand-back.
printed :: Text -> Output
printed text = Output text Nothing Nothing

-- | The line naming the question a command asked.
askedLine :: Question -> Output
askedLine question = printed ("asked " <> qidText question.qid <> "\n")

{- | The answer to the question, written down to the child that asked it, if
one did: the asker read before the answer closed it, the answer after.
-}
writtenDown :: RunState -> RunState -> QId -> Output
writtenDown before after qid = Output "" Nothing (downOf before after qid)

-- | A line per event written, then the command to run next, delivering no hand-back.
recorded :: [Written] -> Output
recorded written = printed (recordedLines written <> nextLine)

{- | An epic's row once it moved, then what comes next: an epic opened
comes before the breakdown that builds on it; one made ready lists its
tasks, as its PR holds their work.
-}
epicMoved :: RunState -> EpicName -> EpicMove -> Text
epicMoved after epic move =
    foldMap
        (\found -> "epic " <> epicRow epic found <> "\n")
        (Map.lookup epic after.epics)
        <> case move of
            Opens _ _ ->
                "next: state task add <id> <title> --base on_epic:"
                    <> epicNameText epic
                    <> " --branch <branch> --fuel <fuel>, once per task built on it\n"
            Readies _ -> "tasks on it: " <> onIt <> "\n" <> nextLine
            Merges -> nextLine
  where
    onIt = case [ taskIdText task.id
                | fan <- Map.elems after.fans
                , task <- Work.nodesOf Task.kind fan
                , task.base == OnEpic epic
                ] of
        [] -> "none"
        ids -> Text.unwords ids

{- | What a recording prints: a task's head as its row, @task t4 head
<sha>@; a requirement's edit, where the requirement stands after it, then
a line per event it wrote; a gap, its line, then each open gap it may
repeat ('similar') with the link that names it its root; any other, a line
per event it wrote. Then the command to run next.
-}
recordedAs ::
    RunState -> (GapDraft -> [Scored]) -> Recording -> [Written] -> Output
recordedAs after alike recording written = case recording of
    HeadOf task sha ->
        printed
            ("task " <> taskIdText task <> " head " <> shaText sha <> "\n" <> nextLine)
    Plain _ -> requirementsEdited after written <> recorded written
    AddsRequirement _ -> requirementsEdited after written <> recorded written
    Judging _ _ -> recorded written
    JoinsFix _ -> recorded written
    Triaging {} -> recorded written
    Picking {} -> recorded written
    AtHead _ -> recorded written
    NamesFile {} -> recorded written
    Filing draft ->
        printed
            ( recordedLines written
                <> foldMap (\new -> foldMap (similarLines new) (alike draft)) (filedRef written)
                <> nextLine
            )
    OnTask _ _ -> recorded written
    OnChild _ _ -> recorded written
    AddsTask _ -> recorded written
    ChangesTask _ _ -> recorded written
    OnTasks _ _ -> recorded written
    NeedDone _ _ -> recorded written
    MovesTask _ _ -> recorded written
    AddsSlice {} -> recorded written
    ChangesSlice {} -> recorded written
    MovesSlice _ _ -> recorded written

{- | Each requirement these lines edit, as it stands after them: @R1 (v2):
<text>@ or @R1 dropped@, so the lead learns the id an add took.
-}
requirementsEdited :: RunState -> [Written] -> Output
requirementsEdited after =
    printed . foldMap standing . foldMap (editedBy . (.envelope.event))
  where
    standing = foldMap (<> "\n") . Requirement.statusLine after.requirements
    editedBy event =
        [rid | OfRequirement (RequirementAdded rid _) <- [event]]
            <> [rid | OfRequirement (RequirementChanged rid _) <- [event]]
            <> [rid | OfRequirement (RequirementDropped rid) <- [event]]

-- | What every write that prints no advice of its own says to run next.
nextLine :: Text
nextLine = "next: state next\n"

-- | The gap these lines logged, if they logged one.
filedRef :: [Written] -> Maybe EventRef
filedRef written =
    listToMaybe
        [ EventRef w.envelope.run w.envelope.seq
        | w <- written
        , OfGap (Event.Gapped _) <- [w.envelope.event]
        ]

{- | An open gap the new one may repeat, @similar: <run:seq> <score> <text>@,
and the link that makes it the new gap's root.
-}
similarLines :: EventRef -> Scored -> Text
similarLines new scored =
    "similar: "
        <> eventRefText scored.root.ref
        <> " "
        <> scoreText scored.score
        <> " "
        <> Gap.gapTextText scored.root.text
        <> "\nfix: "
        <> gapSameLine new scored.root.ref
        <> "\n"

-- | A score in [0, 1] with two decimals, rounded half to even, as @0.25@.
scoreText :: Rational -> Text
scoreText score = tshow whole <> "." <> Text.justifyRight 2 '0' (tshow hundredths)
  where
    (whole, hundredths) = (round (score * 100) :: Integer) `divMod` 100

-- | A slice's move that holds already, recorded by the hook and the lead both: it logs nothing.
sliceAlready :: SliceId -> SliceMove -> Plan
sliceAlready slice move = heldAlready (Slice.sliceText slice <> " " <> sliceMoveText move)

-- | A move, spelled so, that holds already: nothing is logged, and the lead runs @state next@.
heldAlready :: Text -> Plan
heldAlready move =
    Plan [] (\_ _ -> printed (move <> " already: nothing written\n" <> nextLine))

{- | A reviewer's move that holds already, recorded by a hook and the lead
both: it logs nothing. A hand-back holds once no worker runs: the recorded
one's word may differ from this one's, so it names neither. When the
recorded one was rejected, its reason is given (the slot's latest, from
'ReviewLog.rejected'), and the lead's way on is the retry @state next@ names.
-}
reviewerAlready ::
    Map Review.Slot NonBlank -> Review.Slot -> ReviewerMove -> Plan
reviewerAlready rejected reviewer move = case (move, Map.lookup reviewer rejected) of
    (ReviewerSent, _) -> heldAlready (named "spawned")
    (ReviewerStopped, _) -> heldAlready (named "has no worker running to stop")
    (ReviewerHandedBack _ _, Nothing) -> heldAlready (named "has no worker running, its hand-back recorded")
    (ReviewerHandedBack _ _, Just why) ->
        Plan
            []
            ( \_ _ ->
                printed
                    ( named "has no worker running, its last hand-back rejected: "
                        <> Artifact.nonBlankText why
                        <> "\nspawn the retry state next names, never pipe it again: nothing written\n"
                        <> nextLine
                    )
            )
  where
    named what = "reviewer " <> slotText reviewer <> " " <> what

{- | The findings the lead raises from a concern, read strictly
('findingBlocks'), each naming it, as 'ReviewLog.raiseFrom' places them,
each followed by the kernel's drop of it, if any ('Attempt.kernelDrop').
Refused, writing nothing, for blocks that do not all read, and as
'ReviewLog.raiseFrom' refuses.
-}
raisedFrom ::
    RunFlow -> ReviewLog.ReviewLog -> ConcernId -> Text -> Either Unplanned Plan
raisedFrom flow review cid input = do
    findings <- Bifunctor.first (Told . unreadable) (findingBlocks diffPaths input)
    raises <-
        Bifunctor.first
            (Refusing . FoldRefused . State.ReviewRefused)
            (ReviewLog.raiseFrom cid findings review)
    Right (Plan (foldMap logged raises) (const recorded))
  where
    unreadable why =
        Failure
            BadInput
            ("the findings of " <> concernIdText cid)
            why
            (pure (concernRaiseCommand (concernIdText cid)))
    logged (raise, finding) =
        OfReview (FindingRaised raise finding)
            : toList
                ( Attempt.kernelDrop
                    flow
                    (ReviewLog.gatheredHunks review)
                    finding.id
                    finding.location
                )
    diffPaths = Set.fromList (map (.path) (ReviewLog.diffFiles review))

{- | Why a @review_plan.done@ planting these reviewers is refused: its plan
of shards breaks a law ('ReviewLog.planHolds'), a review with no parent
has no live requirement to judge, its plants leave more live reviewers
than the cap at the run's Fuel, or a skeptic's cause has no reviewer to
answer for it among the slots planted so far and these plants.
-}
planRefusal ::
    RequirementsAt a -> RunState -> Fold.Plants -> Maybe CommandRefusal
planRefusal reviewing state plants = case ReviewLog.planHolds state.review of
    Left broken -> Just (FoldRefused (State.ReviewRefused broken))
    Right ()
        | OwnLog <- reviewing
        , null (Requirement.live state.requirements) ->
            Just NoRequirement
        | otherwise ->
            ( (`ReviewersPastCap` plants.shardsFit)
                <$> Reviewer.pastCap
                    (State.fuelOf state)
                    (Edits.slotEdits plants.events)
                    state.reviewers
            )
                <|> unownedAt reviewPlanDone state planted
  where
    planted =
        Set.fromList
            ( Reviewer.liveSlots state.reviewers
                <> [Review.placedSlot placed | OfReview (ReviewerPlanted placed) <- plants.events]
            )

{- | Why a pr-review's @owners.done@ is refused: a skeptic's cause, listed
at the risk notes after the plan, has no owner among the slots the plan
planted.
-}
ownersRefusal :: RunState -> Event -> Maybe CommandRefusal
ownersRefusal state = \case
    Took scope took
        | Event.tookEvent scope took == ownersDone ->
            unownedAt ownersDone state (Set.fromList (Reviewer.liveSlots state.reviewers))
        | otherwise -> Nothing
    OfEngine Event.Started {} -> Nothing
    OfEngine Event.Extended {} -> Nothing
    OfGap Event.Gapped {} -> Nothing
    OfEngine Event.Stopped {} -> Nothing
    OfEngine Event.Reopened {} -> Nothing
    OfEngine Event.Overridden {} -> Nothing
    OfEngine Event.Refused {} -> Nothing
    OfQuestion Event.Asked {} -> Nothing
    OfQuestion Event.RetaggedSecurity {} -> Nothing
    OfQuestion Event.RuledOn {} -> Nothing
    OfQuestion Event.Forwarded {} -> Nothing
    OfQuestion Event.Answered {} -> Nothing
    OfQuestion Event.QuestionParked {} -> Nothing
    OfWorkgraph Event.Spawning {} -> Nothing
    OfWorkgraph Event.Spawned {} -> Nothing
    OfWorkgraph Event.Resumed {} -> Nothing
    OfWorkgraph Event.Gone {} -> Nothing
    OfWorkgraph Event.HandedBack {} -> Nothing
    OfWorkgraph Event.TaskMoved {} -> Nothing
    OfWorkgraph Event.Held {} -> Nothing
    OfWorkgraph Event.ActedOn {} -> Nothing
    OfWorkgraph Event.TaskAdded {} -> Nothing
    OfWorkgraph Event.TaskChanged {} -> Nothing
    OfWorkgraph Event.TaskDropped {} -> Nothing
    OfEngine Event.Restarted {} -> Nothing
    OfEngine Event.WorkerHandedBack {} -> Nothing
    OfEngine Event.AgentEnded {} -> Nothing
    OfEngine Event.Voided {} -> Nothing
    OfEngine Event.WorktreeMoved {} -> Nothing
    OfNote Event.ArtifactLogged {} -> Nothing
    OfNote Event.Noted {} -> Nothing
    OfNote Event.Retiered {} -> Nothing
    Event.HandedOver {} -> Nothing
    OfEngine Event.SessionStarted {} -> Nothing
    OfGap Event.GapMoved {} -> Nothing
    OfGap Event.GapSourced {} -> Nothing
    OfGap Event.GapSame {} -> Nothing
    OfEngine Event.SpanStarted {} -> Nothing
    OfEngine Event.SpanEnded {} -> Nothing
    OfEngine Event.SpanBound {} -> Nothing
    OfWorkgraph Event.EpicMoved {} -> Nothing
    OfWorkgraph Event.TaskHead {} -> Nothing
    OfWorkgraph Event.TaskBaseChanged {} -> Nothing
    OfNote Event.Instructed {} -> Nothing
    OfEngine Event.Launched {} -> Nothing
    OfQuestion Event.UserNeeded {} -> Nothing
    OfQuestion Event.UserNeededDone {} -> Nothing
    OfNote Event.StopgapSet {} -> Nothing
    OfNote Event.StopgapUnset {} -> Nothing
    OfWorkgraph Event.SliceAdded {} -> Nothing
    OfWorkgraph Event.SliceChanged {} -> Nothing
    OfWorkgraph Event.SliceDropped {} -> Nothing
    OfWorkgraph Event.SliceMoved {} -> Nothing
    OfRequirement Event.RequirementAdded {} -> Nothing
    OfRequirement Event.RequirementChanged {} -> Nothing
    OfRequirement Event.RequirementDropped {} -> Nothing
    OfFeedback Event.FedBack {} -> Nothing
    OfReview Event.ReviewerMoved {} -> Nothing
    OfReview Event.ReviewerPlanted {} -> Nothing
    OfReview Event.ReviewerDropped {} -> Nothing
    OfReview Event.ReviewGathered {} -> Nothing
    OfReview Event.CausesListed {} -> Nothing
    OfReview Event.CauseOwned {} -> Nothing
    OfReview Event.ShardPlanned {} -> Nothing
    OfReview Event.ShardDropped {} -> Nothing
    OfReview Event.FileDeferred {} -> Nothing
    OfReview Event.FileReviewed {} -> Nothing
    OfReview Event.ConcernDropped {} -> Nothing
    OfReview Event.FindingRaised {} -> Nothing
    OfReview Event.FindingTriaged {} -> Nothing
    OfReview Event.FindingVerified {} -> Nothing
    OfReview Event.VerifierPlanted {} -> Nothing
    OfReview Event.VerifiersPastCap {} -> Nothing
    OfReview Event.RequirementJudged {} -> Nothing
    Event.Observed {} -> Nothing
    Event.SelfResumed {} -> Nothing
    Event.Chief {} -> Nothing
    Event.Roadmap {} -> Nothing

{- | The causes the step's end @done@ leaves with no owner among @planted@,
and each planted slot on a lane they name, with the shards it reads.
-}
unownedAt :: EventName -> RunState -> Set Review.Slot -> Maybe CommandRefusal
unownedAt done state planted =
    (\unowned -> UnownedCauses done unowned (sameLane unowned))
        <$> nonEmpty
            ( Cause.unownedCauses
                (Cause.causes state.review.causes)
                state.review.owners
                planted
            )
  where
    -- Descending, as 'ReviewLog.shardOrder' lists the shards.
    sameLane unowned =
        [ (slot, fmap (.id) <$> ReviewLog.slotShards state.review slot)
        | slot <- Set.toDescList planted
        , Just on <- [Cause.laneSlot slot]
        , on.lane `elem` [owner.lane | Cause.NotPlanted _ owner <- toList unowned]
        ]

-- | A slice's move as @state slice@ spells it, its version after a spawn.
sliceMoveText :: SliceMove -> Text
sliceMoveText = \case
    WorkerSent version -> "spawned v" <> tshow version
    WorkerStopped -> "stopped"
    WorkerEnded version end _ ->
        "handed back v" <> tshow version <> " " <> sliceEndingText end
    SliceMerged sha _ -> "merged " <> shaText sha
    WorktreeCut worktree -> "worktree " <> Text.pack (absPathText worktree)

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

-- | What a command appends and prints, from what it read and the run under its lock, or why not.
planOf ::
    Steps -> CommandReads -> LockedRun -> RunCommand -> Either Unplanned Plan
planOf steps reads' locked@(LockedRun _ run) = \case
    -- A strict run moves by its hooks and edges alone: no hatch, whatever the hook logged before.
    command
        | Just hatch <- strictHatch state.start (OnRun command) ->
            Left (Refusing (StrictHatch hatch))
    -- In this order: the first that refuses is told, and a refusal comes before a goal that holds.
    Record recording
        | Just refusal <-
            triageRefused reviewed (linesAtHead reads'.wordsRead) state recording ->
            Left (Refusing refusal)
        | Just failure <- parentsEdit reads'.reviewing recording -> Left (Told failure)
        | Just refusal <- outsidePlanStep reads'.absent state recording ->
            Left (Refusing refusal)
        | Just plan <- recordedAlready state recording -> Right plan
        | otherwise -> recordPlan reads' locked recording
    NoteOn topic text labels tier ->
        Right
            (Plan [OfNote (Noted topic text labels tier)] (const (notedAs state.run topic)))
    MoveEpic epic move ->
        Right
            ( Plan
                [OfWorkgraph (EpicMoved epic move)]
                (\after _ -> printed (epicMoved after epic move))
            )
    RaiseFrom cid findings -> raisedFrom state.start.flow state.review cid findings
    Override target why -> Right (Plan [OfEngine (Overridden target why)] (const recorded))
    Void n why -> Right (Plan [OfEngine (Voided n why)] (const recorded))
    AskOwn kind how text labels -> askOwnPlan run kind how text labels
    AskFrom kind from text labels ->
        askFromPlan state (Asking (Question next kind text) (askedAt state) from) labels
    RecordUnknown name -> Left (Told (unknownEvent g state name))
    RuleOn raw raise proposal -> rulePlan state raw raise proposal
    Retry task retrying why -> unlogged (retryPlan state next task retrying why)
    Forward raw raise -> forwardPlan state raw raise
    Answer raw reply by -> answerPlan state raw reply by
    Park raw why -> parkPlan state raw why
    StopRun given -> Right (stopPlan (Event.Gave <$> given))
    ShowRun -> printOnly (showRun steps g state run.logged)
    Pending -> printOnly (Text.unlines (pendingLines state))
    ListRequirements -> printOnly (requirementsFile reads'.reviewing reviewed)
    Brief role part ->
        printOnly
            =<< Bifunctor.first
                (Told . briefRefused g state role)
                (briefPart steps g state (worktreeOf state.start (keptLines run)) role part)
  where
    g = run.g
    state = run.state
    next = nextAsk run
    reviewed = reviewRequirements reads'.reviewing state
    printOnly text = Right (Plan [] (\_ _ -> printed text))

-- | The plan of a recording: its event, with the lines logged around it, or why the run takes none.
recordPlan :: CommandReads -> LockedRun -> Recording -> Either Unplanned Plan
recordPlan reads' locked@(LockedRun stamp run) recording = do
    traverse_ (Left . Refusing . UnknownEvent) reads'.unstored
    event <-
        unlogged
            ( recordedEvent
                g
                state
                (reviewRequirements reads'.reviewing state)
                (judgedPicks reads'.wordsRead)
                (Fold.touchedSince (Fold.roundOpened g state) kept)
                stamp.head
                n
                recording
            )
    eventTaken reads'.reviewing locked n event
    let plants = Fold.plantedBy g state n event
        verifying = Fold.verifiersBy state n (foldMap fst (triageOf recording)) event
    -- The plan's laws and cap are the command's: the fold takes any plan, so every log replays.
    traverse_ (Left . Refusing) (planRefusal reads'.reviewing state =<< plants)
    traverse_ (Left . Refusing) (ownersRefusal state event)
    {- The file registered first, then the reviewers the outcome plants,
    then the outcome that names the file: the reviewers' await it leads
    to finds them, or it would pass at once. Only @review_plan.done@
    plants, and its event reads no seq, so @n@ stays the file's next. A
    review's research loop's notes log its researchers' hand-backs as a
    source first, so the gather's end finds it. A triage logs each
    decision first, so the outcome finds every finding decided. A
    pr-review's triage plants its verifier groups next, before it, and
    the kernel's verify_plan.done follows it, so the verifiers' await
    finds the groups.
    -}
    Right
        ( Plan
            ( registered
                <> foldMap (.events) plants
                <> Fold.gatheredBy state.review.sources kept n event
                <> decisionsOf recording
                <> foldMap fst verifying
                <> [event]
                <> foldMap (pure . snd) verifying
            )
            (\after written -> printed unread <> recordedAs after alike recording written)
        )
  where
    g = run.g
    state = run.state
    kept = keptLines run
    (registered, unread) = fileRead recording (namedFile reads'.wordsRead)
    -- The event's seq: the next, after the file's registration.
    n = nextSeq run + genericLength registered
    alike :: GapDraft -> [Scored]
    alike draft =
        GapSimilar.similar
            draft.text
            draft.source
            (snd (placeOf state.start kept))
            reads'.roots

{- | Whether the run takes the event a recording appends at seq @n@, by the
checks a command makes before the fold's own. The first that refuses is told.
-}
eventTaken ::
    RequirementsAt ParentReview ->
    LockedRun ->
    Natural ->
    Event ->
    Either Unplanned ()
eventTaken reviewing (LockedRun stamp run) n event = do
    unlogged (heldInHandover strict (Relay.modeOf stamp.session kept) event)
    Bifunctor.first Refusing $ do
        -- A strict review plans on research: a loop's enough waits for a READY researcher with facts.
        case strict of
            Strict -> traverse_ (Left . UnreadyResearch) (Fold.unreadyResearch kept event)
            Lenient -> Right ()
        -- A review's gather that spent its misses spawns no researcher again: the run stops.
        traverse_ (Left . ResearchSpent) (Fold.spentResearch kept event)
        byFold (Fold.skipRefused run.g state n event)
        byFold (Fold.reviewerRefused state event)
        -- The fold checks a run's own requirements as it appends; a parent's, the shell here.
        case reviewing of
            OwnLog -> Right ()
            ParentLog parent -> byFold (Fold.reviewHolds parent.requirements n event)
        traverse_ (Left . SliceJobFixed) (Fold.jobChanged state event)
        -- The groups' cap is the command's: the fold takes any count, so a log under a looser cap replays.
        byFold (Fold.groupsWithinCap reviewed state n event)
        {- Only a pick the fold takes: the fold refuses, and logs, one
        lacking a verdict. -}
        case ( Fold.reviewHolds reviewed n event
             , Fold.unmetWithReReviewLeft run.g state event
             , Fold.fixSlicing run.g state event
             ) of
            (Right (), rid : more, _) -> Left (ReReviewLeft (rid :| more))
            (Right (), [], Just unfit) -> Left (FixSliceRefused unfit)
            (Right (), [], Nothing) -> Right ()
            (Left _, _, _) -> Right ()
  where
    state = run.state
    strict = strictness state.start
    kept = keptLines run
    reviewed = reviewRequirements reviewing state
    byFold = Bifunctor.first FoldRefused

-- | A line per note written under the topic, then the command to run next.
notedAs :: RunId -> Text -> [Written] -> Output
notedAs run topic written = printed (foldMap noted written <> nextLine)
  where
    noted w = "note " <> numberedText run w.envelope.seq <> " " <> topic <> "\n"

-- | The run's own question, sent by its row's rules or to the user, unless one like it is open.
askOwnPlan ::
    Loaded ->
    Ask.Kind ->
    Ask.Route ->
    OneLine ->
    Set RunLabel ->
    Either Unplanned Plan
askOwnPlan run kind how text labels = do
    unlogged (notOpenYet run.state Itself text)
    (question, events, line) <-
        Bifunctor.first
            (Told . notSent)
            (ownAsk run.state (nextAsk run) how kind text labels)
    Right (Plan events (\after _ -> askedLine question <> delivered after line))
  where
    notSent refusal =
        Failure
            BadInput
            ("--to user on a " <> kindName kind <> " question")
            (explainIn run.g run.state (State.NotAllowed refusal)).why
            ( pure
                ( "state ask --kind "
                    <> kindName kind
                    <> " <question>, without --to: the run answers it"
                )
            )

-- | A question a worker or a child run put to the run, for its triage, unless it is open already.
askFromPlan :: RunState -> Asking -> Set RunLabel -> Either Unplanned Plan
askFromPlan state asking labels =
    Plan [OfQuestion (Asked asking labels)] say
        <$ unlogged (notOpenYet state asking.from question.text)
  where
    question = asking.question
    say after _ =
        askedLine question
            <> delivered
                after
                (deliver Map.empty after.start (Triage question (Fold.triaging after asking)))

-- | The run's ruling on an open question, retagged first when it is raised to security.
rulePlan :: RunState -> Text -> Raise -> Proposal -> Either Unplanned Plan
rulePlan state raw raise proposal =
    unlogged (openQid state raw) <&> \qid ->
        Plan
            (retagging raise qid <> [OfQuestion (RuledOn qid proposal)])
            ( \after _ -> printed ("ruled " <> qidText qid <> "\n") <> writtenDown state after qid
            )

-- | An open question sent up, checked as the kind it goes on as.
forwardPlan :: RunState -> Text -> Raise -> Either Unplanned Plan
forwardPlan state raw raise = do
    qid <- unlogged (openQid state raw)
    raised <- case raise of
        AsAsked -> Right state
        ToSecurity -> Bifunctor.first (Refusing . FoldRefused) (Fold.retagged state qid)
    forwardable raised qid
    Right
        ( Plan
            ( retagging raise qid
                <> [OfQuestion (Forwarded qid (Ask.deliver state.start.principal))]
            )
            ( \after _ ->
                printed ("forwarded " <> qidText qid <> "\n")
                    <> mconcat
                        [ delivered after (deliver Map.empty after.start (AwaitAnswer p.asking.question))
                        | p <- after.pending
                        , p.asking.question.qid == qid
                        ]
            )
        )

-- | The line that makes a question a security one, when it is raised to that.
retagging :: Raise -> QId -> [Event]
retagging raise qid = case raise of
    AsAsked -> []
    ToSecurity -> [OfQuestion (RetaggedSecurity qid)]

-- | The answer that came down to a question, and what a reply outside its options asks for.
answerPlan ::
    RunState -> Text -> Ask.Reply -> Maybe Above -> Either Unplanned Plan
answerPlan state raw reply by = do
    qid <- unlogged (answeredQid state raw)
    events <- answerEvents state qid reply by
    Right
        ( Plan
            events
            ( \after _ ->
                printed
                    ( "answered "
                        <> qidText qid
                        <> "\n"
                        <> Text.unlines (otherNotes qid after.answers)
                    )
                    <> writtenDown state after qid
            )
        )
  where
    otherNotes qid answers =
        [ note
        | answer <- answers
        , answer.about.qid == qid
        , Just note <- [Ask.otherNote answer.about.kind answer.given]
        ]

-- | An open question left for a later answer, forwarded first when it still waits for triage.
parkPlan :: RunState -> Text -> OneLine -> Either Unplanned Plan
parkPlan state raw why = do
    qid <- unlogged (openQid state raw)
    forward <- forwardedFirst state qid
    Right
        ( Plan
            (forward <> [OfQuestion (QuestionParked qid why)])
            ( \after _ -> printed ("parked " <> qidText qid <> "\n") <> writtenDown state after qid
            )
        )

-- | The run stopped, and what its principal is told.
stopPlan :: Event.Stop Event.StopCause -> Plan
stopPlan stop =
    Plan
        [OfEngine (Event.Stopped stop)]
        ( \after _ ->
            printed "stopped\n"
                <> delivered after (deliver Map.empty after.start (Advice.Stopped stop))
        )

-- | Why a role's brief has no such part.
briefRefused :: OpenGraph -> RunState -> AgentRole -> BriefRefusal -> Failure
briefRefused g state role = \case
    NoTask unknown ->
        Failure
            BadInput
            ("task " <> taskIdText unknown)
            "the breakdown has no such task"
            (pure "state show")
    NoGroup unknown ->
        Failure
            BadInput
            ("verifier " <> Verifier.groupText unknown)
            "the run planted no such verifier group"
            (pure "state show")
    NoNode refusal -> explainIn g state refusal
    NoSuchSection name names ->
        Failure
            BadInput
            ("section " <> stateNameText name)
            (sectionsText names)
            (pure ("state brief " <> roleText role <> " --section <step>"))
    NoStepHere [] ->
        Failure
            BadInput
            ("brief " <> roleText role)
            "the role runs no step: its spawner's prompt is its brief"
            (pure "state show")
    NoStepHere (name : names) ->
        Failure
            BadInput
            ("brief " <> roleText role)
            "the run is at no step the role runs: name the step its prompt works"
            (fmap (briefCommand role . Section) (name :| names))
  where
    sectionsText = \case
        [] -> "the role runs no step"
        names ->
            "the role's sections are " <> Text.intercalate ", " (map stateNameText names)

-- | Why a triage is refused, of the requirements its review is checked against.
triageRefused ::
    Requirements ->
    [ReviewLog.LineAtHead] ->
    RunState ->
    Recording ->
    Maybe CommandRefusal
triageRefused reviewed atHead state recording = do
    (findings, concerns) <- triageOf recording
    TriageRefused
        <$> ReviewLog.triageRefusal
            state.start.flow
            (map fst (Requirement.live reviewed))
            state.review
            findings
            concerns
            atHead

-- | A review run under a parent reviews the parent's requirements: it edits none of its own.
parentsEdit :: RequirementsAt a -> Recording -> Maybe Failure
parentsEdit reviewing recording = case reviewing of
    OwnLog -> Nothing
    ParentLog _ -> case recording of
        AddsRequirement _ -> Just refused
        Plain (OfRequirement (RequirementChanged _ _)) -> Just refused
        Plain (OfRequirement (RequirementDropped _)) -> Just refused
        Plain _ -> Nothing
        AtHead _ -> Nothing
        NamesFile {} -> Nothing
        Filing _ -> Nothing
        OnTask _ _ -> Nothing
        OnChild _ _ -> Nothing
        AddsTask _ -> Nothing
        ChangesTask _ _ -> Nothing
        HeadOf _ _ -> Nothing
        OnTasks _ _ -> Nothing
        NeedDone _ _ -> Nothing
        MovesTask _ _ -> Nothing
        AddsSlice {} -> Nothing
        ChangesSlice {} -> Nothing
        MovesSlice _ _ -> Nothing
        Judging _ _ -> Nothing
        JoinsFix _ -> Nothing
        Triaging {} -> Nothing
        Picking {} -> Nothing
  where
    refused =
        Failure
            BadInput
            "a requirement's edit"
            "a review run under a parent run reviews the parent's requirements: it keeps none of its own"
            (pure "state requirement add|change|drop in the parent run's worktree")

{- | Why an edit of a review's plan is refused: made away from its plan step,
before whose end its shards are planned and its reviewers planted, or one the
plan does not take, given the ported paths the checkout lacks. A cause's
owner is named there too, or at a pr-review's owners, whose end checks it
against the plants.
-}
outsidePlanStep ::
    [Finding.Path] -> RunState -> Recording -> Maybe CommandRefusal
outsidePlanStep absent state = \case
    Plain (OfReview (CauseOwned _ _))
        | not (atPlan || atStepOf ownersDone state.at) -> Just OwnerOutsidePlan
    Plain (OfReview (ShardPlanned shard)) ->
        outside
            <|> refusedBy (ReviewLog.plannable (`notElem` absent) shard state.review)
    Plain (OfReview (ShardDropped _)) -> outside
    Plain (OfReview (FileDeferred path _)) ->
        outside <|> refusedBy (ReviewLog.deferrable path state.review)
    Plain _ -> Nothing
    AtHead _ -> Nothing
    NamesFile {} -> Nothing
    Filing _ -> Nothing
    OnTask _ _ -> Nothing
    OnChild _ _ -> Nothing
    AddsTask _ -> Nothing
    ChangesTask _ _ -> Nothing
    HeadOf _ _ -> Nothing
    OnTasks _ _ -> Nothing
    NeedDone _ _ -> Nothing
    MovesTask _ _ -> Nothing
    AddsSlice {} -> Nothing
    ChangesSlice {} -> Nothing
    MovesSlice _ _ -> Nothing
    AddsRequirement _ -> Nothing
    Judging _ _ -> Nothing
    JoinsFix _ -> Nothing
    Triaging {} -> Nothing
    Picking {} -> Nothing
  where
    atPlan = atStepOf reviewPlanDone state.at
    outside = if atPlan then Nothing else Just ShardOutsidePlan
    refusedBy = either (Just . FoldRefused . State.ReviewRefused) (const Nothing)

{- | The plan of a recording whose goal holds already: it logs nothing, so a
merge typed again is undone by voiding the one merge, and a worker's spawn or
stop, recorded by the hook and the lead both, is logged once.
-}
recordedAlready :: RunState -> Recording -> Maybe Plan
recordedAlready state = \case
    Plain (OfReview (ShardDropped shard))
        | Map.notMember shard state.review.plan ->
            Just (heldAlready ("shard " <> shardIdText shard <> " dropped"))
    MovesTask task moved
        | Fold.holdsAlready state task moved ->
            Just
                (heldAlready ("task " <> taskIdText task <> " " <> taskStateArgs moved))
    MovesSlice slice move
        | let moved = move (Slice.liveVersion state.slices slice)
        , Slice.holds (State.fuelOf state) slice moved state.slices ->
            Just (sliceAlready slice moved)
    Plain (OfReview (ReviewerMoved reviewer move))
        | Reviewer.holds (State.fuelOf state) reviewer move state.reviewers ->
            Just (reviewerAlready state.review.rejected reviewer move)
    Plain (OfRequirement (RequirementChanged rid text))
        | Requirement.changed rid text state.requirements == Right state.requirements ->
            Just
                ( heldAlready
                    ("requirement " <> Requirement.requirementIdText rid <> " at this text")
                )
    Plain (OfRequirement (RequirementDropped rid))
        | Requirement.dropped rid state.requirements == Right state.requirements ->
            Just
                (heldAlready ("requirement " <> Requirement.requirementIdText rid <> " dropped"))
    -- Any other event, or a goal above that does not hold yet, is logged.
    Plain _ -> Nothing
    MovesTask _ _ -> Nothing
    MovesSlice _ _ -> Nothing
    AtHead _ -> Nothing
    NamesFile {} -> Nothing
    Filing _ -> Nothing
    OnTask _ _ -> Nothing
    OnChild _ _ -> Nothing
    AddsTask _ -> Nothing
    ChangesTask _ _ -> Nothing
    HeadOf _ _ -> Nothing
    OnTasks _ _ -> Nothing
    NeedDone _ _ -> Nothing
    AddsSlice {} -> Nothing
    ChangesSlice {} -> Nothing
    AddsRequirement _ -> Nothing
    Judging _ _ -> Nothing
    JoinsFix _ -> Nothing
    Triaging {} -> Nothing
    Picking {} -> Nothing

{- | A retry triages the task's stopped child as Stuck and rules it, then
sends a new child (its brief's init line), or reopens that child under its
id: the lead resumes it, and the brief's line rejoins it. A reopen that
already holds logs nothing and prints the brief that rejoins that child.
-}
retryPlan ::
    RunState -> QId -> TaskId -> Retrying -> OneLine -> Either Failure Plan
retryPlan state next task retrying why = case (retrying, retryOf retrying state task) of
    (Afresh, stopped) -> ruled "retry" "another child run on the task" [] <$> stopped
    (Reopen, Right stopped@(_, child, _)) ->
        Right
            ( ruled
                "reopen"
                "the stopped child run again, under its id"
                [OfWorkgraph (Event.Resumed child.run (Fold.childRefIn state child.run))]
                stopped
            )
    (Reopen, Left failure) ->
        maybe (Left failure) (Right . uncurry rejoined) (reopenedAlready state task)
  where
    rejoined found child =
        Plan [] (\_ _ -> printed (rejoinBrief state.epics found child))
    ruled answer cost after (found, child, stop) =
        Plan
            ( [ OfQuestion (Asked (Asking question (askedAt state) (ChildRun child.run)) mempty)
              , OfQuestion
                    ( RuledOn
                        question.qid
                        (Proposal (Ask.flattened answer) why (Ask.flattened cost) Nothing Ask.Routine)
                    )
              ]
                <> after
            )
            ( \later _ ->
                askedLine question
                    <> printed (ruling answer)
                    <> printed (taskBrief later (Fold.taskFan later found.id) found)
            )
      where
        question = Question next Ask.Stuck (stuckText child.run stop)
        ruling given = "ruled " <> qidText question.qid <> " " <> given <> "\n\n"
    stuckText child stop =
        Ask.flattened
            ( "retry task "
                <> taskIdText task
                <> "? child "
                <> runIdText child
                <> ": "
                <> Handback.stopLine (Event.Gave <$> stop)
            )

{- | What a recording takes from the file it names, read before the lock:
the artifact it registers and the line naming a file it may not read. The
file is registered when it can be, and refuses nothing.
-}
fileRead :: Recording -> Maybe (AbsPath, Contents) -> ([Event], Text)
fileRead recording file = case recording of
    NamesFile kind _ _ -> foldMap (uncurry (registeredAs kind)) file
    Plain _ -> ([], "")
    AtHead _ -> ([], "")
    Filing _ -> ([], "")
    OnTask _ _ -> ([], "")
    AddsTask _ -> ([], "")
    ChangesTask _ _ -> ([], "")
    OnChild _ _ -> ([], "")
    HeadOf _ _ -> ([], "")
    OnTasks _ _ -> ([], "")
    NeedDone _ _ -> ([], "")
    MovesTask _ _ -> ([], "")
    AddsSlice {} -> ([], "")
    ChangesSlice {} -> ([], "")
    MovesSlice _ _ -> ([], "")
    AddsRequirement _ -> ([], "")
    Judging _ _ -> ([], "")
    JoinsFix _ -> ([], "")
    Triaging {} -> ([], "")
    Picking {} -> ([], "")
  where
    registeredAs kind path = \case
        Unreadable ->
            ( []
            , "file_unreadable "
                <> pathText path
                <> ": gone or unreadable, no artifact logged\n"
            )
        -- Only @plan.done@ names a file, and a fresh agent must read its plan: core.
        Readable bytes ->
            (
                [ OfNote
                    ( ArtifactLogged
                        (File (register kind path bytes).file)
                        Nothing
                        Nothing
                        mempty
                        Core
                    )
                ]
            , ""
            )

{- | What a triage decides, in the order given: each finding's decision, and
each concern's drop. No other recording decides any.
-}
triageOf ::
    Recording ->
    Maybe ([(Finding.FindingId, Finding.Decision)], [(ConcernId, Finding.Discard)])
triageOf = \case
    Triaging findings concerns _ _ -> Just (findings, concerns)
    Plain _ -> Nothing
    AtHead _ -> Nothing
    NamesFile {} -> Nothing
    Filing _ -> Nothing
    OnTask _ _ -> Nothing
    AddsTask _ -> Nothing
    ChangesTask _ _ -> Nothing
    OnChild _ _ -> Nothing
    HeadOf _ _ -> Nothing
    OnTasks _ _ -> Nothing
    NeedDone _ _ -> Nothing
    MovesTask _ _ -> Nothing
    AddsSlice {} -> Nothing
    ChangesSlice {} -> Nothing
    MovesSlice _ _ -> Nothing
    AddsRequirement _ -> Nothing
    Judging _ _ -> Nothing
    JoinsFix _ -> Nothing
    Picking {} -> Nothing

{- | The decisions a triage logs before its outcome, each its own event, in
the order given: the findings', then the concerns' drops.
-}
decisionsOf :: Recording -> [Event]
decisionsOf = foldMap decided . triageOf
  where
    decided (findings, concerns) =
        map (OfReview . uncurry FindingTriaged) findings
            <> map (OfReview . uncurry ConcernDropped) concerns

-- | The events of an answer: forwarded first if still in triage, so one command takes it from triage to closed.
answerEvents ::
    RunState -> QId -> Ask.Reply -> Maybe Above -> Either Unplanned [Event]
answerEvents state qid reply by = do
    above <- unlogged (answeredBy state.start.principal qid by)
    forward <- forwardedFirst state qid
    Right (forward <> [OfQuestion (Answered qid reply above InAgentSession)])

{- | Who an answer is from: whoever @--by@ names, else whoever relays it to
the run's agent, the user or the caller. A parent run writes its answer down
itself, so the agent of a run under one gives none: it would close here a
question the parent still holds open.
-}
answeredBy :: Principal -> QId -> Maybe Above -> Either Failure Above
answeredBy principal qid = \case
    Just above -> Right above
    Nothing -> case Ask.deliver principal of
        Ask.TheUser -> Right Ask.TheUser
        Ask.TheCaller -> Right Ask.TheCaller
        ParentRun parent ->
            Left
                ( Failure
                    BadInput
                    ("the answer to " <> qidText qid)
                    ("the parent run " <> runIdText parent <> " answers it")
                    ( pure
                        "hand it back as state next prints; the parent's answer comes down to this run"
                    )
                )

{- | A question still in triage is forwarded first, to whoever answers it,
before this run answers or parks it. A row that must answer it itself
refuses the forward ('Ask.passOn'), and so does a confirmed run one bound
for the user ('forwardable').
-}
forwardedFirst :: RunState -> QId -> Either Unplanned [Event]
forwardedFirst state qid = case forwardDue state qid of
    [] -> Right []
    forward -> forward <$ forwardable state qid

{- | The shell's refusal of a forward the fold would replay: once the run's
plan is confirmed, the run rules on a question bound for the user.
-}
forwardable :: RunState -> QId -> Either Unplanned ()
forwardable state = Bifunctor.first (Refusing . FoldRefused) . Fold.forwardRefused state

{- | The event @state record@ appends at seq @n@: the one its recording
names, placed in the scope the run is in.
-}
recordedEvent ::
    OpenGraph ->
    RunState ->
    -- | The requirements the run's review is checked against, which a verdict judges.
    Requirements ->
    -- | For a pick, the latest child review run's judgement.
    Maybe Picks ->
    -- | The areas this round's fixers touched, which the fix's join keeps.
    Set Area ->
    Maybe Sha ->
    Natural ->
    Recording ->
    Either Failure Event
recordedEvent g state reviewed judged touched worktreeHead n recording =
    Fold.inScope g state
        <$> namedEvent g state reviewed judged touched worktreeHead n recording

{- | The event a recording names, from HEAD;
a gap met at the step the run is at, by the role its flow runs; and from
the run, the breakdown of the task it names: a task unknown to the run is
refused as its event would be.
-}
namedEvent ::
    OpenGraph ->
    RunState ->
    Requirements ->
    Maybe Picks ->
    Set Area ->
    Maybe Sha ->
    Natural ->
    Recording ->
    Either Failure Event
namedEvent g state reviewed judged touched worktreeHead n = \case
    Plain event -> Right event
    JoinsFix event -> Right (event touched)
    Filing gap ->
        Right
            ( OfGap
                ( Gapped
                    ( Gap.filed
                        (Handback.stepArea (askedAt state))
                        (Role.role (runFlowName state.start.flow)).name
                        gap
                    )
                )
            )
    AtHead event -> maybe (Left noCommit) (Right . event) worktreeHead
    NamesFile _ _ event -> Right event
    OnTask task event -> onTask task event
    OnChild child event -> event <$> resumableRef state child
    AddsTask task -> Right (OfWorkgraph (TaskAdded (Fold.addedTo state n) task))
    ChangesTask task edit ->
        (\(ref, found) -> OfWorkgraph (TaskChanged ref.breakdown (edit found)))
            <$> refusedAs (Fold.taskIn state task)
    HeadOf task sha -> onTask task (OfWorkgraph . (`TaskHead` sha))
    OnTasks ids event -> event <$> traverse taskRef ids
    -- Never met: the shell appends a need's done in the need's own run first ('closeNeed').
    NeedDone ref note -> Right (OfQuestion (UserNeededDone ref.seq note))
    MovesTask task moved ->
        onTask task (OfWorkgraph . (`TaskMoved` moved))
    AddsSlice rows rids slice -> OfWorkgraph . SliceAdded . slice <$> fixes rows rids
    ChangesSlice slice rows rids edit ->
        (\typed found -> OfWorkgraph (SliceChanged (edit typed found)))
            <$> fixes rows rids
            <*> refusedAs
                ( Bifunctor.first
                    (State.SliceRefused . Work.SpanGraph)
                    (Work.known Slice.kind slice state.slices)
                )
    MovesSlice slice move ->
        Right . OfWorkgraph . SliceMoved slice . move $
            Slice.liveVersion state.slices slice
    AddsRequirement requirement ->
        Right
            ( OfRequirement
                (RequirementAdded (Requirement.nextId state.requirements) requirement)
            )
    Judging verdicts event -> event <$> keyed verdicts
    Triaging _ _ verdicts event -> event <$> keyed verdicts
    Picking rows verdicts event ->
        event <$> case childPick of
            Just picks -> childPicked picks rows verdicts
            Nothing -> Picks rows <$> keyed verdicts
  where
    keyed verdicts =
        Map.fromList
            <$> traverse (\(rid, judgement) -> (,judgement) <$> keyedAt rid) verdicts
    keyedAt rid =
        refusedAs
            (Bifunctor.first State.RequirementRefused (Requirement.verdictKey rid reviewed))
    -- A fix slice's problems in the order typed, each once: none when no flag was typed.
    fixes rows rids =
        nonEmpty . nubOrd . (map Row rows <>) . map Unmet <$> traverse keyedAt rids
    {- Right after its child review run, the pick's verdicts are the child's:
    a typed one may only repeat it. Its rows are the child's, or the subset
    typed. -}
    childPick = if Fold.inFirstRound g state then judged else Nothing
    childPicked picks rows verdicts = do
        found <- Bifunctor.first unjudgedBy (Requirement.judgedAgainst reviewed picks)
        _ <- keyed verdicts
        traverse_
            (Left . overrules)
            [ (rid, typed, theirs)
            | (rid, typed) <- verdicts
            , Just theirs <- [Map.lookup rid found.verdicts]
            , typed /= theirs
            ]
        traverse_ (Left . unfoundRow found.rows) (rows `Set.difference` found.rows)
        Picks (if Set.null rows then found.rows else rows)
            <$> keyed (Map.toList found.verdicts)
    childRefusal why fix = Failure BadInput "the child review's judgement" why (pure fix)
    unjudgedBy unjudged =
        childRefusal
            ( "it has no verdict on "
                <> Text.intercalate ", " (map Requirement.requirementIdText (toList unjudged))
            )
            "state requirement drop R<number> for each"
    overrules (rid, typed, theirs) =
        childRefusal
            ( "it judged "
                <> Requirement.requirementIdText rid
                <> " "
                <> judgementText theirs
                <> ", not "
                <> judgementText typed
                <> ": the first pick's verdicts are the child's"
            )
            "record the pick with no --verdict"
    unfoundRow theirs (Label label) =
        childRefusal
            ( "it found no row "
                <> label
                <> ": the first pick keeps a subset of the child's rows"
            )
            ( "--row only for the child's rows ("
                <> case Set.toList theirs of
                    [] -> "none"
                    labels -> Text.unwords [l | Label l <- labels]
                <> "), or no --row to keep them all"
            )
    onTask task event = event <$> taskRef task
    taskRef = refusedAs . Fold.taskRefIn state
    refusedAs :: Either State.Refusal a -> Either Failure a
    refusedAs = Bifunctor.first (explainIn g state)

noCommit :: Failure
noCommit =
    Failure
        BadInput
        "no commit"
        "the event records HEAD and the worktree has none"
        (pure "git commit")

{- | The task of the child to resume, none for a child no task holds. A
stopped child is refused: only a reopen resumes it, which writes its own
log's reopened first.
-}
resumableRef :: RunState -> RunId -> Either Failure (Maybe Event.TaskRef)
resumableRef state child = case Fold.childRefIn state child of
    Just ref
        | Just (Event.Ended _) <-
            Work.latest =<< Work.lookupChild (Fold.taskFan state ref.task) child ->
            Left
                ( Failure
                    BadInput
                    ("resuming child " <> runIdText child)
                    "it stopped: only a reopen resumes it, and writes its own log too"
                    (pure (Advice.reopenRetry ref.task))
                )
    ref -> Right ref

{- | A worker's hand-back as the run records it, or why it records nothing
('handbackFailure' tells it). One with no kind on its question, or a
worker's BLOCKED or FAILED, is the run's to triage.
-}
handbackPlan ::
    Steps ->
    -- | The commit the hand-back is recorded at.
    Maybe Sha ->
    OpenGraph ->
    RunState ->
    -- | The id of the question it may ask.
    QId ->
    AgentRole ->
    Maybe AgentId ->
    Maybe RunId ->
    Maybe SliceId ->
    Text ->
    Either Handback.Refusal Plan
handbackPlan steps head' g state next role agent child slice message = do
    parsed <- parseHandback message
    let from = parsed.run <|> child
        -- A tasked child's AWAIT of its own handover, which already told this run its agent is gone.
        goneAlready = do
            Handback.AwaitHandover _ <- parsed.token
            find (Handback.childGone state) from
    case goneAlready of
        Just gone -> Right (heldAlready ("child " <> runIdText gone <> "'s agent gone"))
        Nothing -> do
            typed <-
                typeHandback
                    steps
                    g
                    state
                    head'
                    next
                    role
                    agent
                    slice
                    message
                    parsed {Handback.run = from}
            Right
                ( fromMaybe
                    (typedPlan (maybe (roleText role) runIdText from) parsed.gaps typed)
                    (typedAlready state from typed)
                )

{- | The plan of a typed hand-back: its events, then each line of it left to
triage, as asked by @from@, and each gap it could not log.
-}
typedPlan :: Text -> [Gap.GapLine] -> Handback.Typed -> Plan
typedPlan from gaps typed =
    Plan
        typed.events
        ( \_ new ->
            printed
                (recordedLines new <> foldMap triage typed.untriaged <> unloggedGaps gaps)
        )
  where
    triage line =
        "triage: "
            <> oneLineText line
            <> "\nfix: state ask --kind <kind> --from "
            <> from
            <> " <question>\n"

-- | The plan of a typed hand-back the run holds already, if it does.
typedAlready :: RunState -> Maybe RunId -> Handback.Typed -> Maybe Plan
typedAlready state child typed = sliceHeld <|> childHeld
  where
    -- The hook and the lead both record one hand-back: the second finds its slice's end held.
    sliceHeld =
        listToMaybe
            [ sliceAlready slice move
            | OfWorkgraph (SliceMoved slice move) <- typed.events
            , Slice.holds (State.fuelOf state) slice move state.slices
            ]
    -- The child's own hand-back or stop came first: the lead's fallback finds it held.
    childHeld = do
        Monad.guard (null typed.events)
        over <- find (Handback.childOver state) child
        Just (heldAlready ("child " <> runIdText over <> " handed back"))

{- | Each malformed @Gap:@ line, which logs no gap and never refuses its
hand-back: its text, the words it lacks and the fix that logs it.
-}
unloggedGaps :: [Gap.GapLine] -> Text
unloggedGaps gapLines =
    Text.concat
        [ "gap not logged: "
            <> Gap.gapTextText text
            <> ", its words not "
            <> Gap.gapLineRule
            <> "\nfix: "
            <> recordGapCommand text
            <> "\n"
        | Gap.Malformed text <- gapLines
        ]

-- | Why this role's hand-back records nothing, with its fix: the hook and @state handback@ both tell it.
handbackFailure ::
    RunState -> AgentRole -> Maybe RunId -> Handback.Refusal -> Failure
handbackFailure state role child refusal =
    Failure BadInput "the hand-back" (refusalText refusal) (pure (fixOf refusal))
  where
    fixOf = \case
        NoToken -> again "a token added as line 1"
        NoArea _ -> again ("its Touches: line bare names only, comma-separated: " <> areaNames)
        -- The shape the simplify_pr row's task asks for (flows/steps.nix), the sha
        -- filled in. A Shell MainSpec test fails when the two differ.
        NoSimplified head' ->
            again
                ( "READY on line 1, then a blank line, then Simplified: "
                    <> maybe "<head sha>" shaText head'
                    <> " as the last line"
                )
        {- A tasked child awaits only CI or a merge: an AWAIT of anything else
        (its own handover) reads as its agent gone. An untasked child's hand-back ends it. -}
        NotAwaitable _ named ->
            maybe
                "state help"
                recordGone
                (find (isJust . Fold.childRefIn state) (named <|> child))
        Why _ -> "state help"
    -- The hook calls this too: a strict run's fix pipes nothing in.
    again what =
        failedHandback
            (strictness state.start)
            ( "state handback "
                <> roleText role
                <> foldMap ((" --child " <>) . runIdText) child
                <> " < <the hand-back, "
                <> what
                <> ">"
            )

{- | What @state next@ records and prints, and the advice's action: what GitHub
and the run's Fuel already decide is recorded first, then the advice: its line,
the commands its parent runs ('parentRuns', given the worktree's top when the
command runs in it), the last refusal until the next event, its facts indented, the step's lead and
task text. The advice leads, so a refusal never reads as the next action;
under it, where the run is and each option, one per line. The advice is
as 'shown' leaves it.
-}
adviceOf ::
    Steps ->
    (Advice -> Advice) ->
    Facts ->
    [Text] ->
    Maybe FilePath ->
    Tools ->
    Stamp ->
    Loaded ->
    ([Envelope], Advice, Output)
adviceOf steps shown facts told top tools stamp run = (map (.envelope) new, advice, out)
  where
    (new, settled, unsynced, advised) = settledAdvice steps facts stamp run
    advice = shown advised
    out =
        printed (recordedLines new)
            <> delivered settled.state (deliver tools settled.state.start advice.action)
            <> printed
                ( parentRuns top settled.state.start advice
                    <> foldMap (<> "\n") (deliverMore tools settled.state.start advice)
                    <> foldMap (foldMap (<> "\n") . noteLines) settled.state.refused
                    <> Text.concat
                        [ "  " <> line <> "\n"
                        | line <-
                            explained tools settled.state.start advice
                                <> told
                                <> unsynced
                                <> advice.facts
                                <> foldMap (pure . View.limitLine) (Wake.usageLimitAt run.logged)
                                <> stallLines stamp.ts facts.lastLogged run
                                <> skippable settled.state
                        ]
                    <> ( if Text.null advice.prompt
                            then ""
                            else "\n" <> deliverPrompt settled.state.start advice <> "\n"
                       )
                )

{- | What @state next --json@ records and prints: what 'adviceOf' records,
then the ready list of the same advice ('Ready.readyJson'), each spawn with
the brief @state brief@ prints for it.
-}
readyOf ::
    Steps -> Facts -> Stamp -> Loaded -> ([Envelope], Either Failure Aeson.Value)
readyOf steps facts stamp run =
    ( map (.envelope) new
    , Ready.readyJson start (NonEmpty.head settled.logged).ts
        <$> traverse
            briefed
            (Ready.listed settled.g kept settled.state advice)
    )
  where
    (new, settled, _, advice) = settledAdvice steps facts stamp run
    start = settled.state.start
    kept = keptLines settled
    briefed listed =
        let (role, part) = case listed of
                Ready.OnAssignment r assignment -> (r, assignmentPart assignment)
                Ready.OfStep r _ -> (r, Whole Nothing)
         in bimap
                (unbriefed role)
                (listed,)
                (briefPart steps settled.g settled.state (worktreeOf start kept) role part)
    assignmentPart = \case
        Advice.ForTask task -> Whole (Just task)
        Advice.ForSlice slice -> OfSlice slice
        Advice.ForReviewer slot -> OfReviewer slot
        Advice.ForVerifier group -> OfVerifier group
    -- A spawn the kernel lists is one it briefs: a refusal here is the kernel's fault.
    unbriefed role refusal =
        Failure
            Outage
            ("the ready list's " <> roleText role)
            ("the kernel lists a spawn it cannot brief: " <> tshow refusal)
            (pure "state next")

{- | The sources the advice carries ('Advice.gathered'), after a blank line:
@state next@ prints them last, below its prompt. A hook never does: a
harness caps what a hook prints.
-}
gatheredText :: [Text] -> Text
gatheredText = \case
    [] -> ""
    lines' -> Text.unlines ("" : lines')

{- | The lead's Fuel rows at its run's level, after a blank line, while the
newest step the run took set that level: init's for a task child or a 10x,
else @fuel.set@'s. Not after, so later calls spend no tokens on it.
-}
fuelSetText :: Loaded -> Text
fuelSetText run =
    foldMap
        ("\n" <>)
        ( Render.fuelBlock (runFlowName run.state.start.flow)
            =<< levelJustSet (keptLines run)
        )

-- | The level the run's newest taken step set, if it set one.
levelJustSet :: [Envelope] -> Maybe Fuel
levelJustSet logged =
    listToMaybe
        [ level
        | AnyOutcome FuelLayer (SomeOutcome _ _ (LevelSet level)) <-
            take 1 [taken | Took _ taken <- map (.event) (reverse logged)]
        ]

{- | The stall report of a live run as it was loaded, before this command
wrote: one line per run, open span or running child run quiet past
'stallAfter'. None for a run over, which logs no more.
-}
stallLines :: UTCTime -> [(RunId, UTCTime)] -> Loaded -> [Text]
stallLines at children run = case State.over run.state of
    True -> []
    False -> map (View.stallLine at) (stalls at stallAfter activity)
  where
    activity =
        Activity
            { lastEvent = lastActivity run.logged
            , spans =
                [ OpenSpan worker.role worker.spawnedAt line.ts
                | worker <- run.state.workers
                , line <- toList run.logged
                , line.seq == worker.spawnedAt
                ]
            , children
            }

{- | Under a child's hand-back of its awaited CI, the commands its parent
runs from its own worktree to record the result in the child's run: each
outcome after a @cd@ to the child's worktree, whose top is given when the
command runs in it. The route hook lets a parent's record reach its child's
run (#479).
-}
parentRuns :: Maybe FilePath -> Start -> Advice -> Text
parentRuns top start advice =
    Text.concat
        [ "Parent runs: " <> cdThen at option.command <> "\n"
        | Just at <- [top]
        , ByRole {} <- [start.principal]
        , AwaitOn (CiOn _) <- [advice.action]
        , option <- advice.leads
        ]

{- | The run once what GitHub and its Fuel already decide is recorded ('due'):
the lines written, the run, what was due but refused (told, not stored), and
the advice there. It reads only the fold: a due outcome that ends the run
re-snapshots no file (a known gap).
-}
settledAdvice ::
    Steps -> Facts -> Stamp -> Loaded -> ([Written], Loaded, [Text], Advice)
settledAdvice steps facts stamp run =
    ( new
    , settled
    , unsynced
    , drainedIf
        . Advice.heldBy settled.state.start holding
        . researchStoppedIf
        . Advice.resumesLapsed stamp.ts settled.logged settled.state
        $ advise steps settled.g facts settled.state
    )
  where
    (new, settled, unsynced) = settledRun facts stamp run
    atWork = Hook.atWork steps settled.state
    -- A child run's lead holds the run by its child run alone: its span is telemetry.
    holding = filter (not . Fold.leadsChildRuns settled.g . (.family)) atWork
    researchStoppedIf advice =
        case ( Fold.researchStops (keptLines settled) settled.state
             , strictness settled.state.start
             , Fold.unreadyAt (keptLines settled) settled.state
             ) of
            (True, _, _) -> Advice.researchStopped advice
            -- A strict review refuses the enough of a loop with no research to plan on.
            (False, Strict, Just loop) -> Advice.unreadyDropped loop advice
            (False, Strict, Nothing) -> advice
            (False, Lenient, _) -> advice
    -- A lead in handover mode starts no new work, but one that paces its own
    -- drain keeps its whole advice until it handed over ("Processes.Handover.Logic.Relay").
    drainedIf advice =
        case ( Relay.modeOf stamp.session (keptLines settled)
             , drainPace settled.state.start.flow
             ) of
            (Relay.Leads, _) -> advice
            (Relay.HandsOver Relay.Drains, Relay.LeadPaces) ->
                advice {Advice.facts = Relay.drainFact Relay.LeadPaces : advice.facts}
            (Relay.HandsOver Relay.Drains, Relay.HoldsNewWork) -> held Relay.Drains advice
            (Relay.HandsOver Relay.HandedOn, _) -> held Relay.HandedOn advice
    held handing =
        Advice.drained
            ( relayEnding
                facts.launcher
                settled.state
                (worktreeOf settled.state.start settled.logged)
                (keptEvents settled)
            )
            handing
            (Relay.owing stamp.session (keptLines settled))
            atWork
            settled.state.fans

{- | The run once every outcome 'due' names is committed, one by one: the
lines written, the run, and what was due but refused (told, not stored).
-}
settledRun :: Facts -> Stamp -> Loaded -> ([Written], Loaded, [Text])
settledRun facts stamp current = case due facts current.state of
    Nothing -> ([], current, [])
    Just event -> case commit stamp current [(Cli, event)] of
        -- Nobody asked for it, so it is told and not stored.
        Left refusal ->
            ( []
            , current
            ,
                [ "PR sync refused: "
                    <> (explainIn current.g current.state refusal).why
                ]
            )
        Right (lines', after) ->
            let (more, final, notes) = settledRun facts stamp after
             in (lines' <> more, final, notes)

{- | What an ask commits first: the outcomes 'due' names, as @state next@
would, and the run they leave. An architect's @adopt.done@ is one, so no
ask meets its talk's design still confirmed. Read with no GitHub facts, as
the ask reads none; another command commits nothing first.
-}
dueBefore :: RunCommand -> Stamp -> Loaded -> ([Event], Loaded)
dueBefore command stamp run = case command of
    AskOwn {} -> settledEvents
    AskFrom {} -> settledEvents
    Record _ -> none
    RecordUnknown _ -> none
    Brief _ _ -> none
    ShowRun -> none
    Override _ _ -> none
    Void _ _ -> none
    RuleOn {} -> none
    Forward _ _ -> none
    Retry {} -> none
    Answer {} -> none
    Park _ _ -> none
    StopRun _ -> none
    Pending -> none
    ListRequirements -> none
    NoteOn {} -> none
    MoveEpic _ _ -> none
    RaiseFrom _ _ -> none
  where
    none = ([], run)
    settledEvents =
        let (written, settled, _) = settledRun nothingRead stamp run
         in (map (.envelope.event) written, settled)

-- | The plan with the due events ahead of its own, each printed as @state next@ prints it.
settledFirst :: [Event] -> Plan -> Plan
settledFirst owed planned =
    Plan
        (owed <> planned.events)
        ( \after written ->
            printed (recordedLines [w | w <- written, w.envelope.event `elem` owed])
                <> planned.say after written
        )

{- | How the session ends once it handed its run over: the launcher starts
the successor of a run the user started, under the skill its flow begins
with; a spawned lead's caller resumes it, and with no launcher the user does.
The events are the run's kept log, which counts its restarts. The launch
line first moves to the run's place ('worktreeOf'), so it runs from any
directory: the launcher ends the old session from where it ran, and
@state@ finds the run from there.
-}
relayEnding :: Maybe Text -> RunState -> AbsPath -> [Event] -> Relay.Ending
relayEnding launcher state place events =
    case (Ask.deliver state.start.principal, ledOf (runFlowName state.start.flow)) of
        (Ask.TheUser, Just flow) ->
            let prompt = resumePrompt flow state.run
             in maybe (Relay.UserResumes prompt) (Relay.Launches . launched prompt) launcher
        (Ask.TheUser, Nothing) -> Relay.EndsByHand
        (Ask.TheCaller, _) -> Relay.EndsByHand
        (ParentRun _, _) -> Relay.EndsByHand
  where
    launched prompt command =
        cdThen
            (absPathText place)
            (Relay.launchLine command (runIdText state.run) (Relay.restarts events) prompt)

{- | A hand-back line under a parent carries the run, a line per task ruled
IMPORTANT and its rulings (law Audit), and is delivered.
-}
delivered :: RunState -> Text -> Output
delivered state line
    | handsBack line =
        let handback =
                Ask.handback
                    line
                    state.run
                    (foldMap Task.importantLines state.fans)
                    state.rulings
         in Output handback (Just handback) Nothing
    | otherwise = printed (line <> "\n")

{- | What a hook tells of the lines it wrote: a child's spawn or hand-back by
its line and its budget ('Advice.childBudget'), then what the rest say, each
line under @state: @.
-}
childrenTold ::
    OpenGraph ->
    (RunState -> [Written] -> Output) ->
    RunState ->
    [Written] ->
    Output
childrenTold g say state new = printed (foldMap childText children) <> underState (say state others)
  where
    (others, children) =
        partitionEithers
            [ maybe (Left w) (Right . (w,)) (Advice.childBudget g state w.envelope.event)
            | w <- new
            ]
    childText (w, budget) =
        Text.unlines
            ("recorded event " <> Recorded.movedText (writtenMove w) : map ("  " <>) budget)
    underState (Output text handback down) = Output (Text.unlines (map ("state: " <>) (Text.lines text))) handback down

-- | A line per run of like events written, each with where it left the run.
recordedLines :: [Written] -> Text
recordedLines = Recorded.recordedText . map writtenMove

writtenMove :: Written -> Recorded.Moved
writtenMove w = Recorded.Moved w.envelope.seq (eventType w.envelope.event) w.reached

-- | A line written, and where the run is just after it.
data Written = Written {envelope :: Envelope, reached :: StateName}

-- | The time, commit and session every line written now carries.
data Stamp = Stamp {ts :: UTCTime, head :: Maybe Sha, session :: Maybe SessionId}

{- | The run as replayed under the lock, its log's lines, and its count of
rows, those this command wrote included: a retired row is counted, never
replayed.
-}
data Loaded = Loaded
    { g :: OpenGraph
    , state :: RunState
    , logged :: NonEmpty Envelope
    , rows :: Natural
    }

-- | The events of 'keptLines', as a self-resume reads them ("Processes.Handover.Logic.Relay").
keptEvents :: Loaded -> [Event]
keptEvents = map (.event) . keptLines

-- | The run's log, voided lines left out.
keptLines :: Loaded -> [Envelope]
keptLines = keptOf . (.logged)

{- | The lines for these events, each written by its source, in order, and the
run they reach, or the first refusal. An id already logged appends nothing.
A pr-review verifier group an event would leave spent with a blocking
finding unverified is planted again just before it ('Fold.replantsBefore'),
by the kernel: derived only as the event is newly appended, so a line
already logged adds none.
-}
commit ::
    Stamp -> Loaded -> [(Source, Event)] -> Either State.Refusal ([Written], Loaded)
commit stamp = go []
  where
    go written run = \case
        [] -> Right (reverse written, run)
        (source, event) : rest -> do
            let envelope = stamped stamp source run.state.run (nextSeq run) event
            Fold.appendTo run.g run.state run.logged envelope >>= \case
                Appended next -> case replants run next of
                    [] ->
                        go
                            (Written envelope (askedAt next) : written)
                            run {state = next, logged = run.logged <> pure envelope, rows = run.rows + 1}
                            rest
                    -- Once these are logged the event re-plants none: each finding sits in two groups.
                    plants -> go written run (map (Cli,) plants <> ((source, event) : rest))
                AlreadyLogged -> go written run rest
    replants run =
        Fold.replantsBefore stamp.ts (NonEmpty.head run.logged).ts run.state.verifiers

-- | The plan written by these sources, or its refusal logged so the next read warns of it.
record ::
    Stamp ->
    Loaded ->
    [Source] ->
    Either Unplanned Plan ->
    ([Envelope], Either Failure Output)
record stamp run sources = \case
    Left (Told failure) -> ([], Left failure)
    Left (Refusing refusal) -> refuse refusal
    Right plan -> case commit stamp run (zip sources plan.events) of
        Right (new, after) -> (map (.envelope) new, Right (plan.say after.state new))
        Left refusal -> refuse (FoldRefused refusal)
  where
    refuse refusal =
        (
            [ stamped
                stamp
                Cli
                run.state.run
                (nextSeq run)
                (OfEngine (Refused (refusedNote g strict fuel at refusal)))
            ]
        , Left (explainedIn run refusal)
        )
    g = run.g
    strict = strictness run.state.start
    fuel = State.fuelOf run.state
    at = run.state.at

-- | The hatch a command is ('hatchOf'), in a strict run alone: every other run keeps its hatches.
strictHatch :: Start -> Command -> Maybe Hatch
strictHatch start command = case strictness start of
    Strict -> hatchOf command
    Lenient -> Nothing

-- | Why the fold refused, told from where the run is and at its Fuel.
explainIn :: OpenGraph -> RunState -> State.Refusal -> Failure
explainIn g state = explain g (strictness state.start) (State.fuelOf state) state.at

{- | A task's @spawning@ is refused in handover mode: the spawn hook refuses
that spawn, so the record would hold the drain on an agent never sent.
The successor session spawns the task.
-}
heldInHandover :: Strictness -> Relay.Mode -> Event -> Either Failure ()
heldInHandover strict mode event = case (mode, event) of
    (Relay.HandsOver _, OfWorkgraph (Spawning ref)) ->
        Left
            ( Failure
                BadInput
                ("spawning " <> taskIdText ref.task)
                "the lead hands its run over, its context past its handover limit: it spawns no new task"
                (pure (Relay.drainFix strict))
            )
    (Relay.HandsOver _, _) -> Right ()
    (Relay.Leads, _) -> Right ()

{- | Why the caller may not run the command here. A @state record@ moves the
run on as its lead, so it waits for the caller to take the run over
('untaken'). An answer or a park by chief must say whose it is
('unmarked'). Every other command, a read or the run's own question, goes on.
-}
heldFor :: Answerer -> RunCommand -> Stamp -> Loaded -> Maybe Failure
heldFor answerer command stamp run = case command of
    Record _ -> untaken stamp run
    RecordUnknown _ -> Nothing
    Brief _ _ -> Nothing
    ShowRun -> Nothing
    Override _ _ -> Nothing
    Void _ _ -> Nothing
    AskOwn {} -> Nothing
    AskFrom {} -> Nothing
    RuleOn {} -> Nothing
    Forward _ _ -> Nothing
    Retry {} -> Nothing
    Answer raw _ _ -> unmarked answerer raw stamp run
    Park raw _ -> unmarked answerer raw stamp run
    StopRun _ -> Nothing
    Pending -> Nothing
    ListRequirements -> Nothing
    NoteOn {} -> Nothing
    MoveEpic _ _ -> Nothing
    RaiseFrom _ _ -> untaken stamp run

{- | Chief's plain answer or park in a run another session leads: the log
would tell it as the user's own, given in that session. A question the run
does not hold is left to the command's own refusal. Nothing is logged.
-}
unmarked :: Answerer -> Text -> Stamp -> Loaded -> Maybe Failure
unmarked answerer raw stamp run = case answerer of
    NotKnownChief -> Nothing
    ByChief -> do
        claim <- latestClaim (keptLines run)
        Monad.guard (Just claim.session /= stamp.session)
        qid <- either (const Nothing) Just (answeredQid run.state raw)
        Just
            ( Failure
                BadInput
                ("run " <> runIdText run.state.run)
                ( "session "
                    <> sessionText claim.session
                    <> " leads it, and a plain answer or park by chief would be taken as the user's own there"
                )
                ( pure
                    (relayForm (qidText qid) `commented` "once the user answered it")
                )
            )

{- | A session that never took the run over, after its lead handed it over
('Hook.awaitsTakeOver'), neither advances nor records it: its @state init
--resume@ logs the restart that tells the advice the lead's agents are gone,
so a RESUME names a fresh agent, never a message to one that ended. Nothing
is logged.
-}
untaken :: Stamp -> Loaded -> Maybe Failure
untaken stamp run =
    if Hook.awaitsTakeOver stamp.session (keptLines run)
        then
            Just
                ( Failure
                    BadInput
                    ("run " <> runIdText run.state.run <> " waits for this session to take it over")
                    "its lead handed the run over, and only the session that takes it over leads it"
                    ( pure
                        ( resumeInit run.state.run
                            <> ", run alone, takes the run over and binds this session; then `state next`"
                        )
                    )
                )
        else Nothing

{- | Why a command plans no events: a failure it only tells, or a refusal it
also logs as @refused@.
-}
data Unplanned = Told Failure | Refusing CommandRefusal

-- | A failure that logs nothing.
unlogged :: Either Failure a -> Either Unplanned a
unlogged = Bifunctor.first Told

-- | Rows are numbered from 1 in the order written, @started@ first.
nextSeq :: Loaded -> Natural
nextSeq run = run.rows + 1

{- | The qid of a question the next line asks: that line's id, as CloudEvents'
@id@ names its event. A plan puts its question's line first, or counts on
from this. No line of a plan is skipped alone: a plan already logged drops
whole, so its seqs hold.
-}
nextAsk :: Loaded -> QId
nextAsk run = QId run.state.run (nextSeq run)

stamped :: Stamp -> Source -> RunId -> Natural -> Event -> Envelope
stamped stamp source run n event =
    Envelope
        { source
        , seq = n
        , ts = stamp.ts
        , run
        , head = stamp.head
        , session = stamp.session
        , event
        }

{- | 'onRun' for a command that may hand back or answer. A hand-back it
delivers under a parent is recorded in the parent's run too, and an answer
it gives is written down to the child that asked, once this run's lock is
released, as init's spawn is ('spawnedIn').
-}
handingBack ::
    (Shell es) =>
    Steps ->
    (Stamp -> Loaded -> (Appending, Either Failure Output)) ->
    Eff es (Ran Text)
handingBack steps act =
    appendingOn locked >>= \case
        NoRun -> pure NoRun
        Ran result -> Ran <$> traverse released result
  where
    locked stamp run =
        let (new, result) = endedBy act stamp run
            handed (out, ended) = (out.text, upOf run new.events =<< out.handback, out.down, ended)
         in (new, handed <$> result)
    released (text, up, down, ended) = do
        above <- maybe (pure "") (handedUp steps) up
        below <- maybe (pure "") answeredDown down
        -- Last: it may remove the directory this command runs in.
        gone <- maybe (pure "") runWorktreesRemoved ended
        pure (text <> above <> below <> gone)

{- | The command, also telling its run when its worktrees go
('leaving'): its own when it hands the run back, its relay worktree when
it leaves the run over.
-}
endedBy ::
    (Stamp -> Loaded -> (Appending, Either Failure Output)) ->
    Stamp ->
    Loaded ->
    (Appending, Either Failure (Output, Maybe Over))
endedBy act stamp run =
    let (new, result) = act stamp run
        lead out = maybe Place.LeadWorks (const Place.LeadHandsBack) out.handback
     in (new, (\out -> (out, leaving (lead out) run new.events)) <$> result)

{- | The run and which of its worktrees go once these events are in: its
own by what its lead did ('Place.ownWorktreeGoes'), its relay worktree
once the run is over ('Place.relayWorktreeGoes'). The one decision of
every path that ends a run, each of which then removes them
('runWorktreesRemoved').
-}
leaving :: Place.Lead -> Loaded -> [Envelope] -> Maybe Over
leaving lead run new = do
    after <-
        either (const Nothing) Just (replay run.g (NonEmpty.appendList run.logged new))
    let standing = State.standingOf after
        own = Place.ownWorktreeGoes lead standing
        relay = do
            Monad.guard (Place.relayWorktreeGoes standing)
            origin <- Relay.origin (keptEvents run <> map (.event) new)
            Place.launchRelayWorktree origin run.state.run
    Monad.guard (own || isJust relay)
    Just Over {run = run.state.run, own, relay}

{- | A run whose worktrees go: its own, if it goes and the run has one,
and the relay worktree its launch dir names, if one stands there.
-}
data Over = Over {run :: RunId, own :: Bool, relay :: Maybe AbsPath}

{- | A child run's hand-back to its parent: the parent, the child's run, its
role, what makes the hand-back one, and the text.
-}
data Up = Up
    { parent :: Parent
    , child :: RunId
    , role :: AgentRole
    , once :: Text
    , text :: Text
    }

{- | A question is handed up once, whatever the child's log grew by since,
as @state next@ delivers it again until its answer comes; any other
hand-back once per line of the child's log, so a CI awaited again after a
resume is news.
-}
upOf :: Loaded -> [Envelope] -> Text -> Maybe Up
upOf run new text = case run.state.start.principal of
    ByUser _ -> Nothing
    -- Its caller holds no run to record the hand-back in: the agent reads it from the reply.
    ByCaller _ -> Nothing
    ByRole parent _ _ ->
        Just
            ( Up
                parent
                run.state.run
                (Role.role (runFlowName run.state.start.flow)).name
                once
                text
            )
  where
    once =
        maybe
            (tshow (run.rows + genericLength new))
            qidText
            (asks =<< either (const Nothing) (.token) (parseHandback text))
    asks = \case
        Handback.NeedsDecision (Handback.Asks question) -> Just question.qid
        Handback.NeedsDecision (Handback.StuckOn _) -> Nothing
        Handback.NeedsDecision (Handback.PlanWrong _) -> Nothing
        Handback.NeedsDecision (Handback.Untyped _) -> Nothing
        Handback.Ready _ -> Nothing
        Handback.Await _ _ -> Nothing
        Handback.AwaitHandover _ -> Nothing
        Handback.Blocked _ -> Nothing
        Handback.Failed _ -> Nothing

{- | The child's hand-back, appended to its parent's log under the parent's
lock by ids hashed from the child's run and what makes the hand-back one: a
repeated command appends it once. The ids alone skip only events typed alike: typed again
against a parent that moved on, a repeat would refuse or add others. A refusal or an outage does not fail the child's command,
which tells it; the parent's @state next@ names a child that ended unrecorded.
The parent's registered files are not read, so a parent this ends
re-snapshots none (a known gap).
-}
handedUp :: (Shell es) => Steps -> Up -> Eff es Text
handedUp steps up =
    try (onLog append up.parent.run) <&> \case
        Right (Right ()) -> ""
        Right (Left failure) -> told (failure.what <> " - " <> failure.why)
        Left (e :: IOException) -> told (tshow e)
  where
    sources = Hook.handedUpSources up.child up.once
    append stamp run
        | loggedAlready run.logged sources = ([], Right ())
        | otherwise = case record stamp run sources (unlogged (planned stamp run)) of
            -- The child tells its refusal; the parent's log does not keep it.
            (_, Left failure) -> ([], Left failure)
            (new, Right _) -> (new, Right ())
    told why =
        "parent: "
            <> why
            <> "\nfix: hand back as printed; the parent's state next catches it\n"
    planned stamp run = case up.parent.link of
        InFan _ ->
            Bifunctor.first
                (handbackFailure run.state up.role (Just up.child))
                ( handbackPlan
                    steps
                    stamp.head
                    run.g
                    run.state
                    (nextAsk run)
                    up.role
                    Nothing
                    (Just up.child)
                    Nothing
                    up.text
                )
        Direct -> directPlan run.state up.child up.text

-- | A direct child's hand-back as its parent records it: its question, if it asks one.
directPlan :: RunState -> RunId -> Text -> Either Failure Plan
directPlan state child message = do
    typed <-
        Bifunctor.first
            unread
            (typeDirectHandback state child =<< parseHandback message)
    Right (Plan typed.events (\_ new -> recorded new))
  where
    unread refusal = Failure BadInput "the hand-back" (refusalText refusal) (pure "state help")

{- | An answer on its way down: the run that holds it, the child that asked
it of that run, the question and its answer.
-}
data Down = Down {above :: RunId, child :: RunId, qid :: QId, sent :: Sent}

-- | What goes down: the answer and who decided it, or why the question is parked.
data Sent = Replied Ask.Reply Decider | ParkedFor OneLine

-- | The event that writes it in the child's log, and the command that writes it there by hand.
sentEvent :: Down -> (Event, Text)
sentEvent down = case down.sent of
    Replied reply decider ->
        ( OfQuestion (Answered down.qid reply (ParentRun down.above) decider)
        , "state answer "
            <> qidText down.qid
            <> otherFlag reply
            <> shellWord (Ask.replyWords reply)
            <> " --by "
            <> runIdText down.above
        )
    ParkedFor why ->
        ( OfQuestion (QuestionParked down.qid why)
        , "state answer " <> qidText down.qid <> " --park " <> shellWord (oneLineText why)
        )
  where
    otherFlag = \case
        Ask.Chose _ -> " "
        Ask.Other _ -> " --other "

{- | The answer the run holds to the question, or why it parked it, for the
child that asked it: a fan-out's live child that asked it, in any of its
hand-backs, wherever the run's step is, else the direct child it came up
from. A fan-out's child that stopped, its stop asked here, is neither.
-}
downOf :: RunState -> RunState -> QId -> Maybe Down
downOf before after qid = do
    asker <-
        listToMaybe
            [(.child.run) found | fan <- fans, Just found <- [Work.askerOf fan qid]]
            <|> listToMaybe
                [ run
                | open <- maybeToList (State.pendingAt before qid)
                , ChildRun run <- [open.asking.from]
                , run `notElem` [childRun.child.run | fan <- fans, childRun <- fan.children]
                ]
    sent <-
        listToMaybe
            [ Replied reply decider
            | (answered, _, reply) <- State.given after
            , answered == qid
            ]
            <|> (ParkedFor <$> State.parkedFor after qid)
    Just (Down after.run asker qid sent)
  where
    fans = Map.elems before.fans
    -- The run's own ruling holds no answer: its agent gave it in its session.
    decider =
        maybe InAgentSession (.decider) (find ((== qid) . (.about.qid)) after.answers)

{- | The answer, appended to the asking child's log under its lock by ids
hashed from both runs and the question, so a retry appends it once; then on
down from that child, to the run that asked it first. A refusal or an
outage below does not fail the answer, which tells it with the command that
writes it there by hand: from the child's worktree, which the route hook
lets its parent's answer reach.
-}
answeredDown :: (Shell es) => Down -> Eff es Text
answeredDown down =
    try (onLog write down.child) >>= \case
        Right (Right (before, below)) -> maybe (pure "") answeredDown (downOf before below down.qid)
        Right (Left failure) -> told (failure.what <> " - " <> failure.why) <$> Log.placeOf down.child
        Left (e :: IOException) -> told (tshow e) <$> Log.placeOf down.child
  where
    (event, byHand) = sentEvent down
    source = case down.sent of
        Replied _ _ -> Hook.answeredDownSource link down.qid
        ParkedFor why -> Hook.parkedDownSource link down.qid why
    link = ParentChild {parent = down.above, child = down.child}
    -- The answering run tells a refusal; the child's log does not keep it.
    write stamp run =
        fmap (\(_, after) -> (run.state, after.state))
            <$> loggedAll stamp run [(source, event)]
    -- Not the fan's stored worktree: @state move@ leaves it stale.
    told why top =
        "child "
            <> runIdText down.child
            <> ": "
            <> why
            <> "\nfix: "
            <> maybe
                (byHand <> ", in run " <> runIdText down.child <> "'s worktree")
                (`cdThen` byHand)
                top
            <> "\n"

-- | The worktree's run, locked for one command.
onRun ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es, RoFileSystem :> es) =>
    (Stamp -> Loaded -> ([Envelope], Either Failure a)) -> Eff es (Ran a)
onRun act = appendingOn (\stamp run -> Bifunctor.first eventsOnly (act stamp run))

-- | 'onRun' for a command that appends blobs beside its events.
appendingOn ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es, RoFileSystem :> es) =>
    (Stamp -> Loaded -> (Appending, Either Failure a)) -> Eff es (Ran a)
appendingOn act =
    worktreeHere >>= \case
        Left failure -> pure (Ran (Left failure))
        Right top -> runAt top >>= maybe (pure NoRun) (appendingLog act)

-- | The run, locked for one command.
onLog ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    (Stamp -> Loaded -> ([Envelope], Either Failure a)) ->
    RunId ->
    Eff es (Either Failure a)
onLog act run = orNoRun <$> onRunLog act run

onRunLog ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    (Stamp -> Loaded -> ([Envelope], Either Failure a)) -> RunId -> Eff es (Ran a)
onRunLog act = appendingLog (\stamp loaded -> Bifunctor.first eventsOnly (act stamp loaded))

-- | 'onRunLog' for a command that appends blobs beside its events.
appendingLog ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    (Stamp -> Loaded -> (Appending, Either Failure a)) -> RunId -> Eff es (Ran a)
appendingLog act run = do
    stamp <- now
    Log.appending run (loadedThen run (act stamp))

{- | 'onRunLog', the command also given the live runs the store places at
this worktree, read under the same lock ('Log.appendingBeside').
-}
onLogAt ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    AbsPath ->
    ([Place.Held] -> Stamp -> Loaded -> ([Envelope], Either Failure a)) ->
    RunId ->
    Eff es (Ran a)
onLogAt top act run = do
    stamp <- now
    Log.appendingBeside (Log.PlacedAt (absPathText top)) run $ \others ->
        loadedThen run (Bifunctor.first eventsOnly . act (heldIn others) stamp)

-- | A decision over the run's log, loaded and replayed; a log that does not read or replay decides nothing.
loadedThen ::
    RunId ->
    (Loaded -> (Appending, Either Failure a)) ->
    Either Log.Unread Log.Logged ->
    (Appending, Ran a)
loadedThen = loadedBy replayed

-- | 'loadedThen', the log replayed so.
loadedBy ::
    (RunId -> NonEmpty Envelope -> Either Failure (OpenGraph, RunState)) ->
    RunId ->
    (Loaded -> (Appending, Either Failure a)) ->
    Either Log.Unread Log.Logged ->
    (Appending, Ran a)
loadedBy replaying run act stored = case loaded of
    Left failure -> (eventsOnly [], Ran (Left failure))
    Right Nothing -> (eventsOnly [], NoRun)
    Right (Just found) -> Ran <$> act found
  where
    loaded = do
        logged <- Bifunctor.first (unreadRefusal run) stored
        for (nonEmpty logged.events) $ \events -> do
            (g, state) <- replaying run events
            Right (Loaded g state {seen = state.seen <> logged.seen} events logged.rows)

{- | The live runs among these logs, with their notes: one that does not read
or replay holds no worktree, as a dead run must never block one.
-}
heldIn :: [(RunId, Either Log.Unread Log.Logged)] -> [Place.Held]
heldIn logs =
    [ Place.Held state.run state.start.notes
    | (state, Lifecycle.RunActive, _) <- placedStates logs
    ]

{- | The run here: the live run the store places at this worktree's top,
else the run it placed there last, which ended.
-}
runAt :: (Log :> es) => FilePath -> Eff es (Maybe RunId)
runAt top = liveAt top >>= maybe (Log.lastAt top) (pure . Just)

-- | The run of the worktree here ('runAt'): none in no worktree.
runHere :: (Git :> es, Log :> es) => Eff es (Maybe RunId)
runHere = worktreeHere >>= either (const (pure Nothing)) runAt

-- | The live run the store places at this worktree's top ('heldIn'), read without the lock.
liveAt :: (Log :> es) => FilePath -> Eff es (Maybe RunId)
liveAt top = fmap (.run) . listToMaybe <$> heldAt top

-- | The live runs the store places at this worktree's top, read without the lock.
heldAt :: (Log :> es) => FilePath -> Eff es [Place.Held]
heldAt top = heldIn <$> (logsOf =<< Log.activeAt top)

-- | Each run's log, read without the lock.
logsOf ::
    (Log :> es) => [RunId] -> Eff es [(RunId, Either Log.Unread Log.Logged)]
logsOf = traverse (\run -> (run,) <$> Log.readUntil run Nothing)

-- | A run command's outcome: no run to command, or the command's own.
data Ran a = NoRun | Ran (Either Failure a)

orNoRun :: Ran a -> Either Failure a
orNoRun = \case
    NoRun -> Left noRun
    Ran result -> result

-- | 'orNoRun' for a run the command names, wherever it runs.
orNoSuchRun :: RunId -> Ran a -> Either Failure a
orNoSuchRun run = \case
    NoRun -> Left (noSuchRun run)
    Ran result -> result

noRun :: Failure
noRun =
    Failure
        BadInput
        "no run in this worktree"
        "no state init ran here"
        (pure initFix)

{- | A command that found no run here ('noRun') fixed by what the session
@STATE_SESSION@ names: its bound run's worktree, else the init its lead skill
begins. Only @main@ knows the command line, so the fix is named there.
-}
noRunAware ::
    (Shell es) => [Text] -> Eff es (Either Failure a) -> Eff es (Either Failure a)
noRunAware argv act =
    act >>= \case
        Left failure
            | failure == noRun ->
                Left . (\unbound -> failure {fixes = Route.initFixes unbound})
                    <$> unboundHere (rerunWith [] argv)
        result -> pure result

-- | What the session knows with no run here, for this command ('Route.Unbound').
unboundHere :: (Shell es) => Text -> Eff es Route.Unbound
unboundHere command = do
    slot <- stateSession >>= (`slotFor` Main)
    slotBinding slot >>= \case
        Just run -> maybe (Route.BoundGone run) (`Route.BoundAt` command) <$> standingRun run
        Nothing -> Route.NewRun . fromMaybe EngineerSkill <$> skillBegun slot

{- | A log replayed under the flow its first line starts, with the graph
that replays it, which its appends then walk: the flow's current graph. A log
it refuses tells why.
-}
replayed :: RunId -> NonEmpty Envelope -> Either Failure (OpenGraph, RunState)
replayed = replayedBy replay

{- | 'replayed', each line the flow's graph has no edge for dropped
('Fold.replayLenient'): only a line that needs no edge, as a gap's status or
source does, may be appended to the run it reaches.
-}
replayedLeniently ::
    RunId -> NonEmpty Envelope -> Either Failure (OpenGraph, RunState)
replayedLeniently = replayedBy Fold.replayLenient

replayedBy ::
    (OpenGraph -> NonEmpty Envelope -> Either State.Refusal RunState) ->
    RunId ->
    NonEmpty Envelope ->
    Either Failure (OpenGraph, RunState)
replayedBy replaying run logged@(first :| _) = do
    start <-
        maybe (Left (unreplayed run notStarted)) Right (Fold.runStart first.event)
    let current = graphOf (runFlowName start.flow)
        -- Any Fuel: only what and why are read.
        told = explain current (strictness start) unrecorded Out
    state <- Bifunctor.first (unreplayed run . told) (replaying current logged)
    Right (current, state)

{- | @state init@: idempotent, as a retried brief runs it again: the live
run in these notes at this worktree, or at its own ('Place.childWorktree'),
resumes. A child names its parent's run, which must exist before this one
starts. A worktree holds one live run: init places one beside another
('Place.place') in a worktree of its own, or refuses it, deciding under the
store's write lock over the live runs it reads there, so two inits at once
never both start.

On success it prints two lines, the second the interface a hook parses,
the run's binding ('renderBinding'), then, for a run in a worktree of its
own, the @cd@ to it, where every later command runs:

> started <id>            (or: resumed <id>)
> run <id>
> cd <its worktree>
-}
initRun :: (Shell es) => FilePath -> InitArgs -> Eff es (Either Failure Text)
initRun here args = do
    -- Every read before the first write, the first refusal told.
    inThese <- placedStates <$> (logsOf =<< Log.inNotes notes)
    began <- startOf args
    repo <- originRepoHere
    home <- stateHomeHere
    budget <- runDeadline
    offered <- toolsOffered
    runExceptT $ do
        worktree <- except (topPath here)
        Begin {principal, flow, fuel} <- except began
        deadline <- except budget
        held <- except (heldByNotes notes home worktree inThese)
        lift (FileSystem.createDirectory notes)
        stamp <- lift now
        (verb, run, at) <- case held of
            -- A retry after the parent's spawned or the worktree's add failed does it now.
            Just (run, at) -> pure ("resumed", run, at)
            Nothing -> do
                fresh <- lift newRunId
                let start at =
                        Start
                            { flow
                            , notes = notes
                            , principal
                            , interface = interfaceOf principal <> offered
                            , worktree = at
                            , repo
                            , deadline
                            }
                at <-
                    ExceptT $
                        startedAt
                            here
                            stamp
                            fresh
                            (placed principal worktree (ownWorktree home fresh))
                            (firstEvents args.goal fuel . start)
                pure ("started", fresh, at)
        -- Its own worktree added before the parent takes the child, as the parent's spawned names it.
        next <-
            if Just at == ownWorktree home run
                then cdLine at <$ ExceptT (ownWorktreeAdded at stamp.head)
                else pure nextLine
        -- The run line only once the parent took the child: a refused child binds nothing.
        ExceptT (takenBy principal run at)
        pure (runLines verb run <> next)
  where
    notes = shellPathText args.notes
    -- Where the new run starts, by 'Place.place': its own worktree needs the kernel's directory.
    placed principal worktree own held = case Place.place principal held of
        Place.Here -> Right worktree
        Place.Own -> maybe (Left noStateHome) Right own
        Place.Refuse holder -> Left (initRefused principal ("--notes " <> Text.pack notes) holder)

{- | The live run in these notes at this worktree or at its own, and where it
works; none where they are free. The refusal names the run that keeps them:
one live elsewhere, or one that ended here.
-}
heldByNotes ::
    FilePath ->
    Maybe Place.StateHome ->
    AbsPath ->
    [(RunState, Lifecycle.Standing, AbsPath)] ->
    Either Failure (Maybe (RunId, AbsPath))
heldByNotes notes home worktree runs =
    case ( [(state, at) | (state, Lifecycle.RunActive, at) <- runs, atThis state at]
         , [(state, at) | (state, Lifecycle.RunActive, at) <- runs, at /= worktree]
         , [ (state, refusal)
           | (state, standing, at) <- runs
           , atThis state at
           , Just refusal <- [Place.ended state.run standing]
           ]
         ) of
        ((state, at) : _, _, _) -> Right (Just (state.run, at))
        -- Live elsewhere: init --resume takes it over, in its worktree while that is one, else here.
        ([], (state, at) : _, _) ->
            Left
                ( Failure
                    BadInput
                    ("--notes " <> Text.pack notes)
                    ("unfinished run " <> runIdText state.run <> " keeps them in " <> pathText at)
                    (pure (resumeInit state.run))
                )
        -- One that ended leaves its notes to no other start here: a 10x's next round gives its engineer a fresh dir.
        ([], [], (state, refusal) : _) ->
            Left
                ( placeRefused
                    ("--notes " <> Text.pack notes <> ", run " <> runIdText state.run)
                    refusal
                )
        ([], [], []) -> Right Nothing
  where
    atThis state at = at == worktree || Just at == ownWorktree home state.run

{- | What the kernel itself offers a run of this principal. A subagent has no
wakes, notifications or background of its own (#351 s4). Hooks run in it, but
a child's hand-back is its own state's to record in the parent.
-}
interfaceOf :: Principal -> Set Ask.Op
interfaceOf = \case
    ByUser _ -> Set.fromList [Ask.AskUser, Ask.Await, Ask.Notify, Ask.Hooks, Ask.Background]
    ByRole {} -> Set.empty
    ByCaller _ -> Set.empty

{- | The new run's first events. The goal is the user's first instruction. The
run starts at its root's Fuel step: a Fuel given takes it at once.
-}
firstEvents :: Maybe Verbatim -> Maybe Fuel -> Start -> [Event]
firstEvents goal fuel start =
    concat
        [ [OfEngine (Started start)]
        , [ OfNote (Instructed (Instruction GoalInstruction text Nothing) Nothing)
          | text <- toList goal
          ]
        , [Took mempty (outcome (LevelSet level)) | level <- toList fuel]
        ]

{- | The new run's first events written, where the live runs beside it, read
under the store's write lock, leave it a place; its worktree is returned.
-}
startedAt ::
    (Shell es) =>
    FilePath ->
    Stamp ->
    RunId ->
    (Maybe Place.Held -> Either Failure AbsPath) ->
    (AbsPath -> [Event]) ->
    Eff es (Either Failure AbsPath)
startedAt here stamp fresh placed events =
    Log.appendingBeside (Log.PlacedAt here) fresh $ \others -> \case
        Right Log.Logged {rows = 0} -> case placed (Place.heldBy fresh (heldIn others)) of
            Right at ->
                (eventsOnly (zipWith (stamped stamp Cli fresh) [1 ..] (events at)), Right at)
            Left failure -> (eventsOnly [], Left failure)
        -- Eight random hex digits may meet a run of the same id.
        _ ->
            ( eventsOnly []
            , Left
                ( Failure
                    Outage
                    ("run id " <> runIdText fresh)
                    "another run in the store has it"
                    (pure "retry the same state init")
                )
            )

-- | The started child told to the parent task that spawned it; nothing for any other run.
takenBy ::
    (Shell es) => Principal -> RunId -> AbsPath -> Eff es (Either Failure ())
takenBy principal run at = case principal of
    ByRole parent _ _ -> case parent.link of
        InFan task -> spawnedIn parent.run run task (absPathText at)
        -- No fan-out to tell: the store's runs.parent links it.
        Direct -> pure (Right ())
    ByUser _ -> pure (Right ())
    ByCaller _ -> pure (Right ())

{- | The kernel's directory ('stateHome'), its symlinks resolved, as a child
run's own worktree is named under it ('Place.StateHome'); none where neither
@XDG_STATE_HOME@ nor @HOME@ is absolute.
-}
stateHomeHere ::
    (Environment :> es, RoFileSystem :> es) => Eff es (Maybe Place.StateHome)
stateHomeHere =
    (stateHome <$> lookupEnv "XDG_STATE_HOME" <*> lookupEnv "HOME")
        >>= traverse (fmap Place.StateHome . FileSystem.resolved)

-- | The run's own worktree, were it a child placed in one ('Place.childWorktree').
ownWorktree :: Maybe Place.StateHome -> RunId -> Maybe AbsPath
ownWorktree home run = (`Place.childWorktree` run) =<< home

noStateHome :: Failure
noStateHome =
    Failure
        Outage
        "the child's own worktree"
        "neither XDG_STATE_HOME nor HOME is an absolute path, so it has no place"
        (pure "export HOME, then retry the same state init")

{- | The next line of a run in a worktree of its own, its @cd@ in the
command: a lead that chains its next calls behind init in the parent's
directory would hit the parent run with a bare @cd@ line.
-}
cdLine :: AbsPath -> Text
cdLine at = "next: cd " <> pathWord (absPathText at) <> " && state next\n"

-- | A child run's own worktree at its path, detached at HEAD ('worktreeAdded').
ownWorktreeAdded ::
    (Git :> es, RoFileSystem :> es) =>
    AbsPath -> Maybe Sha -> Eff es (Either Failure ())
ownWorktreeAdded at sha =
    Bifunctor.first failed <$> worktreeAdded at sha
  where
    failed = \case
        NoCommit ->
            refused
                "HEAD names no commit to start it at"
                (pure "commit, then retry the same state init")
        GitRefused why -> refused why (pure "retry the same state init")
    refused = Failure Outage ("the child's own worktree " <> pathText at)

-- | Why git added no worktree: no commit to start it at, or git refused, and why.
data NotAdded = NoCommit | GitRefused Text

-- | Why git added no worktree at a commit the ref names.
whyNotAdded :: Branch -> NotAdded -> Text
whyNotAdded (Branch ref) = \case
    NoCommit -> ref <> " names no commit to start it at"
    GitRefused why -> why

{- | A worktree of the repo the directory is in, at its path, detached at
the commit, where git has none: a retry finds the one it added. A worktree
removed by hand, which git still records, is pruned first, as git refuses
its path.
-}
worktreeAdded ::
    (Git :> es, RoFileSystem :> es) =>
    AbsPath -> Maybe Sha -> Eff es (Either NotAdded ())
worktreeAdded at sha =
    isWorktree at >>= \case
        True -> pure (Right ())
        False -> runExceptT $ do
            commit' <- except (maybe (Left NoCommit) Right sha)
            byGit Git.worktreePrune
            byGit (Git.worktreeAdd (absPathText at) commit')
  where
    byGit = ExceptT . fmap (Bifunctor.first GitRefused)

{- | The worktrees of a run that is over removed: its own with its
changes, and its relay worktree only while it has none ('Git.IfClean': no
ignored file, no commit only its HEAD reaches), as a session the relay
started there may have left work in it. Run it last, as it may
remove the directory the command runs in.
-}
runWorktreesRemoved ::
    (Environment :> es, Git :> es, Log :> es, RoFileSystem :> es) =>
    Over -> Eff es Text
runWorktreesRemoved over = do
    home <- stateHomeHere
    own <-
        maybe
            (pure "")
            (\at -> worktreeRemoved over.run at Git.Forced)
            (Monad.guard over.own *> ownWorktree home over.run)
    relay <-
        maybe (pure "") (\at -> worktreeRemoved over.run at Git.IfClean) over.relay
    pure (own <> relay)

{- | A worktree of a run that is over removed: nothing for one already
gone. It stays while another live run works there ('Place.heldBy'), as one
resumed or started in it after this run ended does. The lock chief put on it
to keep it for the run goes first; any other lock keeps it. That and what git
refused are told, never failing the command that ended the run. Git runs
inside the worktree, as it removes one only from a repo that has it, and
the command may run in another, as a 10x run's lead does in its own.

The live runs are read without the lock: a run taking the worktree over
during the removal is a race too rare to lock git's removal for.
-}
worktreeRemoved ::
    (Git :> es, Log :> es, RoFileSystem :> es) =>
    RunId -> AbsPath -> Git.Removal -> Eff es Text
worktreeRemoved run at removal =
    isWorktree at >>= \case
        False -> pure ""
        True -> do
            live <- heldAt (absPathText at)
            case Place.heldBy run live of
                Just other -> pure (stays (holds other))
                Nothing ->
                    FileSystem.inDirectory
                        (absPathText at)
                        ( Git.worktreeUnlock byChief (absPathText at)
                            >>= either
                                (pure . Left)
                                (const (Git.worktreeRemove (absPathText at) removal))
                        )
                        <&> either stays (const "")
  where
    stays why = "worktree " <> pathText at <> " stays: " <> why <> "\n"

-- | Whether a worktree's top is at this path.
isWorktree :: (Git :> es, RoFileSystem :> es) => AbsPath -> Eff es Bool
isWorktree at = (== Just (absPathText at)) <$> toplevelAt (absPathText at)

{- | Why a run may not start at this worktree another live run holds: a
child of another parent is told where it gets one of its own.
-}
initRefused :: Principal -> Text -> Place.Held -> Failure
initRefused principal what held = case principal of
    ByRole parent _ _ ->
        Failure
            BadInput
            what
            (holds held)
            ( pure
                ( "run this init from run "
                    <> runIdText parent.run
                    <> "'s worktree, where its child gets a worktree of its own, or from a worktree no run holds"
                )
            )
    ByUser _ -> placeRefused what (Place.HeldBy held)
    ByCaller _ -> placeRefused what (Place.HeldBy held)

-- | Each run's state, standing and the worktree its log places it at; one that does not read or replay is none.
placedStates ::
    [(RunId, Either Log.Unread Log.Logged)] ->
    [(RunState, Lifecycle.Standing, AbsPath)]
placedStates logs =
    [ (state, State.standingOf state, worktreeOf state.start (first :| rest))
    | (run, Right Log.Logged {events = first : rest}) <- logs
    , Right (_, state) <- [replayed run (first :| rest)]
    ]

{- | Why a run may not work at this worktree, with the fix: the one builder
of the refusals of init, init --resume and move, told of what the call
named: an init's notes dir, the run taken over, a move's target.
-}
placeRefused :: Text -> Place.Refusal -> Failure
placeRefused what = \case
    Place.Stopped run stop ->
        Failure
            BadInput
            what
            ("it stopped: " <> stopText stop <> ", so it works in no worktree")
            (pure (reopenInit run "\"<why>\"" <> " takes it over where it stopped"))
    Place.Finished ->
        Failure
            BadInput
            what
            "it finished, so it works in no worktree"
            (pure "state init --notes <a new dir> starts a new run")
    Place.HeldBy held ->
        Failure
            BadInput
            what
            (holds held)
            (pure "state next goes on with it, or state stop <reason> <why> ends it")

-- | Why a worktree is held: by the live run, whose notes are named.
holds :: Place.Held -> Text
holds held =
    "the worktree holds unfinished run "
        <> runIdText held.run
        <> " in "
        <> Text.pack held.notes

{- | @state init --resume <run>@: the run taken over, a stopped one reopened
when @--reopen@ says why ('relocated'). It stays at the worktree its log
places it in while that still is one, which the @cd@ line names, whichever
worktree the caller is in: only @state move@ moves a run whose worktree
stands. A run whose worktree is gone moves to this one, but a child's own
worktree under the state home is told how to add it back. Then its
registered files the notes dir lost are restored ('restored'), its run line
printed, which binds the caller ('Hook.bindOf'), then its resume packet and
the run line again: the bind survives a @head@ or a @tail@ of the long
output.
-}
takeOverRun ::
    (Shell es) => RunId -> Maybe Text -> FilePath -> Eff es (Either Failure Text)
takeOverRun run reopen here = do
    own <- (`ownWorktree` run) <$> stateHomeHere
    at <-
        onLog
            (\_ loaded -> ([], Right (worktreeOf loaded.state.start loaded.logged)))
            run
    case at of
        Right placed ->
            isWorktree placed >>= \case
                True -> takenOver (Right placed) (cdLine placed)
                False | Just placed == own -> pure (Left (ownGone placed))
                False -> takenOverHere
        Left _ -> takenOverHere
  where
    takenOverHere = takenOver (topPath here) ""
    takenOver top cd = runExceptT $ do
        loaded <-
            ExceptT . relocated ("run " <> runIdText run) run reopen =<< except top
        files <- lift (restored loaded)
        text <- ExceptT (resumePacket (Just run) Nothing)
        pure
            (runLines "resumed" run <> files <> cd <> text <> renderBinding run <> "\n")
    ownGone path =
        Failure
            BadInput
            ("run " <> runIdText run)
            ("its own worktree " <> pathText path <> " is gone")
            -- Git still records a worktree whose directory was deleted, and refuses its path until pruned.
            ( pure
                ( "git worktree prune && git worktree add --detach "
                    <> pathWord (absPathText path)
                    <> ", then "
                    <> maybe (resumeInit run) (reopenInit run . shellWord) reopen
                )
            )

-- | What init prints of its run: the verb and the run, then the binding line a hook parses ('Hook.bindOf').
runLines :: Text -> RunId -> Text
runLines verb run =
    Text.unlines [verb <> " " <> runIdText run, renderBinding run]

{- | The run placed at this worktree, under the store's write lock over the
live runs there ('relocate'): reopened first when a why is given, then its
move logged when it was elsewhere, in one append. The fold alone refuses a
reopen: of a run that did not stop, or that finished. Its log as it was
before.
-}
relocated ::
    (Shell es) =>
    Text -> RunId -> Maybe Text -> AbsPath -> Eff es (Either Failure Loaded)
relocated what run reopen top =
    fmap (either absurd id) <$> relocatedIf (const (Right ())) what run reopen top

{- | 'relocated', if this check of the run's log allows it, read under the same
lock: its refusal is the inner one, and logs nothing.
-}
relocatedIf ::
    (Shell es) =>
    (Loaded -> Either refusal ()) ->
    Text ->
    RunId ->
    Maybe Text ->
    AbsPath ->
    Eff es (Either Failure (Either refusal Loaded))
relocatedIf check what run reopen top = do
    repo <- FileSystem.inDirectory (absPathText top) originRepoHere
    onLogAt
        top
        ( \held stamp loaded -> case check loaded of
            Left refusal -> ([], Right (Left refusal))
            Right () -> fmap Right <$> moved repo held stamp loaded
        )
        run
        <&> orNoSuchRun run
  where
    moved repo held stamp loaded =
        case commit stamp loaded (map (Cli,) reopening) of
            Left refusal ->
                (loaded <$)
                    <$> record stamp loaded [] (Left (Refusing (FoldRefused refusal)))
            Right (_, reopened) ->
                case relocate
                    run
                    (State.standingOf reopened.state)
                    (worktreeOf loaded.state.start loaded.logged)
                    top
                    held of
                    Stays -> logging reopening
                    Moves -> logging (reopening <> [OfEngine (WorktreeMoved top repo)])
                    Place.Refused refusal -> ([], Left (placeRefused what refusal))
      where
        reopening = maybe [] (pure . OfEngine . Reopened) reopen
        logging events =
            (loaded <$)
                <$> record stamp loaded (repeat Cli) (Right (Plan events (\_ _ -> mempty)))

{- | The files the run registered under its notes dir, of a kind that keeps
its bytes, each written from its newest snapshot where the notes dir lacks
it: a file there wins, as it may be newer. Each restored is named.
-}
restored :: (Shell es) => Loaded -> Eff es Text
restored loaded = do
    FileSystem.createDirectory notes
    Text.concat <$> traverse restore files
  where
    notes = loaded.state.start.notes
    files =
        filter
            (equalFilePath notes . takeDirectory . absPathText . (.ref.path))
            (keptFiles loaded.logged)
    restore file =
        Log.blob file.ref.sha256 >>= \case
            Nothing -> pure ""
            Just (Blob bytes) ->
                FileSystem.writeNew (absPathText file.ref.path) bytes <&> \case
                    True -> "restored " <> pathText file.ref.path <> "\n"
                    False -> ""

{- | @state move@: the worktree's run moves to the worktree the directory is
in, as a run started in the wrong worktree must. Its notes stay, so the
parent's and the children's logs still name them; the parent's record of the
child's worktree goes stale, which nothing reads. Only the move is logged:
hooks and commands find the run where the store places it.
-}
moveRun :: (Shell es) => FilePath -> FilePath -> Eff es (Either Failure Text)
moveRun here target = do
    -- Every read before the first write, the first refusal told.
    run <- runAt here
    to <- worktreeAt target
    runExceptT $ do
        moving <- except (maybe (Left noRun) Right run)
        toTop <- except (topPath =<< elsewhere =<< to)
        ExceptT (relocated (Text.pack target) moving Nothing toTop)
            $> "moved "
                <> runIdText moving
                <> " to "
                <> pathText toTop
                <> "\n"
                <> nextLine
  where
    elsewhere toTop
        | equalFilePath toTop here =
            Left
                ( Failure
                    BadInput
                    (Text.pack target)
                    "it is this worktree, which holds the run already"
                    (pure "state next")
                )
        | otherwise = Right toTop

-- | The worktree the run's log last names: the last it moved to, else its start's.
worktreeOf :: (Foldable t) => Start -> t Envelope -> AbsPath
worktreeOf start logged = fst (placeOf start logged)

{- | The worktree's top as the log keeps it. Git names its top absolute and
normalised, so a refusal is git's fault, told as an outage.
-}
topPath :: FilePath -> Either Failure AbsPath
topPath top =
    maybe
        ( Left
            ( Failure
                Outage
                ("git's worktree top " <> Text.pack top)
                "it is not an absolute, normalised path"
                (pure "run state from a worktree git names by its absolute path")
            )
        )
        Right
        (absPath top)

{- | The GitHub repo of the current directory's @origin@, if it names one: a
repo with no @origin@, or another host's, has none.
-}
originRepoHere :: (Git :> es) => Eff es (Maybe Repo)
originRepoHere = either (const Nothing) originRepo <$> Git.originUrl

-- | The top of the worktree a directory is in.
worktreeAt ::
    (Git :> es, RoFileSystem :> es) =>
    FilePath -> Eff es (Either Failure FilePath)
worktreeAt dir =
    maybe (Left noWorktree) Right <$> toplevelAt dir
  where
    noWorktree =
        Failure
            BadInput
            (Text.pack dir <> " is in no git worktree")
            "git finds none there"
            (pure "git worktree add <dir> <branch>, then state move <dir>")

{- | The child's @spawned@, appended to its parent's log under the parent's
lock, by an id hashed from both runs: a retried init appends it once. Its
task is named beside the parent's breakdown that holds it.
-}
spawnedIn ::
    (Shell es) =>
    RunId -> RunId -> ChildTask TaskId -> FilePath -> Eff es (Either Failure ())
spawnedIn parent child task worktree =
    Monad.void
        <$> onLog
            ( \stamp run ->
                record
                    stamp
                    run
                    [source]
                    ( unlogged
                        ( Bifunctor.bimap
                            (explainIn run.g run.state)
                            (\ref -> Plan [OfWorkgraph (Spawned (Child child ref worktree))] (\_ _ -> mempty))
                            (traverse (Fold.taskRefIn run.state) task)
                        )
                    )
            )
            parent
  where
    source = Hook.childSpawnedSource ParentChild {parent, child}

{- | A reopen's first write: the child's @reopened@, before the lead's
records of it, as init writes the child before its parent ('spawnedIn').
The lead's plan is folded first, unwritten, so one it refuses writes
nothing. Keyed on both runs and the child's stop, a rerun after a crash
writes it once and goes on to the lead's records. A reopen that already
holds writes nothing here.
-}
reopenedFirst :: (Shell es) => TaskId -> OneLine -> Eff es (Either Failure ())
reopenedFirst task why = runExceptT $ do
    target <-
        ExceptT (orNoRun <$> onRun (\stamp run -> ([], reopenTarget stamp run)))
    for_ target $ \(parent, child) -> ExceptT (onLog (childReopened parent) child)
  where
    reopenTarget stamp run = do
        plan <- retryPlan run.state (nextAsk run) task Reopen why
        Bifunctor.bimap
            (explainIn run.g run.state)
            ( const
                ( listToMaybe
                    [ (run.state.run, child)
                    | OfWorkgraph (Event.Resumed child _) <- plan.events
                    ]
                )
            )
            (commit stamp run (map (Cli,) plan.events))
    childReopened parent stamp run =
        record
            stamp
            run
            [ Hook.childReopenedSource
                ParentChild {parent, child = run.state.run}
                (lastStop (keptLines run))
            ]
            (Right (Plan [OfEngine (Reopened (oneLineText why))] (\_ _ -> mempty)))
            <&> (() <$)
    lastStop logged =
        listToMaybe
            (reverse [line.seq | line <- logged, OfEngine (Stopped _) <- [line.event]])

-- | Who starts a run, its flow, and the Fuel given it: a child's task gives one, the 10x's is fixed, a user's other run takes one at its Fuel step.
data Begin = Begin
    { principal :: Principal
    , flow :: RunFlow
    , fuel :: Maybe Fuel
    }

{- | Who starts the run, and its flow: a child runs its task's flow, at its
task's Fuel, the task read from the parent's log.
-}
startOf :: (Shell es) => InitArgs -> Eff es (Either Failure Begin)
startOf args = case args.origin of
    FromUser shape -> pure (Right (atFixedFuel (ByUser shape)))
    FromCaller shape -> pure (Right (atFixedFuel (ByCaller shape)))
    FromParent parent ->
        runExceptT $ do
            ExceptT (parentStarts parent)
            ExceptT $
                onLog (\_ run -> ([], childStart parent args.flow run.g run.state)) parent.run
  where
    atFixedFuel principal = atItsFuel principal (namedOrDefault args.flow)

-- | The flow an init names, else the default one.
namedOrDefault :: Maybe RunFlow -> RunFlow
namedOrDefault = fromMaybe (Leads defaultLed)

-- | A run that settles its own Fuel, unless its flow fixes one.
atItsFuel :: Principal -> RunFlow -> Begin
atItsFuel principal flow = Begin principal flow (fixedFuel (runFlowName flow))

-- | The parent run must have started.
parentStarts :: (Log :> es) => Parent -> Eff es (Either Failure ())
parentStarts parent =
    Log.exists parent.run <&> \case
        True -> Right ()
        False ->
            Left
                ( Failure
                    BadInput
                    ("--parent " <> runIdText parent.run)
                    "no such run in the run store"
                    (pure initLineFix)
                )

{- | The child's principal, its flow and its Fuel. A fan-out's child takes
its task's shape, flow and Fuel. A child with no task, of a parent at the
fork of @route.delegate@, is handed the request whole: its plan is
the parent's, so it runs on past confirm. Else it is a direct child, of a
parent at no fan-out. Either opens its own PR, runs the flow named (else the
default) and settles its own Fuel; a direct child its plan too, as a user's
run does.
-}
childStart ::
    Parent -> Maybe RunFlow -> OpenGraph -> RunState -> Either Failure Begin
childStart parent named g state = case parent.link of
    InFan (Tasked taskId) -> do
        task <- childTask g taskId state
        flow <- childFlow named task
        Right (Begin (ByRole parent task.shape task.plan) flow (Just task.fuel))
    InFan Untasked -> taskless
    Direct -> taskless
  where
    -- A child naming no task: the parent's position decides its link.
    taskless = case (Fold.forkingAt g state, State.fanAt state.at) of
        (Just _, _) -> untasked (InFan Untasked) ParentDecided
        (Nothing, Just _) ->
            Left
                ( Failure
                    BadInput
                    ("--parent " <> runIdText parent.run)
                    "its run is at a fan-out: a child takes one of its tasks"
                    (pure initLineFix)
                )
        (Nothing, Nothing) -> untasked Direct ChildConfirms
    untasked link plan =
        Right
            ( atItsFuel
                (ByRole (Parent parent.run link) OwnPr plan)
                (namedOrDefault named)
            )

-- | The parent's task the child runs: the parent must have it in a breakdown.
childTask :: OpenGraph -> TaskId -> RunState -> Either Failure Task
childTask g taskId state = maybe (Left notOne) (Right . (.held)) (Fold.taskHolder state taskId)
  where
    notOne =
        Failure
            BadInput
            ("--task " <> taskIdText taskId)
            ( explainIn
                g
                state
                (State.FanRefused (Task.WorkRefused (Work.ChildGraph (Work.Unknown taskId))))
            ).why
            (pure initLineFix)

{- | The task's flow; a @--flow@ named must be that one, and a review
task's names what it reviews.
-}
childFlow :: Maybe RunFlow -> Task -> Either Failure RunFlow
childFlow named task = case named of
    Nothing -> bimap untargetedReview Leads (flowKind task.flow)
    Just asked
        | runFlowName asked == task.flow -> Right asked
        | otherwise ->
            Left
                ( Failure
                    BadInput
                    ("--flow " <> flowText (runFlowName asked))
                    ( "task "
                        <> taskIdText task.id
                        <> " runs the "
                        <> flowText task.flow
                        <> " flow"
                    )
                    ( pure
                        ( "state brief "
                            <> flowText task.flow
                            <> " --task "
                            <> taskIdText task.id
                            <> ", in the parent's worktree, prints the init line"
                        )
                    )
                )

initLineFix :: Text
initLineFix = "state brief engineer, in the parent's worktree, prints the init line"

inWorktree ::
    (Git :> es) =>
    (FilePath -> Eff es (Either Failure a)) -> Eff es (Either Failure a)
inWorktree act = worktreeHere >>= either (pure . Left) act

now :: (Clock :> es, Environment :> es, Git :> es) => Eff es Stamp
now =
    Stamp
        <$> Clock.now
        <*> Git.headSha
        <*> stateSession

-- | The session @STATE_SESSION@ names, if any.
stateSession :: (Environment :> es) => Eff es (Maybe SessionId)
stateSession = (parseSessionId . Text.pack =<<) <$> lookupEnv "STATE_SESSION"

-- | The id of a session the kernel starts, from its entropy.
newSession :: (Random :> es) => Eff es SessionId
newSession = Event.newSessionId <$> randomBytes 16

-- | Short and random: eight hex digits from the kernel's entropy.
newRunId :: (Random :> es) => Eff es RunId
newRunId = do
    hex <- hexText . BS.unpack <$> randomBytes 4
    maybe (throwIO (userError "a hex run id did not parse")) pure (parseRunId hex)

{- | A run holding a row this state cannot read: every append to it is refused.
A newer state reads what a newer state wrote, but none reads a dropped version.
-}
unreadRefusal :: RunId -> Log.Unread -> Failure
unreadRefusal run unread =
    Failure
        BadInput
        ("run " <> runIdText run <> " has an event this state cannot read")
        (unreadText unread)
        (pure fix)
  where
    fix = case Log.droppedFor unread of
        Nothing -> "upgrade state"
        Just _ -> "state dump " <> runIdText run

unreadText :: Log.Unread -> Text
unreadText unread =
    "seq "
        <> tshow unread.seq
        <> ", type "
        <> unread.eventType
        <> " (schema_version "
        <> tshow unread.schemaVersion
        <> ")"
        <> foldMap (", dropped: " <>) (Log.droppedFor unread)

-- | A log whose events read but the flow refuses: written by another kernel, or edited by hand.
unreplayed :: RunId -> Failure -> Failure
unreplayed run refusal =
    Failure
        BadInput
        ("run " <> runIdText run <> " does not replay")
        (refusal.what <> " - " <> refusal.why)
        ( pure
            ( "state dump "
                <> runIdText run
                <> " prints its events; state init --notes <a new dir> starts afresh"
            )
        )

rendered :: Steps -> Block -> FlowName -> Text
rendered steps block flow = case block of
    States -> Render.states g steps
    Mermaid -> mermaid g
    Kinds -> Render.kinds
    StopRule -> Render.stopRule
    PlanWrong -> Render.planWrong
    HooksRule -> Render.hooksRule
    Gaps -> Render.gaps
    ReviewHandback -> renderBlock exampleBlock
    SeverityCaps -> Render.severityCaps
    InitLine -> initLineOf flow <> "\n"
  where
    g = graphOf flow

-- | The top of the worktree the current directory is in, where the store places its run.
worktreeHere :: (Git :> es) => Eff es (Either Failure FilePath)
worktreeHere =
    Bifunctor.first
        ( \why ->
            Failure
                BadInput
                "not inside a git work tree"
                why
                (pure "cd <worktree>; state keeps one run per worktree")
        )
        <$> Git.toplevel

-- | The PR the worktree's run reads ('prRefHere').
runPrRef :: (Shell es) => Eff es PrRef
runPrRef = prRefHere <$> runFlowHere

{- | The PR a run reads, by its start ('prRef'): a round or a review of a PR
reads it by URL. No run, or a log that does not replay, reads the branch's
PR, as before rounds.
-}
prRefHere :: Maybe (RunFlow, Shape) -> PrRef
prRefHere = maybe BranchPr (uncurry prRef)

-- | The worktree's run's flow and shape: 'Nothing' with no run, or a log that does not replay.
runFlowHere :: (Shell es) => Eff es (Maybe (RunFlow, Shape))
runFlowHere =
    onRun (\_ run -> ([], Right (run.state.start.flow, State.shape run.state)))
        <&> \case
            Ran (Right here) -> Just here
            Ran (Left _) -> Nothing
            NoRun -> Nothing

{- | The run's PR on GitHub and the lines it changes, each 'Nothing' when
it cannot be read, with a line saying why, and its running children's logs.
-}
readFacts :: (Shell es) => Eff es (Facts, [Text])
readFacts = do
    here <- runFlowHere
    reply <- Gh.prView (prRefHere here)
    (ended, lastLogged) <- partitionEithers <$> childLogs
    launcher <- relayLauncher
    let facts lines' pr = Facts lines' pr ended lastLogged launcher
    case pullRequestOf reply of
        Left why -> pure (facts Nothing Nothing, ["PR sync skipped - " <> why])
        Right Nothing -> pure (facts Nothing Nothing, [])
        Right (Just pr) ->
            changedLines (changedSince (fst <$> here) pr) <&> \case
                Right counted -> (facts (Just counted) (Just pr), [])
                Left why -> (facts Nothing (Just pr), [unknownLines why])

-- | The lines HEAD changes since there, or why git counts none.
changedLines :: (Git :> es) => Git.Since -> Eff es (Either Text Natural)
changedLines since = runExceptT $ do
    head' <- ExceptT (maybe (Left "HEAD has no commit") Right <$> Git.headSha)
    changed . (.lines) <$> ExceptT (Git.diffCounts since head')

{- | What the slice's workers changed, read from git before its merge is
logged: from its first worker's base to its last one's head
('Revisions.revisionsIn'), as the merge commit may hold other slices' work too.
Read here, as every worktree shares the repo's commits and the slice's may be
gone. None with no run here or no revisions logged; a git failure warns.
-}
sliceCounts :: (Shell es) => SliceId -> Eff es (Maybe LineCounts, Text)
sliceCounts slice = do
    stored <- traverse (`Log.readUntil` Nothing) =<< runHere
    let logged = either (const Nothing) Just =<< stored
    case Revisions.revisionsIn slice . (.events) =<< logged of
        Nothing -> pure (Nothing, "")
        Just (base, head') ->
            Git.diffCounts (Git.BaseCommit base) head' <&> \case
                Right counted -> (Just counted, "")
                Left why -> (Nothing, unknownLines why <> "\n")

-- | Why a diff's lines were not counted, as a command prints it.
unknownLines :: Text -> Text
unknownLines why = "changed lines unknown - " <> why

{- | What a run's changed lines count from. A review of a PR counts from
the PR's base commit, as GitHub's PR diff does: its base branch may be
gone, as a stacked PR's is once the PR under it merges. Any other run
counts from its base branch on origin.
-}
changedSince :: Maybe RunFlow -> PullRequest -> Git.Since
changedSince flow pr = case flow of
    Just (Reviews _ (ReviewsPr _)) -> Git.BaseCommit pr.baseOid
    Just (Reviews _ (ReviewsFrom _)) -> onOrigin
    Just (Leads _) -> onOrigin
    Nothing -> onOrigin
  where
    onOrigin = Git.OriginBranch pr.draft.base

{- | The write @state next@ logs at a review's @gather@, read before the
lock, as GitHub may take its whole timeout: none when the run here stands
elsewhere, or there is no run here, which the locked read tells. What a
review started by a run inherits is by that run's log ('Fold.gatherWrite'):
a parent log that does not read refuses, and nothing is written. Beside
the write, the lines the gather tells ('gatherSources').
-}
gatheredHere :: (Shell es) => Eff es (Either Failure ([Event], [Text]))
gatheredHere = maybe (pure (Right mempty)) gathered =<< reviewHere
  where
    gathered (principal, at) = runExceptT $ do
        parent <- ExceptT (parentLog (parentRun principal))
        Bifunctor.first (Fold.gatherWrite at.scope parent)
            <$> ExceptT (gatherSources at)

-- | Who started the review run here that stands at its @gather@, and where it stands.
reviewHere :: (Shell es) => Eff es (Maybe (Principal, AtGather))
reviewHere =
    runHere >>= \case
        Nothing -> pure Nothing
        Just run ->
            startedAs run >>= \case
                Just Start {flow = Reviews _ _, principal} ->
                    -- The locked read tells a log that does not replay.
                    either (const Nothing) (fmap (principal,) . gatherAt) <$> replayedRun run
                Just Start {flow = Leads _} -> pure Nothing
                Nothing -> pure Nothing

-- | The log of the run that started a review, read without the lock: none with no parent.
parentLog :: (Log :> es) => Maybe RunId -> Eff es (Either Failure [Envelope])
parentLog = \case
    Nothing -> pure (Right [])
    Just parent -> fmap toList <$> wholeLog parent

{- | The gather's write as the lock finds the run: none once another
@state next@ took it past @gather@, which logged it then.
-}
stillAtGather :: RunState -> [Event] -> [Event]
stillAtGather state gathered = maybe [] (const gathered) (gatherAt state)

-- | A review run standing at its @gather@: the target it reviews, and the scopes the step sits in.
data AtGather = AtGather {target :: ReviewTarget, scope :: ScopePath}

gatherAt :: RunState -> Maybe AtGather
gatherAt state = case state.start.flow of
    Leads _ -> Nothing
    Reviews _ target -> case state.at of
        At place
            | place.name == stepName ReviewRun.GatherSources ->
                Just (AtGather target place.scope)
            | otherwise -> Nothing
        Out -> Nothing
        Exit -> Nothing

{- | Every source a review's gather reads itself, then the earlier findings
of its PR: the events @state next@ logs at @gather@, in one write
('Fold.gatherWrite' adds the rest). A PR's sources come from GitHub, its
base and head fetched first when the repo lacks them; a diff with no PR
has none of a PR's, and asks GitHub nothing. A read that fails is an outage, and nothing
is logged. The one exception is an optional source GitHub refuses to show
while the rest of its reply reads, its linked issues or its similar PRs:
that source is an empty body with a note saying it was not readable.
Beside the events, the lines it tells: why the diff's lines are not counted,
when git could not count them.
-}
gatherSources ::
    (Gh :> es, Git :> es, Ctx :> es) =>
    AtGather -> Eff es (Either Failure ([Event], [Text]))
gatherSources at =
    (Right <$> gathering at.target)
        `catches` [ Handler (\(Gh.GhOutage why) -> failed why)
                  , Handler (\(Ctx.CtxFailed why) -> failed why)
                  , Handler (\(GatherFailed why) -> failed why)
                  ]
  where
    failed why =
        pure
            ( Left
                ( Failure
                    Outage
                    "the review's gather"
                    (Text.strip why)
                    (pure "retry state next once GitHub, git and ctx work")
                )
            )

-- | Why a gather's read failed past its effect's own outage: a reply or folder that does not read.
newtype GatherFailed = GatherFailed Text
    deriving stock (Show)

instance Exception GatherFailed

gathering ::
    (Gh :> es, Git :> es, Ctx :> es) => ReviewTarget -> Eff es ([Event], [Text])
gathering = \case
    ReviewsPr url -> gatheringPr url
    ReviewsFrom base -> gatheringFrom base

-- | A PR's gather: its similar commits are told by the PRs that merged them.
gatheringPr ::
    (Gh :> es, Git :> es, Ctx :> es) => Artifact.Url -> Eff es ([Event], [Text])
gatheringPr url = do
    pr <-
        readOr
            "a GitHub PR URL"
            (maybe (Left (Text.unpack (urlText url))) Right (prAddress url))
    reply <-
        readOr "the Gather reply" . Gather.parseGather
            =<< Gh.graphql (Gather.gatherQuery pr)
    fetched reply.baseOid Git.ShaOnOrigin
    fetched reply.headOid (Git.PullHead pr.number)
    let base = Event.Branch (shaText reply.baseOid)
    diff <- Ctx.branchDiff base reply.headOid
    commits <- similarCommits diff.similar
    similar <- case nonEmpty commits of
        Nothing -> pure ""
        Just found ->
            Gather.readableBody Gather.similarPrsBody
                . Gather.parseSimilarPrs found
                <$> Gh.graphql (Gather.similarPrsQuery pr.repo (fmap (.sha) found))
    gatheringDiff
        Compared {base, headSha = reply.headOid, diff}
        similar
        (Gather.fromPr reply)
  where
    fetched sha from =
        Git.fetchCommit sha from >>= either (throwIO . GatherFailed) pure

-- | The gather of a diff with no PR: each of a PR's sources is empty.
gatheringFrom ::
    (Git :> es, Ctx :> es) => Branch -> Eff es ([Event], [Text])
gatheringFrom base = do
    headSha <-
        maybe (throwIO (GatherFailed "HEAD has no commit")) pure =<< Git.headSha
    diff <- Ctx.branchDiff base headSha
    commits <- similarCommits diff.similar
    gatheringDiff
        Compared {base, headSha, diff}
        (Gather.similarCommitsBody commits)
        Gather.FromPr
            { sources = [ReviewLog.Body kind "" | kind <- Gather.prKinds]
            , earlier = []
            , lastPosted = Nothing
            }

-- | The diff a review reads, and the two ends it is taken between.
data Compared = Compared
    { base :: Branch
    , headSha :: Sha
    , diff :: Ctx.CtxDiff
    }

{- | The sources read from the diff itself, among them the text that tells its
similar commits, then what its PR holds.
-}
gatheringDiff ::
    (Git :> es) => Compared -> Text -> Gather.FromPr -> Eff es ([Event], [Text])
gatheringDiff compared similar fromPr = do
    files <- readOr "ctx's diff folder" (Gather.diffIndex compared.diff.folder)
    adr <- adrIndex compared.headSha (Set.fromList (map (.path) files))
    counts <- Git.diffCounts (Git.NamedRef compared.base) compared.headSha
    let sources =
            ReviewLog.DiffIndex
                ReviewLog.Diff
                    { base = Just compared.base
                    , headSha = Just compared.headSha
                    , lastPosted = fromPr.lastPosted
                    , files
                    , lines = either (const Nothing) (Just . (.lines)) counts
                    }
                : ReviewLog.Body ReviewLog.RepoRules compared.diff.rules
                : ReviewLog.Body ReviewLog.SimilarPrs similar
                : fromPr.sources
                    <> [ReviewLog.Body ReviewLog.AdrIndex index | Right (Just index) <- [adr]]
    pure
        ( map (OfReview . ReviewGathered ReviewLog.Gathered) sources
            <> [ OfReview (FindingRaised (ReviewLog.At (ReviewLog.PostedIn e.posted)) e.finding)
               | e <- fromPr.earlier
               ]
        , [unknownLines why | Left why <- [counts]]
            <> ["ADR index skipped: " <> why | Left why <- [adr]]
        )

-- | The earlier commits on the changed paths, as ctx lists them.
similarCommits :: Text -> Eff es [Gather.SimilarCommit]
similarCommits = readOr "ctx's similar file" . Gather.parseSimilarCommits

-- | What was read, or the gather's failure naming what does not read.
readOr :: Text -> Either String a -> Eff es a
readOr what = either (\why -> throwIO (GatherFailed (what <> ": " <> Text.pack why))) pure

{- | The repo's ADR index at this commit ('Adr.indexBody'), each ADR among
the changed paths marked: none when it has no ADR and no glossary. A git
failure is why it was not read: the index only helps a review, so it never
fails the gather.
-}
adrIndex :: (Git :> es) => Sha -> Set Path -> Eff es (Either Text (Maybe Text))
adrIndex at changedPaths =
    try @IOException indexed <&> Bifunctor.first tshow
  where
    indexed = do
        first <- Git.listBlobs at Adr.firstSpecs
        configs <- traverse Git.blobText (Adr.configsOf first)
        files <- case Adr.discover configs first of
            Adr.Configured dir -> Adr.adrFiles dir <$> Git.listBlobs at (Adr.Children dir :| [])
            Adr.Fallback found -> pure found
        picked <-
            traverse
                (\file -> Adr.parse file.path <$> Git.blobText file.blob)
                (Adr.pick files)
        pure (Adr.indexBody changedPaths picked (Adr.glossaries first))

{- | Each child the worktree's run counts running, by its own log, read under
its lock in turn: its run when over, else its run and its newest line's
time. A log that does not read is left out, so counts as running; the run's
own failure is its command's to tell.
-}
childLogs :: (Shell es) => Eff es [Either RunId (RunId, UTCTime)]
childLogs =
    onRun
        (\_ run -> ([], Right (map (.child) (foldMap Work.running run.state.fans))))
        >>= \case
            NoRun -> pure []
            Ran (Left _) -> pure []
            Ran (Right children) -> concat <$> traverse childLog children
  where
    childLog child =
        fromRight []
            <$> onLog
                ( \_ run ->
                    ( []
                    , Right
                        [ if State.over run.state
                            then Left child.run
                            else Right (child.run, lastActivity run.logged)
                        ]
                    )
                )
                child.run
