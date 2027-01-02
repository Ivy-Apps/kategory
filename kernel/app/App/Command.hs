{- | The @state@ command line (#360's CLI contract): argv parsed into a
'Command' before any effect, the usage text generated from the same tables,
and every failure in the shape the session analyzer
(@backends/claude-code/analyze/analyze.py@) parses:
@state <sub>: what - why@, then @fix: <command>@.
-}
module App.Command (
    Command (..),
    noReviewedHead,
    NextFormat (..),
    WakeStep (..),
    RunCommand (..),
    briefCommand,
    InitArgs (..),
    Origin (..),
    Block (..),
    argvText,
    parseCommand,
    parseHook,
    failureText,
    initFix,
    initLineOf,
    reviewInitFix,
    untargetedReview,
    CommandRefusal (..),
    hatchOf,
    refusedNote,
    noteLines,
    explainRefusal,
    outsideRunTree,
    sqlRefused,
    refusalCode,
    explain,
    unknownEvent,
    anyEvent,
    openQid,
    notOpenYet,
    retryOf,
    reopenedAlready,
    answeredQid,
    notStarted,
    help,
    roleFamilies,
) where

import App.Friction.Window qualified as Friction
import App.Record (
    Args (..),
    Arity (..),
    Flag (..),
    Misuse (..),
    Option (..),
    Recordable (..),
    Recording (..),
    capFixes,
    extend,
    extendOption,
    recordCommand,
    recordFix,
    recordables,
    spawnChildOption,
    stopOption,
    usageOf,
 )
import App.Render (FuelRole, fuelRoleName, fuelRoles)
import App.ReviewReport qualified as Review
import App.RunPart (partName)
import App.ShowTarget (ShowTarget, parseCursorOr, showTarget, targetCommand)
import App.SqlHelp (relationFix, relationLines)
import Control.Applicative (many, optional, some, (<**>), (<|>))
import Control.Monad (guard)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Char (isSpace)
import Data.Foldable (toList, traverse_)
import Data.List (nub)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import Data.Time (UTCTime)
import Data.Version (showVersion)
import Engine.Graph.Flow (
    ScopePath,
    namedState,
    qualify,
    qualifyEvent,
    qualifyText,
    unqualify,
 )
import Engine.Graph.Graph (
    Cap (..),
    Edge (..),
    Node (..),
    OpenGraph (..),
    Place (..),
    atStepOf,
    outOf,
    placeName,
    places,
 )
import Engine.Graph.Meter (someMeterName)
import Engine.Graph.Path (unrecorded)
import Engine.Graph.Step (
    EventName (..),
    eventText,
    handedBackOutcome,
    spawnedOutcome,
 )
import Engine.Graph.Stored.AgentRole (AgentRole (..), roleText)
import Engine.Graph.Stored.StateName (StateName (..), stateNameText)
import Engine.Plan.Work qualified as Work
import Engine.Run.Codec (reasonText, stopText)
import Engine.Run.Stored.Child (Child (..), Stop (..), StopReason)
import Engine.Run.Stored.Event (Note (..), RefusalCode (..), Start (flow))
import Engine.Run.Stored.Event qualified as Event (EngineEvent (..))
import Engine.Run.Stored.Principal (ChildTask (..), Link (..), Parent (..))
import Engine.Store.Query (
    Bounds (..),
    DecisionsForm (..),
    Group,
    Range (..),
    Report (..),
    SqlRefusal (..),
    Window (..),
    groupName,
    parseSince,
    parseUntil,
    periodName,
    reportName,
 )
import Engine.Store.Search qualified as Search
import Facts.Feedback.Api (FeedbackEvent)
import Facts.Feedback.Api qualified as Event (FeedbackEvent (..))
import Facts.Feedback.Api qualified as Feedback
import Facts.Gaps.Api (GapChange)
import Facts.Gaps.Api qualified as Event (GapEvent (..))
import Facts.Gaps.Api qualified as Gap
import Facts.Gaps.Api qualified as GapCluster
import Facts.Gaps.Api qualified as Gaps
import Facts.Notes.Api (
    InstructionKind (ScopeInstruction),
    Location,
    NoteEvent,
    instructionKindText,
 )
import Facts.Notes.Api qualified as Event (NoteEvent (..))
import Facts.Notes.Api qualified as Notes
import Facts.Planning.Api qualified as Event (PlanningEvent (..))
import Facts.Questions.Api (
    Above (..),
    Asker (..),
    Asking (..),
    Kind,
    Proposal,
    Question (..),
    Raise,
    Route,
    kindName,
 )
import Facts.Questions.Api qualified as Ask
import Facts.Questions.Api qualified as Event (QuestionEvent (..))
import Facts.Requirements.Api (
    RequirementEvent (RequirementChanged, RequirementDropped),
 )
import Facts.Requirements.Api qualified as Event (RequirementEvent (..))
import Facts.Requirements.Api qualified as Requirement
import Facts.Review.Api (
    ConcernId,
    GroupCount (..),
    ReviewEvent (ReviewerMoved),
    ReviewerMove (..),
    Tiered (..),
    Undecided (..),
    concernDropFlag,
    concernIdText,
    concernRaiseCommand,
    findingIdText,
    groupOf,
    slotOf,
    slotText,
 )
import Facts.Review.Api qualified as Event (ReviewEvent (..))
import Facts.Review.Api qualified as Log
import Facts.Review.Api qualified as Review
import Facts.Review.Api qualified as Reviewer
import Facts.Review.Api qualified as Roles
import Facts.Review.Api qualified as Verifier
import Facts.Workgraph.Api (
    EpicMove (..),
    Retrying (..),
    SliceMove (..),
    WorkgraphEvent (SliceDropped, TaskDropped),
 )
import Facts.Workgraph.Api qualified as Epic
import Facts.Workgraph.Api qualified as Event (WorkgraphEvent (..))
import Facts.Workgraph.Api qualified as Slice
import Facts.Workgraph.Api qualified as Task
import Numeric.Natural (Natural)
import Options.Applicative (ParserInfo)
import Options.Applicative qualified as Optparse
import Options.Applicative.Help.Pretty (pretty, vsep)
import Paths_kategory (version)
import Processes.Chief.Api (
    AnswerMode (..),
    ChiefStep,
    Relayed,
    Typed (..),
    leadingQuestion,
    provenAnswer,
    provenUsage,
    relayedAnswers,
 )
import Processes.Chief.Api qualified as Chief (chiefInfo)
import Processes.Handbacks.Api (Worked, failedPipe)
import Processes.Handbacks.Api qualified as Handbacks
import Processes.Handover.Api (
    Cursor,
    EndWait,
    Handover,
    LaunchSite,
    Review,
    resumeCommand,
 )
import Processes.Handover.Api qualified as Handover
import Processes.Hooks.Api (HookName, Port)
import Processes.Hooks.Api qualified as Hooks
import Processes.RoadmapCommands.Api qualified as Roadmap (
    EditRefusal,
    Fix (..),
    InputRefusal,
    Refused (..),
    RoadmapStep (..),
    TakeStop,
    TypedEdit,
    editRefused,
    inputRefused,
    notMade,
    roadmapInfo,
    takeRefused,
 )
import Processes.Steps.Api qualified as Steps
import Run.Catalog (leadRecords, shownEdges)
import Run.Catalog qualified as Catalog
import Run.Commands (
    failedHandback,
    reopenInit,
    resumeInit,
    reviewPlanDone,
    triageDone,
    voidCommand,
 )
import Run.Event (
    Event (
        OfEngine,
        OfFeedback,
        OfGap,
        OfNote,
        OfPlanning,
        OfQuestion,
        OfRequirement,
        OfReview,
        OfWorkgraph,
        Took
    ),
 )
import Run.Event qualified as Event
import Run.Fold qualified as Fold
import Run.Job (BriefPart (..))
import Run.Lifecycle (Barred (..))
import Run.Role (RoleDef (..), fuelTakes)
import Run.Role qualified as Role
import Run.State (
    Answer (about, given),
    Refusal (..),
    RunState (..),
 )
import Run.State qualified as State
import Run.Strictness (
    Hatch (HandSpawn, PipedHandback),
    Strictness (..),
    byHand,
    outcomeHatch,
    strictness,
 )
import Run.Strictness qualified as Strictness
import Run.Table (Steps, agentRoles, families, familyOf)
import Shared.Arguments (
    flowNamed,
    freeText,
    named,
    oneLine,
    paragraph,
    parsedOr,
    repoOf,
    runId,
    sentence,
    seqOf,
    sliceIdOf,
    sub,
    textArgument,
    textOption,
    usage,
 )
import Shared.Console (
    Exit (..),
    Failure (..),
    Usage,
    choose,
    cliPrefs,
    optparseText,
    refused,
    runCli,
 )
import Shared.FixLine (
    Slot (..),
    commented,
    goOn,
    override,
    slot,
    slotName,
 )
import Shared.Show (sqlLoad, sqlText)
import Shared.Stored.Artifact (AbsPath, absPathText)
import Shared.Stored.FlowName (
    FlowName (..),
    ReviewedFlow (..),
    defaultFlow,
    flowKind,
    flowText,
    namedFlowText,
    reviewedFlow,
 )
import Shared.Stored.Fuel (Fuel, atFuel, choices, parseByName)
import Shared.Stored.Id (
    EventRef (..),
    RunId,
    SliceId,
    SpanId (..),
    eventRefText,
    runIdText,
    sliceIdText,
    storedLoad,
 )
import Shared.Stored.QId (QId, parseQId, qidText)
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.RequirementId qualified as Requirement (
    requirementIdText,
 )
import Shared.Stored.RunLabel (RunLabel)
import Shared.Stored.StepArtifact (
    Branch (..),
    EpicName,
    Repo,
    ReviewTarget (..),
    RunFlow (..),
    Shape (..),
    ShellPath,
    Task (..),
    TaskId (..),
    areaText,
    parsePrUrl,
    parseSha,
    prUrlRule,
    runFlowName,
    shaRule,
    shellPath,
    shellPathRule,
    shellWord,
    taskIdText,
 )
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Text (OneLine, Verbatim, parseVerbatim, verbatimText)
import Shared.Stored.Tier (Tier, tierChoice)
import Shared.Stored.Words (tshow)
import System.FilePath (dropTrailingPathSeparator, normalise)

data Command
    = Init InitArgs
    | {- | The caller takes the run over: it stays in its logged worktree while
      that folder is still a worktree, and moves here only once it is gone;
      its lost notes restored, page 1 of its packet printed, and the caller
      bound; a stopped run reopened first, saying why (@--reopen@).
      -}
      InitResume RunId (Maybe Text)
    | {- | The hand-back on stdin, from this role, of this child run when it
      names none, and of the node its worker worked.
      -}
      HandbackOf AgentRole (Maybe RunId) (Maybe Worked)
    | Next NextFormat
    | Render Block FlowName
    | -- | A role's Fuel rows: no flow's whole table, so each role pastes only its own.
      RenderFuel FuelRole
    | Help
    | -- | Each role the installed @state@ lists and its family.
      ListRoles
    | -- | The worktree's run moves to the worktree at this directory; its notes stay.
      Move FilePath
    | -- | A run's events as stored, one envelope per line, in seq order.
      Dump RunId
    | -- | The run's reviewers, and a line per child run.
      Tasks
    | -- | The worktree's run hands over to a fresh agent, its changed files registered again first.
      HandOver Handover Review
    | -- | Whether a successor session, started here by the launcher, may take the worktree's run on after its handover.
      RelaySuccessor LaunchSite
    | -- | The predecessor session of this run ended, after its successor started.
      RelayEnded RunId
    | -- | The relay's end step waits up to these seconds for what it awaits in this run, else the worktree's.
      RelayAwait EndWait Natural (Maybe RunId)
    | -- | A sleeper the lead's turn end armed: its arming, or its check ("Run.Wake").
      Wake WakeStep
    | -- | What a program run for the user's fleet lead asks of the run its session leads ("Run.Caller").
      Chief ChiefStep
    | {- | The lead waits on a resumed reviewer, polling its run, then gets the
      next step. Not under @wake@: a wake is the top lead's sleeper its hooks
      drive between turns, while this blocks inside a subagent's own turn.
      -}
      AwaitResumes
    | -- | Any run's summary, one of its parts, or one of its lines.
      ShowStored ShowTarget
    | {- | A file or URL the worktree's run registers, derived from its
      artifact of this seq, and made by the agent of this span, if any, under
      these labels, at this tier.
      -}
      Register (Location FilePath) (Maybe Natural) (Maybe SpanId) (Set RunLabel) Tier
    | {- | A page of the packet a fresh agent resumes from, of the run named,
      else the session's or the worktree's: the page at this cursor, else
      page 1 of the packet as the log stands.
      -}
      Resume (Maybe RunId) (Maybe Cursor)
    | {- | The gap logged at this line changes, in its own run: a fix
      proposed, fixed, or not to be fixed; or who owns its fix.
      -}
      ChangeGap EventRef GapChange
    | OnRun RunCommand
    | -- | The items of the worktree's run.
      ShowRoadmap
    | -- | An edit of them, its flags as typed: some read only against the roadmap.
      EditRoadmap Roadmap.TypedEdit
    | -- | The items of this other run's roadmap, taken into the worktree's run.
      TakeRoadmap RunId
    | -- | Answers chief writes into the root runs that asked.
      RelayAnswers Relayed
    | -- | The findings on stdin raised from this concern ('RaiseFrom').
      ConcernRaise ConcernId
    | {- | The slice's branch merged into the PR branch at this commit, its
      size read from git before the run records it ('SliceMerged').
      -}
      MergeSlice SliceId Artifact.Sha
    | -- | A fixed report over every run, its rows in this window, as TSV.
      Report Report Window
    | {- | Each gap whose @gap@ line is in this window, of this repo's runs if
      one is given, in this format.
      -}
      ReportGaps Window (Maybe Repo) Gaps.Format
    | {- | The tokens of the model requests in this range, of this run's tree
      if one is given, summed by these groups in this order, as TSV.
      -}
      ReportUsage Range (Maybe RunId) [Group]
    | -- | What slowed agents down, ranked by runs hit, since this time, else over 'Friction.defaultDays'.
      ReportFriction (Maybe UTCTime)
    | -- | What agents decided without the user: every run's as a table, or one tree's as its PR's block.
      ReportDecisions DecisionsForm
    | -- | The past runs active in this window that hold any of these words, best first.
      Search (NonEmpty Search.Word) Bounds
    | {- | The report of the review run started last on this PR, in this
      format; its JSON on the head given, when the run stored none.
      -}
      ReportReview Artifact.Url (Review.Format (Maybe Artifact.Sha))
    | -- | One read-only SELECT over the run store, its rows as TSV.
      Sql Text
    | -- | The OTLP logs endpoint on this loopback port, storing each model request it gets ("Processes.Hooks.Effects.Listener").
      Listen Port
    | {- | The locked reviewers a review at this Fuel spawns on a diff of this
      tier and facts, with this many requirement groups: the kernel's one
      rule, for a review-lead that runs no review run.
      -}
      Reviewers Fuel Tiered GroupCount

{- | A sleeper's moves: armed as the lead's turn ends, its polls for a child
the lead spawned that ended since, then its check.
-}
data WakeStep = Arm | Poll | Check
    deriving stock (Eq, Show)

-- | A command on the worktree's run, read and written under the log's lock.
data RunCommand
    = Record Recording
    | -- | An event the grammar lacks, refused with the events the run takes where it is.
      RecordUnknown Text
    | Brief AgentRole BriefPart
    | ShowRun
    | Override StateName Text
    | -- | The user changed the plan, in their words: the run goes back to plan for them.
      Replan Verbatim
    | -- | The line of this seq is void, and why.
      Void Natural Text
    | -- | The run's own question, sent as its row says or to the user at once, under these labels.
      AskOwn Kind Route OneLine (Set RunLabel)
    | -- | A question put to the run for its triage, a worker's, a child run's or its own, under these labels.
      AskFrom Kind Asker OneLine (Set RunLabel)
    | -- | A question's id as typed, checked against the run's open ones ('openQid').
      RuleOn Text Raise Proposal
    | Forward Text Raise
    | -- | A stopped child's task taken again: its stop triaged as Stuck and ruled a retry, and why.
      Retry TaskId Retrying OneLine
    | -- | The answer that came down; by the run's principal unless named.
      Answer Text Reply (Maybe Above)
    | -- | A pending question left open for a later answer, and why.
      Park Text OneLine
    | StopRun (Stop StopReason)
    | Pending
    | -- | The run's live requirements (a review child: its parent's).
      ListRequirements
    | -- | A note under its topic, then its text, labels and tier.
      NoteOn Text Text (Set RunLabel) Tier
    | -- | An epic of the run opened, made ready for review or merged.
      MoveEpic EpicName EpicMove
    | -- | The findings the lead raises from a reviewer's open concern: its finding blocks, as read from stdin.
      RaiseFrom ConcernId Text

{- | What @state next@ prints: its advice's lines, or its ready list
("App.Ready") for a spawner.
-}
data NextFormat = NextLines | ReadyList
    deriving stock (Eq, Show)

{- | A child's flow, when not named, is its parent's fan-out's; a top run's
is 'defaultFlow'.
-}
data InitArgs = InitArgs
    { notes :: ShellPath
    , flow :: Maybe RunFlow
    {- ^ @--flow@, a review run's with its @--pr@ or @--base@: what it
    reviews.
    -}
    , origin :: Origin
    , goal :: Maybe Verbatim
    {- ^ The run's goal, word for word, logged as the user's instructed goal;
    a resumed run keeps the one it started with.
    -}
    }

{- | Who starts the run: the user, on a PR of its own or a round on the one
@--pr@ names; a parent run, whose task gives the shape; or, with @--child@,
the agent that spawned this subagent with no run of its own to link, on a PR
of its own or a round as the user's.
-}
data Origin = FromUser Shape | FromParent Parent | FromCaller Shape
    deriving stock (Eq, Show)

-- | What @state render@ prints: each a block the skills paste.
data Block
    = States
    | Mermaid
    | Kinds
    | StopRule
    | PlanWrong
    | HooksRule
    | InitLine
    | Gaps
    | ReviewHandback
    | SeverityCaps
    deriving stock (Eq, Show, Enum, Bounded)

failureText :: Text -> Failure -> Text
failureText subcommand failure =
    "state "
        <> subcommand
        <> ": "
        <> failure.what
        <> " - "
        <> failure.why
        <> "\n"
        <> failure.shown
        <> foldMap (<> "\n") (fixLines failure.fixes)

-- | The fix where a run is missing: start one, its notes dir as the skills name it.
initFix :: Text
initFix = notesFlowInit EngineerFlow

{- | The @state init@ line of a lead whose notes dir is named after its flow:
@--flow@ named unless it is the default.
-}
notesFlowInit :: FlowName -> Text
notesFlowInit flow =
    notesInit (flowText flow) <> foldMap (" --flow " <>) (namedFlowText flow)

{- | A lead's @state init@ of a new run, in the notes dir its skill names
after its role: quoted, so a shell reads no @<owner@ as a redirection.
-}
notesInit :: Text -> Text
notesInit role =
    "state init --notes \"/tmp/"
        <> Text.intercalate "-" (role : map slotName [OwnerSlot, RepoSlot, SlugSlot])
        <> "/\""

-- | The 10x lead's @state init@ line, run in the run directory its skill names.
tenXInitFix :: Text
tenXInitFix = "state init --notes \"$PWD\" --flow 10x"

{- | The review-lead's @state init@ line of a review flow: a review of a PR,
or of the diff from a base with @--base <ref>@.
-}
reviewInitFix :: ReviewedFlow -> Text
reviewInitFix reviewed =
    notesInit "review"
        <> " --flow "
        <> flowText (reviewedFlow reviewed)
        <> " --pr "
        <> slot PrSlot

-- | The @state init@ line that starts a new run of this flow, as its lead names it.
initLineOf :: FlowName -> Text
initLineOf = \case
    EngineerFlow -> initFix
    TenXFlow -> tenXInitFix
    ArchitectFlow -> notesFlowInit ArchitectFlow
    UpgraderFlow -> notesFlowInit UpgraderFlow
    FleetFlow -> notesFlowInit FleetFlow
    ReviewFlow -> reviewInitFix Review
    PrReviewFlow -> reviewInitFix PrReview

-- | A review run's @state init@ that names nothing to review.
untargetedReview :: ReviewedFlow -> Failure
untargetedReview reviewed =
    Failure
        BadInput
        ("--flow " <> flowText (reviewedFlow reviewed))
        "a review run reviews a PR or a diff: name --pr <url> or --base <ref>"
        (pure (reviewInitFix reviewed))

-- | The review flows' names, as @--flow@ takes them: @review or pr-review@.
reviewedNames :: Text
reviewedNames =
    Text.intercalate " or " (map (flowText . reviewedFlow) [minBound .. maxBound])

{- | argv as the process got it, bytes, decoded as UTF-8 whatever the locale.
An argument that is not UTF-8 is refused by its position from 1, its bytes
never echoed: a lossy decode would store words nobody wrote.
-}
argvText :: [ByteString] -> Either Failure [Text]
argvText = traverse decoded . zip [1 :: Natural ..]
  where
    decoded (n, raw) =
        first
            ( const
                ( Failure
                    BadInput
                    ("argument " <> tshow n)
                    "not UTF-8"
                    (pure "pass each argument as UTF-8")
                )
            )
            (decodeUtf8' raw)

{- | The subcommand, for the failure line, and the command or why it is not
one; else optparse's help or usage error. No command at all is help.
-}
parseCommand :: Steps -> [Text] -> Either Usage (Text, Either Failure Command)
parseCommand steps = \case
    [] -> Right ("help", Right Help)
    -- A scoped event is its step's event inside a scope: the scope goes in its Args.
    argv@("record" : event : rest)
        -- An event the table lacks is refused by the run, which knows the events it takes where it is.
        | (_, local) <- unqualify event
        , not (Text.isPrefixOf "-" local)
        , local `notElem` map (.name) recordables ->
            Right ("record", Right (OnRun (RecordUnknown event)))
        | (scope, local) <- unqualify event ->
            ("record",) <$> runCli (commandInfo steps scope argv) ("record" : local : rest)
    -- The grammar has no option before the subcommand but --help: a parsed argv starts with it.
    argv@(subcommand : _) -> (subcommand,) <$> runCli (commandInfo steps mempty argv) argv

-- | @state-hook <name>@'s argv.
parseHook :: [Text] -> Either Usage HookName
parseHook = runCli Hooks.hookInfo

-- | The full usage: every command, then the run's kinds, stop reasons, roles and areas.
help :: Steps -> Text
help steps =
    optparseText
        ( fst
            ( Optparse.renderFailure
                ( Optparse.parserFailure
                    cliPrefs
                    (commandInfo steps mempty [])
                    (Optparse.ShowHelpText Nothing)
                    []
                )
                "state"
            )
        )

{- | @state roles@: each role the installed @state@ lists, a line each,
@<role> <family>@: a role runs its family's steps and joins its fans.
-}
roleFamilies :: Steps -> Text
roleFamilies steps =
    Text.unlines
        [roleText member <> " " <> roleText family | (member, family) <- families steps]

{- | The grammar, its @record@ events inside the scope their name gave,
for this argv: a missing @--tier@'s fixes repeat it ('Notes.noteInfo').
-}
commandInfo ::
    Steps -> ScopePath -> [Text] -> ParserInfo (Either Failure Command)
commandInfo steps scope argv =
    Optparse.info
        ( ( Optparse.hsubparser commands
                -- Programs call it, so the help every session reads leaves it out.
                <|> Optparse.hsubparser (Optparse.internal <> Optparse.command "chief" chief)
          )
            <**> Optparse.helper
            <**> Optparse.simpleVersioner (showVersion version)
        )
        ( Optparse.header "state - the run of an agent flow, kept in its run store"
            <> Optparse.footerDoc (Just (vsep (map pretty footer)))
        )
  where
    commands =
        mconcat
            [ sub
                "init"
                "Start a run: a child of --parent, a round on --pr; or take a run over with --resume, a stopped one with --reopen"
                (resumeArgs <|> initArgs)
            , Optparse.command
                "record"
                ( Optparse.info
                    (recordEvent scope)
                    ( Optparse.progDesc "Record an event: 'state record --help' lists them"
                        <> Optparse.footerDoc (Just (vsep (map paragraph recordFooter)))
                    )
                )
            , Optparse.command
                "handback"
                (fmap handbackCommand <$> Handbacks.handbackInfo (knownRole steps anyRole))
            , sub
                "next"
                "Print the next action, its facts and the step's task"
                ( Right . Next
                    <$> ( Optparse.flag'
                            ReadyList
                            ( Optparse.long "json"
                                <> Optparse.help
                                    "the ready list: the spawns to start now, as versioned JSON for a spawner"
                            )
                            <|> pure NextLines
                        )
                )
            , sub
                "brief"
                "Print a role's brief, or a part of it"
                ( (\role part -> OnRun <$> (Brief <$> knownRole steps anyRole role <*> part))
                    <$> textArgument "<role>"
                    <*> ( Right . Section . StateName
                            <$> textOption "section" "<step>" "only the section of this step"
                            <|> fmap OfSlice . sliceIdOf
                                <$> textOption "slice" "<id>" "the slice its worker works"
                            <|> fmap OfReviewer . slotOf
                                <$> textOption "reviewer" "<id>" "the reviewer a reviewer works"
                            <|> fmap OfVerifier . groupOf
                                <$> textOption "verifier" "<group>" "the group a verifier checks"
                            <|> Right . Whole . fmap TaskId
                                <$> optional (textOption "task" "<id>" "the task of the breakdown")
                        )
                )
            , sub
                "show"
                "Print where the run is and what it holds; with <run>, that run in one page; with a part too, that part in full; with <run:seq>, that line or file in full, exit 3 when a file's bytes were not stored, 4 when there is no such line; with --find, the past runs by words"
                showOrSearch
            , freeText "override" "Move the run to a state by hand, saying why" $
                (\target why -> Right (OnRun (Override (StateName target) why)))
                    <$> textArgument "<state>"
                    <*> sentence "<why>"
            , freeText
                "replan"
                "Send the run back to plan for the user's change, in their words"
                $ fmap (OnRun . Replan)
                    . parsedOr "the change" "the user's words are blank"
                    . parseVerbatim
                    <$> sentence "'<the user's words>'"
            , freeText "void" "Void a line logged in error, by its seq, saying why" $
                (\n why -> OnRun . (`Void` why) <$> seqOf n)
                    <$> textArgument "<seq>"
                    <*> sentence "<why>"
            , sub
                "move"
                "Move the run to another worktree; its notes stay"
                (Right . Move . Text.unpack <$> textArgument "<worktree>")
            , sub
                "dump"
                "Print a run's events, one JSON envelope per line"
                (fmap Dump . runId <$> textArgument "<run>")
            , sub "render" "Print a block of the flow, as the skills paste it" $
                renderOf
                    <$> optional (textArgument (fuelBlock <> "|" <> choices blockName))
                    <*> optional flowOption
                    <*> optional
                        (textOption "role" fuelRoleChoices "whose Fuel rows (fuel only)")
            , Optparse.command
                "ask"
                (fmap askCommand <$> Ask.askInfo (asker steps (agentRoles steps)))
            , Optparse.command "rule" (fmap ruleCommand <$> Ask.ruleInfo)
            , Optparse.command "retry" (fmap retryCommand <$> Task.retryInfo)
            , Optparse.command "forward" (fmap forwardedCommand <$> Ask.forwardInfo)
            , freeText "answer" "Record the answer to a question, or park it" $
                answerArgs ((if relays argv then many else some) (textArgument "<answer>"))
            , freeText "stop" "Stop the run, with a reason and why" $
                ( \reason why ->
                    (\r -> OnRun (StopRun (Stop r why)))
                        <$> named "stop reason" (parseByName reasonText) reason
                )
                    <$> textArgument (choices reasonText)
                    <*> sentence "<why>"
            , Optparse.command "pending" (fmap (OnRun Pending <$) Ask.pendingInfo)
            , sub "tasks" "Print the run's reviewers and each child run" (pure (Right Tasks))
            , sub
                "await"
                "Wait on a resumed reviewer's hand-back, then print the next step"
                (pure (Right AwaitResumes))
            , Optparse.command "artifact" (fmap artifactCommand <$> Notes.artifactInfo argv)
            , Optparse.command "note" (fmap noteCommand <$> Notes.noteInfo argv)
            , Optparse.command "epic" (fmap epicCommand <$> Task.epicInfo)
            , Optparse.command "task" (fmap taskCommand <$> Task.taskInfo)
            , Optparse.command "slice" (fmap sliceCommand <$> Task.sliceInfo)
            , Optparse.command "roadmap" (fmap roadmapCommand <$> Roadmap.roadmapInfo)
            , Optparse.command "shard" (fmap reviewCommand <$> Review.shardInfo)
            , Optparse.command "concern" (fmap ConcernRaise <$> Review.concernInfo)
            , Optparse.command "cause" (fmap reviewCommand <$> Review.causeInfo)
            , Optparse.command
                "requirement"
                (fmap requirementCommand <$> Requirement.requirementInfo)
            , Optparse.command
                "requirements"
                (fmap (OnRun ListRequirements <$) Requirement.requirementsInfo)
            , Optparse.command "feedback" (fmap feedbackCommand <$> Feedback.feedbackInfo)
            , Optparse.command "reviewer" (fmap reviewCommand <$> Review.reviewerInfo)
            , Optparse.command "reviewers" (fmap reviewersCommand <$> Review.reviewersInfo)
            , Optparse.command
                "handover"
                (fmap handoverCommand <$> Handover.handoverInfo argv)
            , Optparse.command "relay" (fmap relayCommand <$> Handover.relayInfo)
            , sub
                "wake"
                "Arm a sleeper as the lead's turn ends, poll for a child's end, or check whether it wakes the lead"
                (Optparse.hsubparser (wakeArm <> wakeEnded <> wakeCheck))
            , sub "resume" "Print a page of the packet a fresh agent resumes from" $
                resumeOf
                    <$> optional (textArgument "<run>")
                    <*> optional
                        ( textOption
                            "page"
                            "<n>@<seq>"
                            "page n of the packet as it was after the line of this seq, both from 1; default: page 1 after the last line"
                        )
            , Optparse.command "gap" (fmap gapCommand <$> Gap.gapInfo)
            , Optparse.command "retier" (fmap retierCommand <$> Notes.retierInfo argv)
            , Optparse.command
                "report"
                ( Optparse.info
                    ( Optparse.hsubparser
                        ( foldMap reportOf [minBound .. maxBound]
                            <> sub
                                "gaps"
                                "Each gap: who owns its fix, where it stands, and who reported it"
                                ( ( \window repo format -> ReportGaps <$> window <*> traverse repoOf repo <*> pure format
                                  )
                                    <$> windowOf
                                    <*> optional
                                        ( textOption
                                            "repo"
                                            "<owner/name>"
                                            "only the gaps of runs in this GitHub repo, in any case"
                                        )
                                    <*> Optparse.flag
                                        Gaps.Tsv
                                        Gaps.Json
                                        ( Optparse.long "json"
                                            <> Optparse.help ("the versioned JSON: " <> Text.unpack Gaps.schemaName)
                                        )
                                )
                            <> sub
                                "usage"
                                "Per group, the tokens of every model request (v_usage), with --run only its tree's; estimated 1: some counts are estimates"
                                usageReportOf
                            <> sub
                                "friction"
                                "What slowed agents down, by runs hit: the signals (v_signals) by code, then the open gap clusters"
                                ( fmap ReportFriction . sequenceA
                                    <$> optional
                                        ( sinceOption
                                            "state report friction"
                                            ( "only what came at or after this time, else the last "
                                                <> show Friction.defaultDays
                                                <> " days"
                                            )
                                        )
                                )
                            <> sub
                                "decisions"
                                "What agents decided without the user, important first (v_decisions); with --pr, as the block of a PR's body"
                                ( (\window forPr -> ReportDecisions <$> (decisionsForm forPr =<< window))
                                    <$> windowOf
                                    <*> Optparse.switch
                                        ( Optparse.long "pr"
                                            <> Optparse.help
                                                "print the tree's list for a pull request's body. Takes no value, needs --run, and not with --since"
                                        )
                                )
                            <> sub
                                "review"
                                "A PR's latest review run: exit 0 once it finished, else 3"
                                ( ( \pr format ->
                                        ReportReview
                                            <$> reviewedPr pr
                                            <*> traverse
                                                (traverse (\sha -> parsedOr ("--sha " <> sha) shaRule (parseSha sha)))
                                                format
                                  )
                                    <$> textOption "pr" "<url>" "the PR the review run reviews"
                                    <*> ( Review.Json
                                            <$> ( Optparse.flag'
                                                    ()
                                                    ( Optparse.long "json"
                                                        <> Optparse.help
                                                            ("the versioned JSON: " <> Text.unpack Review.schemaName)
                                                    )
                                                    *> optional
                                                        ( textOption
                                                            "sha"
                                                            "<sha>"
                                                            "with --json, the head the review read when its run stored none"
                                                        )
                                                )
                                            <|> Optparse.flag'
                                                Review.MarkdownSummary
                                                ( Optparse.long "markdown"
                                                    <> Optparse.help "the summary the review posts"
                                                )
                                            <|> pure Review.PlainText
                                        )
                                )
                        )
                    )
                    ( Optparse.progDesc
                        "Print a fixed report as TSV, what slowed agents down, or a PR's review"
                    )
                )
            , -- A statement may open with a comment's dashes.
              freeText
                "sql"
                "Run one read-only SELECT on the run store, as TSV"
                (Right . Sql <$> textArgument "<select>")
            , Optparse.command "listener" (fmap Listen <$> Hooks.listenerInfo)
            , sub "roles" "Print each role and its family" (pure (Right ListRoles))
            , sub "help" "Print this help" (pure (Right Help))
            ]
    showOrSearch =
        shownOf
            <$> optional
                ( (,)
                    <$> textArgument "<run>|<run:seq>"
                    <*> optional (textArgument ("<" <> choices partName <> ">"))
                )
            <*> optional
                ( textOption
                    "page"
                    "<n>@<seq>"
                    "the page of a part or a line, as the page before it names it"
                )
            <*> optional
                ( textOption
                    "find"
                    "<words>"
                    "list the past runs that hold any of these words, the best match first"
                )
            <*> optional
                (sinceOption searchExample "with --find, only runs active at or after this time")
            <*> optional
                (untilOption searchExample "with --find, only runs active before this time")
    shownOf target page words' since to = case (target, words', since, to) of
        (Nothing, Nothing, Nothing, Nothing) ->
            maybe (Right (OnRun ShowRun)) (Left . pageOfNone "state show") page
        (Just (raw, part), Nothing, Nothing, Nothing) ->
            ShowStored <$> showTarget raw part page
        (Just (raw, part), _, _, _) ->
            Left
                ( Failure
                    BadInput
                    (raw <> " with --find, --since or --until")
                    "those search past runs, and a <run> or <run:seq> names one"
                    (either (.fixes) (pure . targetCommand) (showTarget raw part page))
                )
        (Nothing, Nothing, Just _, _) -> Left (lone "--since")
        (Nothing, Nothing, Nothing, Just _) -> Left (lone "--until")
        (Nothing, Just _, _, _) | Just typed <- page -> Left (pageOfNone searchExample typed)
        (Nothing, Just raw, _, _) ->
            Search
                <$> maybe (Left blankSearch) Right (Search.searchWords raw)
                <*> (Bounds <$> sequenceA since <*> sequenceA to)
    pageOfNone fix typed =
        Failure
            BadInput
            ("--page " <> typed <> " without a run's part or line")
            "only those print in pages"
            (pure fix)
    lone option =
        Failure
            BadInput
            (option <> " without --find")
            "it narrows a search over past runs, and state show alone prints this run"
            (pure (searchExample <> " " <> option <> " 2026-11-27"))
    blankSearch =
        Failure
            BadInput
            "--find with no word"
            "a search needs a word to look for"
            (pure searchExample)
    searchExample = "state show --find \"issues roadmap\""
    reportOf kind =
        sub
            (Text.unpack (reportName kind))
            (reportAbout kind)
            (fmap (Report kind) <$> windowOf)
    windowOf =
        (\since run -> Window <$> sequenceA since <*> traverse runId run)
            <$> optional
                ( sinceOption
                    "state report runs"
                    "only rows at or after this time, by each row's own time"
                )
            <*> runOption
    runOption =
        optional
            ( textOption
                "run"
                "<run>"
                "only the rows of this run's tree: it and every run below it"
            )
    decisionsForm forPr window = case (forPr, window) of
        (False, _) -> Right (DecisionsTable window)
        (True, Window Nothing (Just run)) -> Right (DecisionsBlock run)
        (True, Window Nothing Nothing) ->
            Left
                ( blockRefused
                    "--pr without --run"
                    "the block is of one run and every run below it"
                )
        (True, Window (Just _) _) ->
            Left
                ( blockRefused
                    "--pr with --since"
                    "the block lists every decision of the run's tree"
                )
    blockRefused what why =
        Failure BadInput what why (pure "state report decisions --run <run> --pr")
    usageReportOf =
        ( \since to window run by ->
            ReportUsage
                <$> rangeOf since to window
                <*> traverse runId run
                <*> maybe (Right []) byOf by
        )
            <$> optional
                ( sinceOption
                    "state report usage"
                    "only requests at or after this time, by each request's own time"
                )
            <*> optional (untilOption "state report usage" "only requests before this time")
            <*> optional
                ( textOption
                    "window"
                    (choices periodName)
                    "only the requests of the last 5 hours or 7 days, not with --since or --until"
                )
            <*> runOption
            <*> optional
                ( textOption
                    "by"
                    "<group,...>"
                    ( "a row per value of these, in this column order: "
                        <> Text.unpack (Text.intercalate ", " (map groupName [minBound .. maxBound]))
                        <> "; else one row of every request"
                    )
                )
    rangeOf since to = \case
        Nothing -> Between <$> sequenceA since <*> sequenceA to
        Just window -> case (since, to) of
            (Nothing, Nothing) ->
                Trailing
                    <$> parsedOr
                        ("--window " <> window)
                        ("a window is " <> choices periodName)
                        (parseByName periodName window)
            _ ->
                Left
                    ( usage
                        "--window with --since or --until"
                        "a window is the trailing 5h or week: give it or the times, not both"
                    )
    byOf raw =
        traverse
            ( parsedOr
                ("--by " <> raw)
                ("a group is one of " <> choices groupName <> ", comma-separated")
                . parseByName groupName
            )
            (Text.splitOn "," raw)
            >>= \groups -> case groups List.\\ nub groups of
                [] -> Right groups
                again : _ ->
                    Left
                        ( usage
                            ("--by " <> raw)
                            (groupName again <> " is named twice: each group is one column, named once")
                        )
    reportAbout = \case
        RunsReport ->
            "One row per run: its status, counts, tokens, open gaps and signals; then the tokens no run claims, as unattributed"
        StepsReport -> "Each step visit: its length and the agent time in it (v_steps)"
        SignalsReport ->
            "Each refusal, refused hand-back or spawn, blocked call, agent error, stop, override, void, extension and stuck question (v_signals)"
        FeedbackReport -> "Each recorded feedback: its sentiment, words, and where the run stood"
        WaitsReport -> "Per run and step: visits, time, agent time and time with no agent"
    -- Each end of a range with its own parser: a date is another time at each.
    sinceOption =
        timeOption
            "since"
            "an RFC 3339 time, or a date, from the start of that UTC day"
            parseSince
    untilOption =
        timeOption
            "until"
            "an RFC 3339 time, or a date for that whole UTC day, the end included"
            parseUntil
    -- The fix is this command with a time that reads.
    timeOption name format parseTime command about =
        timeOf
            <$> textOption name "<time>" (about <> "; " <> format)
      where
        option = "--" <> Text.pack name
        timeOf raw =
            maybe
                ( Left
                    ( Failure
                        BadInput
                        (option <> " " <> raw)
                        "a time is a date, such as 2026-11-27, or an RFC 3339 date-time, such as 2026-11-27T09:00:00Z"
                        (pure (command <> " " <> option <> " 2026-11-27T09:00:00Z"))
                    )
                )
                Right
                (parseTime raw)
    reviewedPr raw = parsedOr ("--pr " <> raw) ("the PR is " <> prUrlRule) (parsePrUrl raw)
    wakeArm =
        sub
            "arm"
            "Arm the sleeper: exit 0 for a live run, logged; exit 1 for none, which needs no sleeper"
            (pure (Right (Wake Arm)))
    wakeEnded =
        sub
            "ended"
            "Whether a child the lead spawned ended since the arm, read only: exit 0 names it; exit 1 for none"
            (pure (Right (Wake Poll)))
    wakeCheck =
        sub
            "check"
            "Check the run, logged: exit 2 wakes the lead, with what to tell it on stderr; exit 0 lets it sleep"
            (pure (Right (Wake Check)))
    chief =
        fmap Chief
            <$> Chief.chiefInfo
                (fmap relayedOnly <$> answerArgs (many (textArgument "<answer>")))
    relayedOnly = \case
        RelayAnswers relayed -> Just relayed
        _ -> Nothing
    footer =
        [ "kinds: " <> choices kindName
        , "stop reasons: " <> choices reasonText
        , "roles: " <> Text.unwords (map roleText (agentRoles steps))
        , "areas (a fixer's Touches: line): " <> choices areaText
        , ""
        , "Exit 0 ok; 2 bad usage, a bad log line or a refused event; 1 a git or disk failure."
        , "Exit 3: state report review's run is not finished, or no run reviews the PR."
        , "A refusal prints `state <command>: what - why`, then `fix: <command>`."
        , "Run 'state <command> --help' for a command's arguments."
        ]
    -- The one full statement of which row holds a fact: the skills point here.
    recordFooter =
        [ "A commit event records HEAD. Record a fact by the first row that fits:"
        , "- user_needed '<text>' the moment the user must act by hand. It tells no one: still ask or hand back. Then user_needed <run:seq> --done once done."
        , "- instructed <kind> '<words>' for the user's words verbatim. goal: what to build, only when the user changes it; scope: what is in or out; rule: a standing do or don't; permission: what the user allows. --replaces <seq> retires an earlier one."
        , "- decision '<words>' for what you decided without the user. --important: risky or hard to undo. An unfixed security hole is never logged: tell it in the session."
        , "- state note --topic <topic> " <> tierChoice <> " '<text>' for prose context."
        , "- stopgap <key> <json> --reason "
            <> slotName WhySlot
            <> " for a keyed value read back later, only when no typed row fits; stopgap <key> --unset --reason "
            <> slotName WhySlot
            <> " when it ends."
        , "Never a secret in any row. Single quotes keep the words verbatim in the shell."
        ]
    anyRole = agentRoles steps <> map (.name) Role.roles
    above = \case
        "user" -> Right TheUser
        raw -> ParentRun <$> runId raw
    answerArgs given =
        answerOf
            <$> textArgument "<qid>"
            <*> ( Optparse.flag'
                    AsOther
                    ( Optparse.long "other"
                        <> Optparse.help "a reply none of the options covers, or a new request"
                    )
                    <|> Optparse.flag'
                        AsPark
                        ( Optparse.long "park"
                            <> Optparse.help "leave the question open for a later answer: the words say why"
                        )
                    <|> pure AsChosen
                )
            <*> given
            <*> optional
                (textOption "by" "user|<run>" "who answered, when not whoever started the run")
            <*> optional
                ( textOption
                    "said"
                    "<words>"
                    "chief only: the user's own words, for answers to the questions of any run, each by its code or qid: state answer \"K52 A, N7 3\" --said \"<words>\". A comma before a code starts the next answer; with --other the text is one answer"
                )
            <*> optional
                ( textOption
                    "quote"
                    "<line>"
                    "chief only: chief's own answer to one question, on proof: a line of the user's own words in chief's run, or with --file of that file, and a second-opinion agent that agreed. A line of a permission of the user's in force needs no opinion, and answers any open question. The autonomous mode's line needs none either, and answers a parked question too, and one not yet handed up that may go to the user"
                )
            <*> optional
                ( textOption
                    "file"
                    "<path>"
                    "with --quote: the file that holds it on origin's main, from the top of the asking run's repo"
                )
    answerOf qid mode given by userWords quoted file = do
        traverse_ (Left . noAnswerOption) (mapMaybe optionTyped (qid : given))
        case (quoted, file) of
            (Just line, _) ->
                RelayAnswers <$> provenAnswer whole mode by userWords line file
            (Nothing, Just _) ->
                Left (provenUsage "--file" "it says where a --quote stands, and there is none")
            (Nothing, Nothing)
                | isJust userWords || namesCode qid ->
                    RelayAnswers <$> relayedAnswers whole mode by userWords
                | otherwise -> plainAnswer qid mode (Text.unwords given) by
      where
        whole = Text.unwords (qid : given)
    plainAnswer qid mode words' by = case (mode, by) of
        (AsChosen, _) -> OnRun . Answer qid (Chose words') <$> traverse above by
        (AsOther, _) -> OnRun . Answer qid (Other words') <$> traverse above by
        (AsPark, Nothing) -> OnRun . Park qid <$> oneLine words'
        (AsPark, Just _) ->
            Left (usage "--park with --by" "a park is the run's own: it names no one above")

{- | The option this argument of an answer looks like, as @--later@ of
@--later=now@: the free words take one no answer has in, which would land in
the answer. An argument with a space in it is quoted words. This departs from
POSIX Utility Syntax Guideline 10, by which all after a bare @--@ are operands:
optparse drops the @--@, so the words after it look like options here.
-}
optionTyped :: Text -> Maybe Text
optionTyped argument
    | "--" `Text.isPrefixOf` name, not (Text.any isSpace name) = Just name
    | otherwise = Nothing
  where
    name = Text.takeWhile (/= '=') argument

noAnswerOption :: Text -> Failure
noAnswerOption option =
    Failure
        BadInput
        option
        "state answer has no such option"
        ( pure
            ( "state answer --help"
                `commented` "run the typed command again with the words quoted as one argument that does not open with --"
            )
        )

askCommand :: Ask.Asked -> Command
askCommand =
    OnRun . \case
        Ask.OwnQuestion kind route text labels -> AskOwn kind route text labels
        Ask.PutQuestion kind from text labels -> AskFrom kind from text labels

ruleCommand :: Ask.Ruled -> Command
ruleCommand (Ask.Ruled qid raise proposal) = OnRun (RuleOn qid raise proposal)

forwardedCommand :: Ask.Raised -> Command
forwardedCommand (Ask.Raised qid raise) = OnRun (Forward qid raise)

epicCommand :: Task.EpicEdit -> Command
epicCommand (Task.EpicEdit epic move) = OnRun (MoveEpic epic move)

taskCommand :: Task.TaskEdit -> Command
taskCommand =
    OnRun . Record . \case
        Task.AddTask task -> AddsTask task
        Task.ChangeTask task edit -> ChangesTask task edit
        Task.DropTask task -> OnTask task (OfWorkgraph . TaskDropped)

sliceCommand :: Task.SliceEdit -> Command
sliceCommand = \case
    Task.AddSlice rows rids repair slice ->
        OnRun (Record (AddsSlice rows rids repair slice))
    Task.ChangeSlice slice rows rids repair edit ->
        OnRun (Record (ChangesSlice slice rows rids repair edit))
    Task.DropSlice slice -> OnRun (Record (Plain (OfWorkgraph (SliceDropped slice))))
    Task.MoveSlice slice move -> OnRun (Record (MovesSlice slice move))
    Task.MergedSlice slice sha -> MergeSlice slice sha

roadmapCommand :: Roadmap.RoadmapStep -> Command
roadmapCommand = \case
    Roadmap.ListItems -> ShowRoadmap
    Roadmap.EditItems edit -> EditRoadmap edit
    Roadmap.TakeFrom run -> TakeRoadmap run

retryCommand :: Task.Retrial -> Command
retryCommand (Task.Retrial task retrying why) = OnRun (Retry task retrying why)

requirementCommand :: Requirement.RequirementEdit -> Command
requirementCommand =
    OnRun . Record . \case
        Requirement.AddRequirement requirement -> AddsRequirement requirement
        Requirement.ChangeRequirement rid text -> Plain (OfRequirement (RequirementChanged rid text))
        Requirement.DropRequirement rid -> Plain (OfRequirement (RequirementDropped rid))

reviewCommand :: ReviewEvent -> Command
reviewCommand = OnRun . Record . Plain . OfReview

noteCommand :: Notes.NewNote -> Command
noteCommand (Notes.NewNote topic text labels tier) = OnRun (NoteOn topic text labels tier)

retierCommand :: NoteEvent -> Command
retierCommand = OnRun . Record . Plain . OfNote

artifactCommand :: Notes.RegisterAt -> Command
artifactCommand (Notes.RegisterAt location from by labels tier) =
    Register location from by labels tier

gapCommand :: Gap.GapEdit -> Command
gapCommand (Gap.GapEdit gap change) = ChangeGap gap change

feedbackCommand :: FeedbackEvent -> Command
feedbackCommand = OnRun . Record . Plain . OfFeedback

handoverCommand :: Handover.HandingOver -> Command
handoverCommand (Handover.HandingOver handover review) = HandOver handover review

relayCommand :: Handover.RelayAsk -> Command
relayCommand = \case
    Handover.SuccessorAt site -> RelaySuccessor site
    Handover.PredecessorGone run -> RelayEnded run
    Handover.AwaitFor wait seconds run -> RelayAwait wait seconds run

handbackCommand :: Handbacks.HandedBack -> Command
handbackCommand (Handbacks.HandedBack role child worked) = HandbackOf role child worked

reviewersCommand :: Review.ReviewersAsk -> Command
reviewersCommand (Review.ReviewersAsk fuel tiered groups) = Reviewers fuel tiered groups

resumeArgs :: Optparse.Parser (Either Failure Command)
resumeArgs =
    (\run reopen -> (`InitResume` reopen) <$> runId run)
        <$> textOption
            "resume"
            "<run>"
            "the run to take over, with its notes restored: it stays in its worktree while that is one, else moves here"
        <*> optional
            ( textOption
                "reopen"
                "<why>"
                "a stopped run goes on where it stopped, saying why"
            )

initArgs :: Optparse.Parser (Either Failure Command)
initArgs =
    init'
        <$> textOption "notes" "<dir>" "the directory of the run's notes, an absolute path"
        <*> optional flowOption
        <*> optional (textOption "parent" "<run>" "a child run's parent run")
        <*> optional
            (textOption "task" "<id>" "the task of the parent's fan-out this child run takes")
        <*> optional
            ( textOption
                "pr"
                "<url>"
                "the open PR a user's run takes another round on, or a review run reviews"
            )
        <*> optional
            (textOption "base" "<ref>" "a review run's base: it reviews the diff from it")
        <*> Optparse.switch
            ( Optparse.long "child"
                <> Optparse.help
                    "a subagent's run whose spawner holds no run to link: it hands everything back"
            )
        <*> optional (textOption "goal" "<goal>" "the run's goal, word for word")
  where
    init' notesRaw flowRaw parentRaw taskRaw prRaw baseRaw child goalRaw = do
        notes <- notesDir notesRaw
        goal <-
            traverse
                ( parsedOr
                    "--goal"
                    "the run's goal is the user's words: one character at least that is no space"
                    . parseVerbatim
                )
                goalRaw
        flowName <- traverse flowNamed flowRaw
        flow <- flowFor flowName prRaw baseRaw
        -- A review run's PR is what it reviews, not one it takes a round on.
        let roundOn = case flow of
                Just (Reviews _ _) -> Nothing
                Just (Leads _) -> prRaw
                Nothing -> prRaw
        origin <- originFor child roundOn parentRaw taskRaw
        Right (Init InitArgs {notes, flow, origin, goal})
    -- What the run follows, by its flow's name, its @--pr@ and its @--base@.
    flowFor flowName prRaw baseRaw = case (flowKind <$> flowName, prRaw, baseRaw) of
        (Just (Left reviewed), Just pr, Nothing) -> Just . Reviews reviewed . ReviewsPr <$> roundPr pr
        (Just (Left reviewed), Nothing, Just base) ->
            Right (Just (Reviews reviewed (ReviewsFrom (Branch base))))
        (Just (Left _), Just _, Just _) ->
            Left
                ( usage
                    "--pr with --base"
                    "a review run reviews a PR or the diff from a base, not both"
                )
        (Just (Left reviewed), Nothing, Nothing) -> Left (untargetedReview reviewed)
        (_, _, Just _) ->
            Left
                ( usage
                    "--base"
                    ("only a review run, --flow " <> reviewedNames <> ", takes a base")
                )
        (Just (Right led), _, Nothing) -> Right (Just (Leads led))
        (Nothing, _, Nothing) -> Right Nothing
    -- Who started the run, by @--child@, the PR it takes a round on, its @--parent@ and its @--task@.
    originFor child roundOn parentRaw taskRaw = case (roundOn, parentRaw, taskRaw) of
        _ | child, any isJust [parentRaw, taskRaw] -> Left childWithParent
        (Nothing, Nothing, Nothing) -> Right (mine OwnPr)
        (Just pr, Nothing, Nothing) -> mine . RoundOn <$> roundPr pr
        (Just _, _, _) ->
            Left
                (usage "--pr with --parent" "a child run takes its PR from its parent's task")
        (Nothing, Just run, Just task) -> FromParent . (`Parent` InFan (Tasked (TaskId task))) <$> runId run
        (Nothing, Just run, Nothing) -> FromParent . (`Parent` Direct) <$> runId run
        (Nothing, Nothing, Just _) ->
            Left
                ( usage
                    "--task without --parent"
                    "a child run names its parent's run, and its task at a fan-out"
                )
      where
        mine = if child then FromCaller else FromUser
    childWithParent =
        usage
            "--child with --parent"
            "a --child run links to no parent run; a linked child names --parent alone, and --task at a fan-out"
    roundPr raw =
        maybe
            ( Left
                ( Failure
                    BadInput
                    ("--pr " <> raw)
                    ("the PR is " <> prUrlRule)
                    (pure "state init --notes <dir> --pr https://github.com/<owner>/<repo>/pull/<n>")
                )
            )
            Right
            (parsePrUrl raw)

-- | One subcommand per event the table holds, its flags its options.
recordEvent :: ScopePath -> Optparse.Parser (Either Failure Command)
recordEvent scope = Optparse.hsubparser (Optparse.metavar "EVENT" <> foldMap event recordables)
  where
    event r =
        Optparse.command
            (Text.unpack r.name)
            ( Optparse.info
                (recording r <$> positionals r <*> flags r)
                (Optparse.progDesc (Text.unpack (describe r)) <> freeWords r)
            )
    recording r positional options =
        OnRun . Record
            <$> first (badArguments r) (r.parse (Args scope positional options))
    badArguments r misuse = Failure BadInput ("record " <> qualified r) why (pure fix)
      where
        (why, fix) = case misuse of
            Misshaped misshaped ->
                (misshaped, Text.strip ("state record " <> qualified r <> " " <> usageOf r))
            LoggedBy elsewhere command -> (elsewhere, command)
    qualified r = qualifyText scope r.name
    positionals r
        | Text.null r.positional = pure []
        | otherwise = many (textArgument r.positional)
    flags r = concat <$> traverse flag r.flags
    flag f = case f.arity of
        -- The event's parse refuses it missing, with a fix line optparse's own "Missing:" lacks.
        Required -> toList <$> optional (valued f)
        Optional -> toList <$> optional (valued f)
        Repeated -> many (valued f)
        -- A switch given is an option with no value, as 'App.Record.switched' reads it.
        Switch ->
            (\on -> [(f.name, "") | on])
                <$> Optparse.switch (Optparse.long (Text.unpack f.name))
    valued f =
        (f.name,)
            <$> Optparse.strOption
                (Optparse.long (Text.unpack f.name) <> Optparse.metavar (Text.unpack f.value))
    -- An event's positionals may be free text, which may start with a dash.
    freeWords r = if Text.null r.positional then mempty else Optparse.forwardOptions
    describe r = if Text.null (usageOf r) then "no arguments" else usageOf r

{- | A block of the flow, by @--flow@, or a role's Fuel rows, by @--role@:
@fuel@ takes a role and no flow, every other block a flow and no role.
-}
renderOf :: Maybe Text -> Maybe Text -> Maybe Text -> Either Failure Command
renderOf block flow fuelRole
    | block == Just fuelBlock = case (fuelRole, flow) of
        (Just raw, Nothing) -> RenderFuel <$> fuelRoleNamed raw
        (Just _, Just other) -> Left (usage ("fuel --flow " <> other) "fuel takes --role, not --flow")
        (Nothing, _) -> Left (usage "fuel with no --role" ("--role is one of " <> fuelRoleChoices))
    | otherwise = case fuelRole of
        Just raw -> Left (usage ("--role " <> raw) "only fuel takes --role")
        Nothing ->
            Render
                <$> maybe (Right States) (named "block" (parseByName blockName)) block
                <*> flowOf flow
  where
    fuelRoleNamed raw =
        parsedOr
            ("no role " <> raw)
            ("--role is one of " <> fuelRoleChoices)
            (lookup raw [(fuelRoleName r, r) | r <- fuelRoles])

-- | Every role's name, as a usage line offers them: @a|b|c@.
fuelRoleChoices :: Text
fuelRoleChoices = Text.intercalate "|" (map fuelRoleName fuelRoles)

-- | The block that prints a role's Fuel rows, apart from 'Block' as it takes a role, not a flow.
fuelBlock :: Text
fuelBlock = "fuel"

flowOption :: Optparse.Parser Text
flowOption = textOption "flow" (choices flowText) "the flow (default engineer)"

flowOf :: Maybe Text -> Either Failure FlowName
flowOf = maybe (Right defaultFlow) flowNamed

{- | Whether this @state answer@ is typed as relayed: its first argument may
then hold the answers too. A plain one lacking its words is optparse's to refuse.
-}
relays :: [Text] -> Bool
relays argv =
    or
        [ flag `Text.isPrefixOf` word
        | flag <- ["--said", "--quote", "--file"]
        , word <- argv
        ]
        || any namesCode (take 1 (drop 1 argv))

-- | Whether the text starts with a question's code, which only a relayed answer takes.
namesCode :: Text -> Bool
namesCode raw = case leadingQuestion raw of
    Just (TypedCode _) -> True
    Just (TypedQId _) -> False
    Nothing -> False

-- | @state resume@ of the run typed, if any, at the @--page@ typed, if any.
resumeOf :: Maybe Text -> Maybe Text -> Either Failure Command
resumeOf typedRun typedPage = do
    run <- traverse runId typedRun
    Resume run <$> traverse (parseCursorOr (resumeCommand run)) typedPage

-- | A role of the family of one of these roles, as named: a family's member is its own role.
knownRole :: Steps -> [AgentRole] -> Text -> Either Failure AgentRole
knownRole steps roles raw
    | inFamilies steps roles raw = Right (AgentRole raw)
    | otherwise =
        Left
            (usage ("no role " <> raw) ("one of " <> Text.unwords (map roleText roles)))

{- | A role a step runs as, else a child run by its id: a run id never names a
role, which the step table spells in full.
-}
asker :: Steps -> [AgentRole] -> Text -> Either Failure Asker
asker steps roles raw
    | inFamilies steps roles raw = Right (Subagent (AgentRole raw))
    | otherwise = ChildRun <$> runId raw

-- | Whether the role named is in the family of one of these roles.
inFamilies :: Steps -> [AgentRole] -> Text -> Bool
inFamilies steps roles raw = familyOf steps (AgentRole raw) `elem` roles

{- | A run's notes dir, one spelling of it: the log's start and the same-dir
check both hold this value. Unquoted, as the brief's init line prints it, and
a later reader runs in another directory than init did.
-}
notesDir :: Text -> Either Failure ShellPath
notesDir raw =
    parsedOr
        ("--notes " <> raw)
        ("the notes dir is " <> Text.pack shellPathRule)
        (shellPath (dropTrailingPathSeparator (normalise (Text.unpack raw))))

blockName :: Block -> Text
blockName = \case
    States -> "states"
    Mermaid -> "mermaid"
    Kinds -> "kinds"
    StopRule -> "stop-rule"
    PlanWrong -> "plan-wrong"
    HooksRule -> "hooks"
    InitLine -> "init"
    Gaps -> "gaps"
    ReviewHandback -> "review-handback"
    SeverityCaps -> "severity-caps"

-- | A log whose first line starts no run: it has no flow to explain against.
notStarted :: Failure
notStarted =
    Failure
        BadInput
        "the log"
        "its first line is not started"
        (pure ("state init --notes " <> slot NotesSlot))

{- | A refusal a command logs as @refused@, or only tells when no run may
take it: the fold's, or one the command meets before it folds. A parse or
usage failure is none: it logs nothing and has no code.
-}
data CommandRefusal
    = {- | A step's event the run does not take: by the fold, or by a check
      the command makes before it folds.
      -}
      StepRefused Steps.Refusal
    | -- | A file the command reads is missing, or may not be read.
      FileUnreadable AbsPath
    | -- | Evidence naming a line no run stores: the run, and the seq.
      UnknownEvent EventRef
    | {- | A need's close naming a line of a run outside the caller's run
      tree, the store lacking it too: the line, the caller's run, and its
      open needs. Only told, as neither run may take it.
      -}
      OutsideRunTree EventRef RunId [EventRef]
    | -- | A @state sql@ statement not run. Only told, as no run takes it.
      SqlRefused SqlRefusal
    | -- | An escape hatch ('hatchOf') in a strict run: its hooks and edges alone move it.
      StrictHatch Hatch
    | {- | A link of the gap of the first ref to the gap of the second, which
      the runs together refuse ('GapCluster.decideLink'): the dup's run
      logs it.
      -}
      LinkRefused EventRef EventRef GapCluster.LinkRefusal
    | -- | A flag of a roadmap command that was not read. Only told.
      RoadmapInputRefused Roadmap.InputRefusal
    | -- | A roadmap command that made no event of its flags. Only told.
      RoadmapEditRefused Roadmap.EditRefusal
    | -- | A take of the roadmap of the run it names. Only told.
      RoadmapTakeRefused RunId Roadmap.TakeStop
    deriving stock (Eq, Show)

{- | The escape hatch a command is, if any: a move the run's hooks or its
graph's edges make, made by hand. A strict run refuses each one
('StrictHatch'), and no fix line a strict run prints names one. A worker's
spawn and hand-back recorded by hand are hatches whatever recorded them
before: the hook records both.
-}
hatchOf :: Command -> Maybe Hatch
hatchOf = \case
    HandbackOf {} -> Just PipedHandback
    OnRun command -> case command of
        Override {} -> Just Strictness.Override
        Void {} -> Just Strictness.Void
        -- Along an arrow of the flow, on the user's words: no way round it.
        Replan _ -> Nothing
        Record recording -> recordingHatch recording
        RecordUnknown {} -> Nothing
        Brief {} -> Nothing
        ShowRun -> Nothing
        AskOwn {} -> Nothing
        AskFrom {} -> Nothing
        RuleOn {} -> Nothing
        Forward {} -> Nothing
        Retry {} -> Nothing
        Answer {} -> Nothing
        Park {} -> Nothing
        StopRun {} -> Nothing
        Pending -> Nothing
        ListRequirements -> Nothing
        NoteOn {} -> Nothing
        MoveEpic {} -> Nothing
        RaiseFrom {} -> Nothing
    RelayAnswers {} -> Nothing
    Init {} -> Nothing
    InitResume {} -> Nothing
    Next _ -> Nothing
    Render {} -> Nothing
    RenderFuel {} -> Nothing
    Help -> Nothing
    ListRoles -> Nothing
    Move {} -> Nothing
    Dump {} -> Nothing
    Tasks -> Nothing
    HandOver {} -> Nothing
    RelaySuccessor {} -> Nothing
    RelayEnded {} -> Nothing
    RelayAwait {} -> Nothing
    Wake {} -> Nothing
    Chief {} -> Nothing
    AwaitResumes -> Nothing
    ShowStored {} -> Nothing
    Register {} -> Nothing
    Resume {} -> Nothing
    ChangeGap {} -> Nothing
    Report {} -> Nothing
    ReportGaps {} -> Nothing
    ReportUsage {} -> Nothing
    ReportFriction _ -> Nothing
    ReportDecisions _ -> Nothing
    Search {} -> Nothing
    ReportReview {} -> Nothing
    Sql {} -> Nothing
    Listen {} -> Nothing
    Reviewers {} -> Nothing
    ConcernRaise {} -> Nothing
    MergeSlice {} -> Nothing
    ShowRoadmap -> Nothing
    EditRoadmap _ -> Nothing
    TakeRoadmap _ -> Nothing

-- | The hatch a @state record@ is: a worker's spawn or hand-back the hook records.
recordingHatch :: Recording -> Maybe Hatch
recordingHatch = \case
    Plain event -> eventHatch event
    MovesSlice _ move -> case move 1 of
        WorkerSent _ -> Just HandSpawn
        WorkerEnded {} -> Just PipedHandback
        WorkerStopped -> Nothing
        SliceMerged _ _ -> Nothing
        WorktreeCut _ -> Nothing
    AtHead {} -> Nothing
    NamesFile _ _ event -> eventHatch event
    Filing {} -> Nothing
    OnTask {} -> Nothing
    OnChild {} -> Nothing
    AddsTask {} -> Nothing
    ChangesTask {} -> Nothing
    HeadOf {} -> Nothing
    OnTasks {} -> Nothing
    NeedDone {} -> Nothing
    MovesTask {} -> Nothing
    AddsSlice {} -> Nothing
    ChangesSlice {} -> Nothing
    AddsRequirement {} -> Nothing
    Judging {} -> Nothing
    JoinsFix event -> eventHatch (event Set.empty)
    Picking {} -> Nothing
    Triaging {} -> Nothing

{- | The hatch an event recorded by hand is: a step's spawn or hand-back, or
a reviewer's. Of the many events a command records, only these are the
hooks' to record.
-}
eventHatch :: Event -> Maybe Hatch
eventHatch = \case
    Took _ outcome -> outcomeHatch (Catalog.outcomeEvent outcome).outcome
    OfReview (ReviewerMoved _ move) -> case move of
        ReviewerSent -> Just HandSpawn
        ReviewerHandedBack {} -> Just PipedHandback
        ReviewerStopped -> Nothing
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
    OfNote Event.UserMessage {} -> Nothing
    OfNote Event.FactLogged {} -> Nothing
    OfPlanning Event.PlanChanged {} -> Nothing
    OfWorkgraph Event.SliceAdded {} -> Nothing
    OfWorkgraph Event.SliceChanged {} -> Nothing
    OfWorkgraph Event.SliceDropped {} -> Nothing
    OfWorkgraph Event.SliceMoved {} -> Nothing
    OfRequirement Event.RequirementAdded {} -> Nothing
    OfRequirement Event.RequirementChanged {} -> Nothing
    OfRequirement Event.RequirementDropped {} -> Nothing
    OfFeedback Event.FedBack {} -> Nothing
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
    Event.HandedOut {} -> Nothing
    Event.OfEngine Event.Titled {} -> Nothing
    Event.Chief {} -> Nothing
    Event.Roadmap {} -> Nothing

-- | A refusal as the log keeps it, for @next@ and @show@ to warn of.
refusedNote :: OpenGraph -> Strictness -> Fuel -> Node -> CommandRefusal -> Note
refusedNote g strict fuel at refusal =
    Note
        (refusalCode refusal)
        (failure.what <> " - " <> failure.why)
        (Text.intercalate noteFixSeparator (toList failure.fixes))
  where
    failure = explainRefusal g strict fuel at refusal

-- | A logged refusal as the reader sees it: what was refused, then its fixes.
noteLines :: Note -> [Text]
noteLines note = ("refused: " <> note.message) : fixLines (noteFixes note)

-- | A logged refusal's fix lines, each without its @fix: @ ('fixLines' prints them).
noteFixes :: Note -> NonEmpty Text
noteFixes note =
    fromMaybe (pure note.fix) (nonEmpty (Text.splitOn noteFixSeparator note.fix))

{- | The log keeps a note's fix lines in one text, each after the first
behind this: the shape every log holds since a refusal took several fixes.
-}
noteFixSeparator :: Text
noteFixSeparator = "\nfix: "

-- | Fix lines as the reader runs them: each on its own line, behind one @fix: @.
fixLines :: (Foldable t) => t Text -> [Text]
fixLines = map ("fix: " <>) . toList

-- | A worker refused while a plan change holds the work not begun: the new plan lets it start.
heldByReplan :: Text -> Failure
heldByReplan work =
    refused
        ("a worker for " <> work)
        "the user changed the plan: no work starts until the new plan's slice.done or breakdown.done"
        (goOn `commented` "go on with the new plan; it keeps, reworks or drops this")

{- | A command's refusal, as the reader acts on it: what, why, and the
commands to run instead, each one shell line with every value the kernel
knows filled in, and only a 'Slot' for the agent's own.
-}
explainRefusal ::
    OpenGraph -> Strictness -> Fuel -> Node -> CommandRefusal -> Failure
explainRefusal g strict fuel at = \case
    StrictHatch hatch ->
        Failure
            BadInput
            (hatchText hatch)
            "a review run the user started is strict: its hooks and its graph's edges alone move it"
            (pure (goOn `commented` hatchFix hatch))
    -- No command makes a file: the reader writes it, or names another.
    FileUnreadable path ->
        Failure
            BadInput
            ("file_unreadable " <> Text.pack (absPathText path))
            "it does not exist, or may not be read"
            ( pure
                "# write it first, or name the file at its path, then run the command again"
            )
    UnknownEvent ref ->
        Failure
            BadInput
            ("event " <> eventRefText ref)
            "no run in the store has such a line"
            (pure ("state dump " <> runIdText ref.run `commented` "name a line it prints"))
    OutsideRunTree ref caller open -> outsideRunTree ref caller open
    SqlRefused refusal -> sqlRefused refusal
    LinkRefused dup root refusal -> Gap.linkRefused dup root refusal
    RoadmapInputRefused refusal -> roadmapFailure (Roadmap.inputRefused refusal)
    RoadmapEditRefused refusal -> roadmapFailure (Roadmap.notMade refusal)
    RoadmapTakeRefused from stop -> roadmapFailure (Roadmap.takeRefused from stop)
    StepRefused refusal -> Steps.explain fixes (explain g strict fuel at) refusal
  where
    fixes =
        Steps.FixLines
            { addRequirement = Requirement.requirementAddFix
            , planAgain = atStep g at reviewPlanDone (recordPlan [])
            , stopRun = (stopOption slot).command
            , triageAgain = triageAgain at
            , decide = decideFlag
            }

-- | The library's words of a refusal, as a failure.
roadmapFailure :: Roadmap.Refused -> Failure
roadmapFailure refusal =
    Failure
        BadInput
        refusal.what
        refusal.why
        (fmap (\fix -> fix.command `commented` fix.fitsWhen) refusal.fixes)

-- | A hatch as the refusal names it.
hatchText :: Hatch -> Text
hatchText = \case
    Strictness.Override -> "state override"
    Strictness.Void -> "state void"
    HandSpawn -> "a spawn recorded by hand"
    PipedHandback -> "a hand-back given by hand"

{- | Why @state next@ is the way on from a refused hatch: the move the run
takes instead, legal in a strict run.
-}
hatchFix :: Hatch -> Text
hatchFix = \case
    Strictness.Override -> "it names the edge the run takes from where it is"
    Strictness.Void -> "a logged line stays: it names the move on from it"
    HandSpawn -> "spawn the agent its SPAWN names: the spawn hook records it"
    PipedHandback ->
        "the hand-back hook records each one; "
            <> failedHandback Strict (failedPipe "state handback <role>")

-- | A triage whose false positives name no line to check: the review logged no head commit, as a log an older kernel wrote.
noReviewedHead :: Node -> Failure
noReviewedHead at =
    Failure
        BadInput
        "false_positive"
        "the review logged no head commit to check a line at"
        ( pure
            ( triageAgain at ("--decide " <> slot IdSlot <> "=" <> slot DecisionSlot)
                `commented` ("each false positive dropped for another reason; " <> Steps.triageFlagsItHad)
            )
        )

-- | The triage again where the run stands, with this flag: a corrected triage, never a move past it.
triageAgain :: Node -> Text -> Text
triageAgain at flag = Text.unwords ["state record", eventText (qualifiedAt at triageDone), flag]

{- | A need's close naming a line outside the caller's run tree, told with
its code, as no run logs it.
-}
outsideRunTree :: EventRef -> RunId -> [EventRef] -> Failure
outsideRunTree ref caller open =
    Failure
        BadInput
        ( (refusalCode (OutsideRunTree ref caller open)).codeText
            <> " "
            <> eventRefText ref
        )
        ("no run of run " <> runIdText caller <> "'s tree has such a line")
        (Ask.needCloses open)

-- | A @state sql@ statement not run, told with its code.
sqlRefused :: SqlRefusal -> Failure
sqlRefused refusal =
    Showing
        BadInput
        (refusalCode (SqlRefused refusal)).codeText
        why
        shown
        (pure fix)
  where
    (why, shown, fix) = case refusal of
        SqlNotReadOnly ->
            ( "state sql runs a SELECT only: no write, ATTACH, PRAGMA or WITH RECURSIVE"
            , ""
            , "state sql \"SELECT * FROM v_steps\""
            )
        SqlNotOneStatement ->
            ( "state sql runs exactly one statement"
            , ""
            , "state sql \"SELECT * FROM v_steps\""
                `commented` "one statement, no semicolon between two"
            )
        SqlError detail ->
            ( detail
            , ""
            , "state sql \"SELECT sql FROM sqlite_schema\""
                `commented` "it prints every table and view"
            )
        SqlUnknownName detail held -> (detail, relationLines held, relationFix)

{- | A refusal of the fold, as the reader acts on it: what, why, and the
commands to run instead, from the edges out of where the run is that the
run's Fuel would take: a hand-back is never named, as its hand-back records it.
Where the remedy is to go on with the run or wait for a worker, the fix is
@state next@.
-}
explain :: OpenGraph -> Strictness -> Fuel -> Node -> Refusal -> Failure
explain g strict fuel at = \case
    NotStarted -> notStarted
    StartedTwice -> refused "started" "the run has started already" goOn
    OtherRun run ->
        refused
            "the line"
            ("it is run " <> runIdText run <> "'s, not this log's")
            (resumeInit run `commented` ("only to work on run " <> runIdText run))
    Barred run barred -> case barred of
        AfterStop stop ->
            refused
                "the event"
                ("the run stopped: " <> stopText stop)
                (reopenInit run (slot WhySlot) `commented` "takes it over where it stopped")
        NotStopped ->
            refused
                "the reopen"
                "the run did not stop: it goes on as it is"
                (resumeInit run)
        AfterFinish ->
            refused
                "the event"
                "the run finished: it takes no more work"
                ( "state init --notes "
                    <> slot NotesSlot `commented` "a new run, in a new notes dir"
                )
    -- A child's event where the run stands at its fan-out's breakdown or merge: its own state takes it.
    NoEdge _ event
        | event.outcome `elem` [spawnedOutcome, handedBackOutcome]
        , Just scoped <- State.fanAt at ->
            refused
                (eventText event)
                ( "the run is at "
                    <> atText at
                    <> ": a child's spawn and hand-back are taken at "
                    <> fanState scoped
                    <> " or off the fan-out"
                )
                (override (fanState scoped) `commented` "then run the child's command again")
    NoEdge _ event -> choose (eventText event) ("no such arrow out of " <> atText at) records
    NotSkippable _ -> refused "the skip" "this Fuel never skips the block" goOn
    OutOfBudget cap allowed ->
        choose
            ("the spend at " <> atText at)
            ( someMeterName cap.meter
                <> " allows "
                <> tshow allowed
                <> " at this Fuel, all spent"
            )
            (atPlace (\place -> capFixes strict g place cap.atCap))
    StillOpen open ->
        refused
            ("leaving " <> atText at)
            (tshow open <> " spawned here have yet to hand back")
            goOn
    NothingToExtend ->
        refused
            "extend"
            ("the run is at " <> atText at <> ", where no budget asks the user to go on")
            goOn
    NoSingleState (StateName name) ->
        refused
            ("override to " <> name)
            "the flow has no single state of that name"
            ( override (slot StateSlot)
                `commented` ( "one of: "
                                <> Text.unwords
                                    ( case filter (namesState name) stateNames of
                                        [] -> stateNames
                                        matching -> matching
                                    )
                            )
            )
    NothingToReplan words' ->
        refused
            "replan"
            "no plan or design is logged that the words could change"
            ( "state record instructed "
                <> instructionKindText ScopeInstruction
                <> " "
                <> shellWord (verbatimText words')
            )
    SliceHeld slice -> heldByReplan (Slice.sliceText slice)
    TaskHeld task -> heldByReplan ("task " <> taskIdText task)
    AskedTwice qid -> question (Ask.AskedTwice qid)
    NotPending qid -> question (Ask.NotPending qid)
    AlreadyForwarded qid -> question (Ask.AlreadyForwarded qid)
    NotForwarded qid -> question (Ask.NotForwarded qid)
    IsParked qid -> question (Ask.IsParked qid)
    AnsweredOtherwise qid earlier -> question (Ask.AnsweredOtherwise qid earlier)
    NotAllowed refusal -> question (Ask.NotAllowed refusal)
    NotAbove qid who -> question (Ask.NotAbove qid who)
    UnknownBasis qid event -> question (Ask.UnknownBasis qid event)
    FanRefused refusal -> Task.explainTask fuel (fanState <$> State.fanAt at) refusal
    SliceRefused refusal -> Task.explainSlice refusal
    NoSlice -> Task.noSlice
    RequirementRefused refusal -> Requirement.explainRequirement refusal
    ReviewerRefused refusal -> Review.explainReviewer (byHand strict spawnedOutcome) refusal
    VerifierUnbriefed group ->
        refused
            ("verifier " <> Verifier.groupText group)
            "its prompt is not its brief: spawn it again with the whole output of this line as its prompt, as printed"
            (briefCommand Roles.verifier (OfVerifier group))
    ReviewRefused refusal -> Review.explainReview settleFixes refusal
    Unjudged event missing -> Requirement.explainUnjudged (eventText event) missing
    Ungroupable live refusal -> Requirement.explainGrouping (regroupFix live) (length live) refusal
    NotAtFan ->
        refused
            "the child's or task's event"
            ("the run is at " <> atText at <> ", no fan-out's state")
            goOn
    NotVoidable n ->
        refused
            ("seq " <> tshow n)
            "no line the run replays has it: none does, it is voided, or it is a void"
            (voidCommand (slot SeqSlot) `commented` "the seq of a line state dump prints")
    StartVoided n ->
        refused
            ("the void of " <> tshow n)
            "it is the run's started line: the log without it has no run"
            (goOn `commented` "the run keeps its started line")
    VoidBreaks n refusal inTheWay@(later :| others) ->
        let broken = explain g strict fuel at refusal
         in refused
                ("the void of " <> tshow n)
                ( "the log without it does not replay: line "
                    <> tshow later
                    <> " refuses, "
                    <> broken.what
                    <> " - "
                    <> broken.why
                )
                ( Text.intercalate
                    " && "
                    (map (voidCommand . tshow) (reverse (n : toList inTheWay)))
                    `commented` if null others
                        then "the later line that needs it first"
                        else "the later lines that need it first, newest first"
                )
    UnknownGap n change open -> Gap.explainUnknownGap n change open
    GapClosed ref source closure -> Gap.explainClosedGap ref source closure
    GapLinked ref root change -> Gap.explainLinkedGap ref root change
    GapPending ref pr -> Gap.explainPendingGap ref pr
    SpanNotOpen (SpanId n) ->
        refused
            ("the end of span " <> tshow n)
            "the span is not open: it never started, ended already, or a restart lost it"
            goOn
    EpicRefused refusal -> Task.explainEpic refusal
    NoActiveInstruction n kind inForce -> Notes.noActiveInstruction n kind inForce
    NoOpenNeed n open -> Ask.explainQuestion open (Ask.NoOpenNeed n)
    UnknownItem run n inForce ->
        choose
            ("item " <> tshow n)
            "the run logged no live note, artifact or instruction in force at this seq: none, or one voided or replaced"
            ( ( sqlLoad
                    ( "select id, 'note' as item, topic as about, tier from notes where run_id = "
                        <> sqlText (runIdText run)
                        <> " union all select id, kind, coalesce(path, url), tier from artifacts where run_id = "
                        <> sqlText (runIdText run)
                        <> " order by id"
                    )
                    `commented` "it lists the run's notes and artifacts, each by its seq and tier"
              )
                :| [ storedLoad (EventRef run seq') `commented` "an instruction in force"
                   | seq' <- inForce
                   ]
            )
    TierRefused n bounds tier -> Notes.tierRefused n bounds tier
    MergeRefused n target why -> Notes.mergeRefused n target why
    RoadmapRefused refusal -> roadmapFailure (Roadmap.editRefused refusal)
    NotChiefsRun ->
        refused
            "the event"
            "only chief's own run logs the autonomous mode and what chief did about a roadmap item"
            goOn
    RevivesMode n mode ->
        refused
            ("the void of " <> tshow n)
            ( "the log without it puts the autonomous mode's line "
                <> tshow mode
                <> " back in force, and only the user's own words turn the mode on"
            )
            goOn
  where
    question = Ask.explainQuestion []
    records = atPlace $ \place ->
        [ recordFix event
        | (event, edge) <- shownEdges g place
        , fuelTakes fuel place.name event
        , event.outcome /= handedBackOutcome
        , byHand strict event.outcome
        , recordable g place event edge
        ]
    -- Past the flow, or where it records nothing, the run's next says what is left.
    atPlace fixesAt = fromMaybe (pure goOn) $ case at of
        At place -> nonEmpty (fixesAt place)
        Out -> Nothing
        Exit -> Nothing
    stateNames = map (stateNameText . placeName) (Set.toList (places g))
    -- A state's own name, or its name in a scope.
    namesState name state = state == name || ("/" <> name) `Text.isSuffixOf` state
    fanState scoped = stateNameText (qualify scoped.scope (namedState scoped.fan))
    {- One group of every live requirement is a partition within any cap: the
    plan step records it, so a run elsewhere is moved there first. -}
    regroupFix live =
        atStep
            g
            at
            reviewPlanDone
            ( recordPlan
                [ Text.intercalate "," (map Requirement.requirementIdText live) | not (null live)
                ]
            )
            `commented` ( if null live
                            then "no requirement is live: no group; with the switches it had"
                            else "one group of every live requirement; with the switches it had"
                        )
    {- A concern whose text holds findings is raised first, each its own
    line; then every one named decided at the triage, so a run elsewhere is
    moved there first: each concern left dropped. -}
    settleFixes undecided =
        NonEmpty.prependList
            [ concernRaiseCommand (concernIdText cid)
                `commented` "when its text holds findings: the file holds them as a reviewer's ## Findings does"
            | cid <- concerns
            ]
            ( pure
                ( atStep
                    g
                    at
                    triageDone
                    ( \event ->
                        Text.unwords
                            ( ["state record", eventText event]
                                <> map decideFlag (toList undecided)
                            )
                    )
                    `commented` ( "each kept with a severity or dropped with a reason, as the triage step's task says"
                                    <> (if null concerns then "" else ", each concern not raised dropped")
                                    <> "; with the --verdict flags it had"
                                )
                )
            )
      where
        concerns = [cid | OnConcern cid <- toList undecided]

{- | The @state brief@ line that prints this part of a role's brief, as a
refusal's @fix:@ names it.
-}
briefCommand :: AgentRole -> BriefPart -> Text
briefCommand agent part =
    "state brief " <> roleText agent <> case part of
        Whole task -> foldMap ((" --task " <>) . taskIdText) task
        OfSlice slice -> " --slice " <> sliceIdText slice
        OfReviewer one -> " --reviewer " <> slotText one
        OfVerifier group -> " --verifier " <> Verifier.groupText group
        Section name -> " --section " <> stateNameText name

{- | The line that records this outcome of a review run's step, at that
step, scoped as the run stands. A run one legal edge away, as a triage is
from its plan (@triage.regroup@), takes that edge first. It never moves
the run by @state override@: where no edge leads to the step, as from the
hand-back to the triage, the line alone is printed and is refused there.
-}
atStep :: OpenGraph -> Node -> EventName -> (EventName -> Text) -> Text
atStep g at done line = Text.intercalate " && " (maybeToList route <> [line event])
  where
    event = qualifiedAt at done
    route = case at of
        At place
            | not (atStepOf done at) ->
                listToMaybe
                    [recordFix e | (e, edge) <- outOf place g.edges, atStepOf done edge.to]
        At _ -> Nothing
        Out -> Nothing
        Exit -> Nothing

-- | The outcome as recorded in the scope the run stands in.
qualifiedAt :: Node -> EventName -> EventName
qualifiedAt at done = case at of
    At place -> qualifyEvent place.scope done
    Out -> done
    Exit -> done

-- | The @--decide@ flag of one finding or concern, its decision a slot: a concern's is a drop.
decideFlag :: Undecided -> Text
decideFlag = \case
    OnFinding fid -> "--decide " <> findingIdText fid <> "=" <> slot DecisionSlot
    OnConcern cid -> concernDropFlag (concernIdText cid) (slot DropReasonSlot)

-- | The record of this plan step's outcome at a tier, then its requirement groups.
recordPlan :: [Text] -> EventName -> Text
recordPlan groups event =
    Text.unwords (["state record", eventText event, slot TierSlot] <> groups)

{- | The code of a refusal, by its constructor (#552's Appendix B, Signals).
A wrapper gives its inner refusal's code; a void that breaks the log is
@void_breaks@ whatever it breaks. No arm is @_@: a new constructor needs its
own code before it builds.
-}
refusalCode :: CommandRefusal -> RefusalCode
refusalCode =
    RefusalCode . \case
        StepRefused step -> case step of
            Steps.ByFold refusal -> case refusal of
                NotStarted -> "not_started"
                StartedTwice -> "started_twice"
                OtherRun {} -> "other_run"
                Barred _ inner -> case inner of
                    AfterStop {} -> "after_stop"
                    NotStopped -> "not_stopped"
                    AfterFinish -> "after_finish"
                NoEdge {} -> "no_edge"
                NotSkippable {} -> "not_skippable"
                OutOfBudget {} -> "out_of_budget"
                StillOpen {} -> "still_open"
                NothingToExtend -> "nothing_to_extend"
                NoSingleState {} -> "no_single_state"
                NothingToReplan {} -> "nothing_to_replan"
                SliceHeld {} -> "held_by_replan"
                TaskHeld {} -> "held_by_replan"
                AskedTwice {} -> "asked_twice"
                NotPending {} -> "not_pending"
                AlreadyForwarded {} -> "already_forwarded"
                NotForwarded {} -> "not_forwarded"
                IsParked {} -> "is_parked"
                AnsweredOtherwise {} -> "answered_otherwise"
                NotAllowed inner -> case inner of
                    Ask.MayNotRule {} -> "may_not_rule"
                    Ask.MustAnswer {} -> "must_answer"
                    Ask.NeverAskedOf {} -> "never_asked_of"
                    Ask.NoBasis {} -> "no_basis"
                    Ask.ConfirmedRules {} -> "confirmed_rules"
                NotAbove {} -> "not_above"
                UnknownBasis {} -> "unknown_basis"
                FanRefused inner -> case inner of
                    Task.WorkRefused work -> childCode Task.kind.noun work
                    Task.Unmerged {} -> "unmerged"
                    Task.NotARound {} -> "not_a_round"
                    Task.NotItsRound {} -> "not_its_round"
                    Task.TaskMerged {} -> "task_merged"
                    Task.NoTaskAdded -> "no_task_added"
                    Task.Taken {} -> "task_id_taken"
                SliceRefused inner -> spanCode Slice.sliceKind.noun inner
                NoSlice -> "no_slice"
                RequirementRefused inner -> case inner of
                    Requirement.Unknown {} -> "unknown_requirement"
                    Requirement.Dropped {} -> "requirement_dropped"
                    Requirement.Taken {} -> "requirement_id_taken"
                ReviewerRefused inner -> case inner of
                    Reviewer.KeptLocked {} -> "reviewer_locked"
                    Reviewer.SpanRefused spanned -> spanCode Reviewer.kind.noun spanned
                VerifierUnbriefed {} -> "verifier_unbriefed"
                ReviewRefused inner -> case inner of
                    Log.UnknownFinding {} -> "unknown_finding"
                    Log.FindingTaken {} -> "finding_id_taken"
                    Log.ShardTaken {} -> "shard_id_taken"
                    Log.UnknownShard {} -> "unknown_shard"
                    Log.MixedShards -> "mixed_shards"
                    Log.ShardReviewed {} -> "shard_reviewed"
                    Log.Unassigned {} -> "unassigned_files"
                    Log.Unmatched {} -> "unmatched_paths"
                    Log.SeamsMissing {} -> "seams_missing"
                    Log.SeamsTests {} -> "seams_tests"
                    Log.ShardTooLarge {} -> "shard_too_large"
                    Log.PortsMissing {} -> "ports_missing"
                    Log.NothingToDefer {} -> "nothing_to_defer"
                    Log.DeferredTwice {} -> "deferred_twice"
                    Log.GatheredTwice {} -> "gathered_twice"
                    Log.GatherIncomplete {} -> "gather_incomplete"
                    Log.NotThisRound {} -> "not_this_round"
                    Log.NotNew {} -> "not_new"
                    Log.Unsettled {} -> "findings_unsettled"
                    Log.UnknownConcern {} -> "unknown_concern"
                    Log.ConcernSettled {} -> "concern_settled"
                    Log.UnknownCause {} -> "unknown_cause"
                Unjudged {} -> "requirement_unjudged"
                Ungroupable _ inner -> case inner of
                    Requirement.NotLive {} -> "grouped_not_live"
                    Requirement.Overlapping {} -> "groups_overlap"
                    Requirement.Ungrouped {} -> "requirement_ungrouped"
                    Requirement.TooManyGroups {} -> "too_many_groups"
                NotAtFan -> "not_at_fan"
                NotVoidable {} -> "not_voidable"
                StartVoided {} -> "void_breaks"
                VoidBreaks {} -> "void_breaks"
                UnknownGap {} -> "unknown_gap"
                GapClosed {} -> "gap_closed"
                GapLinked {} -> "gap_linked"
                GapPending {} -> "gap_pending"
                SpanNotOpen {} -> "span_not_open"
                EpicRefused inner -> case inner of
                    Epic.EpicExists {} -> "epic_exists"
                    Epic.EpicNotOpen {} -> "epic_not_open"
                    Epic.EpicNotReady {} -> "epic_not_ready"
                    Epic.UnknownEpic {} -> "unknown_epic"
                    Epic.EpicUnmerged {} -> "epic_unmerged"
                NoActiveInstruction {} -> "no_active_instruction"
                NoOpenNeed {} -> "no_open_need"
                UnknownItem {} -> "unknown_item"
                TierRefused {} -> "tier_refused"
                MergeRefused {} -> "merge_refused"
                RoadmapRefused inner -> (Roadmap.editRefused inner).code
                NotChiefsRun -> "not_chiefs_run"
                RevivesMode {} -> "revives_mode"
            Steps.ReReviewLeft {} -> "re_review_left"
            Steps.FixSliceRefused inner -> case inner of
                Steps.Unsliced _ grouping -> case grouping of
                    Requirement.NotLive {} -> "fix_problem_unpicked"
                    Requirement.Overlapping {} -> "fix_slices_overlap"
                    Requirement.Ungrouped {} -> "fix_problem_unsliced"
                    Requirement.TooManyGroups {} -> "too_many_fix_slices"
                Steps.FixSlicesLive {} -> "fix_slice_live"
            Steps.SliceJobFixed {} -> "slice_job_fixed"
            Steps.NoRequirement -> "no_requirement"
            Steps.ConfirmUnanswered {} -> "confirm_unanswered"
            Steps.EndsInTriage {} -> "ends_in_triage"
            Steps.ReviewersPastCap {} -> "reviewers_past_cap"
            Steps.UnownedCauses {} -> "unowned_causes"
            Steps.ShardOutsidePlan -> "shard_outside_plan"
            Steps.OwnerOutsidePlan -> "owner_outside_plan"
            Steps.UnreadyResearch {} -> "unready_research"
            Steps.ResearchSpent {} -> "research_spent"
            Steps.TriageRefused inner -> case inner of
                Log.NoLiveRequirement {} -> "no_live_requirement"
                Log.DuplicateNotKept {} -> "duplicate_not_kept"
                Log.NotInDiff {} -> "not_in_diff"
                Log.NoFileAtHead {} -> "no_file_at_head"
                Log.PastFileEnd {} -> "past_file_end"
        FileUnreadable {} -> "file_unreadable"
        UnknownEvent {} -> "unknown_event"
        OutsideRunTree {} -> "outside_run_tree"
        SqlRefused inner -> case inner of
            SqlNotReadOnly -> "sql_not_read_only"
            SqlNotOneStatement -> "sql_not_one_statement"
            SqlError {} -> "sql_error"
            SqlUnknownName {} -> "sql_unknown_name"
        StrictHatch {} -> "strict_hatch"
        RoadmapInputRefused inner -> (Roadmap.inputRefused inner).code
        RoadmapEditRefused inner -> (Roadmap.notMade inner).code
        RoadmapTakeRefused from inner -> (Roadmap.takeRefused from inner).code
        LinkRefused _ _ inner -> case inner of
            GapCluster.UnknownRoot -> "unknown_root"
            GapCluster.ClosedRoot {} -> "root_closed"
            GapCluster.Cycle -> "link_cycle"

{- | The code of a work graph's refusal: an edit of the plan's names the
kind (@task_cycle@, @slice_cycle@), a worker's is alike for every kind.
-}
graphCode :: Text -> Work.Refusal i -> Text
graphCode noun = \case
    Work.Unknown {} -> "unknown_" <> noun
    Work.Exists {} -> noun <> "_exists"
    Work.Cycle {} -> noun <> "_cycle"
    Work.Dropped {} -> noun <> "_dropped"
    Work.Needed {} -> noun <> "_needed"

-- | The code of a child-run kind's refusal, as 'graphCode' names its plan's.
childCode :: Text -> Work.ChildRefusal i -> Text
childCode noun = \case
    Work.ChildGraph graph -> graphCode noun graph
    Work.StillRunning {} -> "still_running"
    Work.SpawnedTwice {} -> "spawned_twice"
    Work.UnknownChild {} -> "unknown_child"
    Work.ChildOver {} -> "child_over"
    Work.AtWork {} -> "at_work"
    Work.ChildAtWork {} -> "at_work"
    Work.NotTasked {} -> "untasked_child"
    Work.StopUntriaged {} -> "stop_untriaged"
    Work.AwaitsUser {} -> "awaits_user"
    Work.Busy {} -> "busy"

-- | The code of a span kind's refusal, as 'graphCode' names its plan's.
spanCode :: Text -> Work.SpanRefusal i -> Text
spanCode noun = \case
    Work.SpanGraph graph -> graphCode noun graph
    Work.Unsettled {} -> "unsettled"
    Work.Full {} -> "plan_full"
    Work.Unstopped {} -> "unstopped"
    Work.NotLive {} -> "not_live"
    Work.VersionDone {} -> "version_done"
    Work.OutOfRetries {} -> "out_of_retries"
    Work.OutOfSuccessors {} -> "out_of_successors"
    Work.OutOfAttempts {} -> "out_of_attempts"
    Work.NeverSent {} -> "never_sent"
    Work.EndedAlready {} -> "ended_already"

-- | Where the run is, by its state's name.
atText :: Node -> Text
atText = \case
    At place -> stateNameText (placeName place)
    Out -> "the end"
    Exit -> "the end"

{- | An event the grammar lacks, at a run: refused with the events the run's
Fuel takes where it is, an @extend@ too where a budget here grants one. A
hand-back is listed even with no child open: the name is what the reader lacks.
At a fork of child runs nothing is recorded: the fix is the child's brief.
-}
unknownEvent :: OpenGraph -> RunState -> Text -> Failure
unknownEvent g state name = case Fold.forkingFlow g state.at of
    Just flow ->
        let spawn = spawnChildOption (runFlowName state.start.flow) flow
         in Failure
                BadInput
                ("no event " <> name)
                ( "at "
                    <> atText state.at
                    <> ", run "
                    <> spawn.command
                    <> " - "
                    <> spawn.means
                )
                (pure spawn.command)
    Nothing ->
        Failure
            BadInput
            ("no event " <> name)
            ("at " <> atText state.at <> " the run takes " <> listed (map fst events))
            (pure (closest name events))
  where
    events =
        edgeEvents
            <> [(extend.name, extendOption.command) | not (null (Fold.extendable g state))]
    edgeEvents = case state.at of
        At place ->
            [ (eventText event, commandOf event)
            | (event, edge) <- shownEdges g place
            , fuelTakes (State.fuelOf state) place.name event
            , recordable g place event edge
            , byHand (strictness state.start) event.outcome
            ]
        Out -> []
        Exit -> []
    -- A hand-back is piped in, never recorded by name.
    commandOf event
        | event.outcome == handedBackOutcome = "state handback <role>"
        | otherwise = recordCommand event
    listed = \case
        [] -> "none"
        names -> Text.intercalate ", " names

{- | An edge a command records: not the one a state goes on by with no
event ('unrecorded'), such as an await's done once every child handed back,
nor one the kernel alone records ('leadRecords').
-}
recordable :: OpenGraph -> Place -> EventName -> Edge Node -> Bool
recordable g place event edge =
    leadRecords place.name event && Just edge /= unrecorded g place

-- | An event the grammar lacks, with no run to say where it is: every event, and the help.
anyEvent :: Text -> Failure
anyEvent name =
    Failure
        BadInput
        ("no event " <> name)
        ("the events are " <> Text.intercalate ", " (map (.name) recordables))
        (pure "state help")

{- | The command of the one event of the step the name starts with, as
@gather.bogus@ names @gather.enough@; else of the only event; else @state next@.
-}
closest :: Text -> [(Text, Text)] -> Text
closest name events = case (sameStep, events) of
    ([(_, command)], _) -> command
    (_, [(_, command)]) -> command
    _ -> "state next"
  where
    sameStep = case Text.breakOn "." name of
        (_, "") -> []
        (step, _) -> [e | e@(event, _) <- events, (step <> ".") `Text.isPrefixOf` event]

{- | The task's latest child, whose stop awaits triage, while a retry is
left ('Work.retryLeft'): what @state retry@ triages and retries. A reopen
also takes it once the lead triaged its stop (@state ask --from@), as the
fold's 'Work.resumed' does: @state record resumed@ on it names the reopen.
-}
retryOf ::
    Retrying -> RunState -> TaskId -> Either Failure (Task, Child, Stop StopReason)
retryOf retrying state task = case ( Task.lookupTask fan task
                                   , lookup
                                        (Tasked task)
                                        [ (Task.childTaskId child, stopped)
                                        | stopped@(child, _) <- retryable Task.kind fan
                                        ]
                                   ) of
    (Nothing, _) -> Left (noRetry "the breakdown has no such task" "state show")
    (Just _, Nothing) -> Left (noRetry "no stopped child of it awaits triage" "state next")
    (Just _, Just (child, _))
        | not (Work.retryLeft Task.kind (State.fuelOf state) fan task) ->
            Left
                ( noRetry
                    ( tshow (Work.tries Task.kind fan task)
                        <> " tries (children and reopens), "
                        <> retriesSpent (atFuel (State.fuelOf state) Task.kind.runsAs.retries)
                    )
                    -- A Stuck question with its retry spent is the user's ('Ask.OneRetry'): forwarded, never ruled here.
                    ( "state ask --kind Stuck --from "
                        <> runIdText child.run
                        <> " <question>, then state forward <qid>, then once it is answered state record spawning "
                        <> taskIdText task
                        <> " | state record task "
                        <> taskIdText task
                        <> " parked <why>"
                    )
                )
    (Just found, Just (child, stop)) -> Right (found, child, stop)
  where
    fan = Fold.taskFan state task
    retryable = case retrying of
        Afresh -> Work.untriaged
        Reopen -> Work.stoppedChildren
    noRetry why fix = Failure BadInput ("task " <> taskIdText task) why (pure fix)
    retriesSpent :: Natural -> Text
    retriesSpent = \case
        0 -> "it gets no retry"
        1 -> "its one retry is spent"
        n -> "its " <> tshow n <> " retries are spent"

{- | The task and its latest child, when that child was reopened and has not
handed back since: a reopen run again finds its goal holds, whether or not
the lead recorded the child resumed since.
-}
reopenedAlready :: RunState -> TaskId -> Maybe (Task, RunId)
reopenedAlready state task = do
    found <- Task.lookupTask fan task
    latest <- Work.latestChildOf Task.kind fan task
    guard (Work.reopened latest)
    pure (found, latest.child.run)
  where
    fan = Fold.taskFan state task

{- | A question its asker has not open already, and the run has no answer
to: the same one again would wait twice on one answer, or again on one
given. An answer has no asker, so its text alone matches. Checked when
asked, never in the fold, so a log that repeated one still replays.
-}
notOpenYet :: RunState -> Asker -> OneLine -> Either Failure ()
notOpenYet state from text = case ( [ p.asking.question.qid
                                    | p <- state.pending
                                    , p.asking.from == from
                                    , p.asking.question.text == text
                                    ]
                                  , [answer | answer <- state.answers, answer.about.text == text]
                                  ) of
    (qid : _, _) -> Left (waiting ("it is open already as " <> qidText qid))
    ([], answer : _) ->
        Left
            ( waiting
                ( "it is answered already as "
                    <> qidText answer.about.qid
                    <> ": "
                    <> Ask.replyText answer.about.kind answer.given
                )
            )
    ([], []) -> Right ()
  where
    waiting why = Failure BadInput "the question" why (pure "state next")

{- | A question to answer: one open, or one answered already, whose answer
again the fold judges (the same one is no news).
-}
answeredQid :: RunState -> Text -> Either Failure QId
answeredQid state raw = case parseQId raw of
    Just qid | Just _ <- State.heldAnswer state qid -> Right qid
    _ -> openQid state raw

{- | A question the run has open, by the id typed: a malformed one or one
not open is refused with the open ones listed.
-}
openQid :: RunState -> Text -> Either Failure QId
openQid state raw = case parseQId raw of
    Just qid | qid `elem` open -> Right qid
    _ -> Left (Failure BadInput ("question " <> raw) why (pure "state pending"))
  where
    open = [p.asking.question.qid | p <- state.pending]
    why = case open of
        [] -> "no question is open"
        _ -> "it is not open; open: " <> Text.unwords (map qidText open)
