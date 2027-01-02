-- | The events each run command plans, and those @state record@ writes.
module App.Shell.PlanOf (
    planOf,
    retryPlan,
    recordedEvent,
    heldFor,
    untaken,
    repaired,
) where

import App.Command (
    Command (..),
    CommandRefusal (..),
    RunCommand (..),
    answeredQid,
    briefCommand,
    reopenedAlready,
    retryOf,
    unknownEvent,
 )
import App.Next qualified as Advice
import App.Record (Recording (..))
import App.Resume (planLogged)
import App.Shell.Commit (
    Loaded (..),
    LockedRun (..),
    Output (..),
    Plan (..),
    Stamp (..),
    Unplanned (..),
    Written (..),
    askedLine,
    explainIn,
    keptLines,
    nextAsk,
    nextLine,
    nextSeq,
    printed,
    recorded,
    recordedLines,
    strictHatch,
    unlogged,
 )
import App.Shell.Plans (
    answerPlan,
    askFromPlan,
    askOwnPlan,
    decisionsOf,
    filedRef,
    forwardPlan,
    parentsEdit,
    parkPlan,
    raisedFrom,
    recordedAlready,
    requirementsEdited,
    rulePlan,
    stopPlan,
    triageOf,
 )
import App.Shell.Reads (
    Answerer (..),
    CommandReads (..),
    ParentReview (..),
    judgedPicks,
    linesAtHead,
    namedFile,
    requirementsFile,
    reviewRequirements,
 )
import App.Shell.Replay (worktreeOf)
import App.Show (
    BriefRefusal (..),
    briefPart,
    pendingLines,
    rejoinBrief,
    showRun,
    taskBrief,
 )
import Control.Monad qualified as Monad
import Data.Bifunctor qualified as Bifunctor
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList, traverse_)
import Data.List (genericLength)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Graph (OpenGraph (..))
import Engine.Graph.Stored.AgentRole (AgentRole (..), roleText)
import Engine.Graph.Stored.StateName (stateNameText)
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Child (Child (..))
import Engine.Run.Stored.Child qualified as Event (Said (..), StopCause (..))
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Engine.Run.Stored.Weight qualified as Ask (Weight (Routine))
import Facts.Gaps.Api (GapDraft (..), GapEvent (..), Scored (..), similarLines)
import Facts.Gaps.Api qualified as Gap
import Facts.Gaps.Api qualified as GapSimilar
import Facts.Notes.Api (NoteEvent (..))
import Facts.Planning.Api (PlanningEvent (..))
import Facts.Questions.Api (
    Asker (..),
    Asking (..),
    Proposal (..),
    Question (..),
    QuestionEvent (..),
 )
import Facts.Questions.Api qualified as Ask
import Facts.Requirements.Api (RequirementEvent (..), Requirements)
import Facts.Requirements.Api qualified as Requirement
import Facts.Review.Api qualified as Adr
import Facts.Review.Api qualified as Verifier
import Facts.Workgraph.Api (
    EpicMove (..),
    Retrying (..),
    WorkgraphEvent (..),
    epicRow,
 )
import Facts.Workgraph.Api qualified as Event (WorkgraphEvent (..))
import Facts.Workgraph.Api qualified as Slice
import Facts.Workgraph.Api qualified as Task
import Numeric.Natural (Natural)
import Processes.Handbacks.Api qualified as Handback
import Processes.Handover.Api qualified as Relay
import Processes.Hooks.Api qualified as Hook
import Processes.Steps.Api qualified as Steps
import Run.Claim (Claim (..), latestClaim)
import Run.Commands (relayForm, resumeInit)
import Run.Event (Envelope (..), Event (..), placeOf)
import Run.Fold qualified as Fold
import Run.Job (BriefPart (..))
import Run.Role (RoleDef (..))
import Run.Role qualified as Role
import Run.State (Refusal (NothingToReplan), RunState (..), askedAt)
import Run.State qualified as State
import Run.Strictness (Strictness (..), strictness)
import Run.Table (Steps)
import Shared.Artifact (Contents (..), Snapshot (..), register)
import Shared.Console (Exit (..), Failure (..))
import Shared.FixLine (commented)
import Shared.Repaired (Repair (..))
import Shared.Stored.Artifact (AbsPath, Artifact (..), pathText)
import Shared.Stored.Fuel (Area)
import Shared.Stored.Id (
    EventRef (..),
    RunId,
    numberedText,
    runIdText,
    sessionText,
 )
import Shared.Stored.Id qualified as Event (TaskRef (..))
import Shared.Stored.Problem (Problem (Row, Unmet))
import Shared.Stored.QId (QId (..), qidText)
import Shared.Stored.RequirementId qualified as Requirement (requirementIdText)
import Shared.Stored.StepArtifact (
    Base (OnEpic),
    EpicName,
    Label (..),
    Picks (..),
    Sha,
    Task (..),
    TaskId,
    epicNameText,
    judgementText,
    runFlowName,
    shaText,
    taskIdText,
 )
import Shared.Stored.Text (OneLine)
import Shared.Stored.Text qualified as Ask (flattened)
import Shared.Stored.Tier (Tier (..))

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
a line per event it wrote; a decision, its line with its weight, then the
same; a gap, its line, then each open gap it may repeat ('similar') with the
link that names it its root; any other, a line per event it wrote. Then the
command to run next.
-}
recordedAs ::
    RunState -> (GapDraft -> [Scored]) -> Recording -> [Written] -> Output
recordedAs after alike recording written = case recording of
    HeadOf task sha ->
        printed
            ("task " <> taskIdText task <> " head " <> shaText sha <> "\n" <> nextLine)
    Plain event ->
        requirementsEdited after written
            <> decisionsLogged written
            <> factHeld event written
            <> recorded written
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

{- | Each decision these lines log, with its weight: a mistyped @--important@
became part of the words, and shows here.
-}
decisionsLogged :: [Written] -> Output
decisionsLogged written =
    printed $
        Text.unlines
            [ Hook.observationLine decision
            | w <- written
            , Observed decision@(Hook.DecisionMade _) <- [w.envelope.event]
            ]

-- | That the run holds this fact's words already, so nothing was written.
factHeld :: Event -> [Written] -> Output
factHeld event written =
    printed
        ( foldMap
            (const "fact saved already: nothing written\n")
            [() | null written, OfNote FactLogged {} <- [event]]
        )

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
            uncurry (Steps.triageRefused reviewed (linesAtHead reads'.wordsRead) state)
                =<< triageOf recording ->
            Left (Refusing (StepRefused refusal))
        | Just failure <- parentsEdit reads'.reviewing recording -> Left (Told failure)
        | Just refusal <-
            Steps.outsidePlanStep reads'.absent state =<< plainEvent recording ->
            Left (Refusing (StepRefused refusal))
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
    -- Checked as it is typed, never on replay: a plan voided later leaves the log whole.
    Replan words'
        | planLogged (keptLines run) ->
            Right (Plan [OfPlanning (PlanChanged words')] (const recorded))
        | otherwise ->
            Left (Refusing (StepRefused (Steps.ByFold (NothingToReplan words'))))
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
recordPlan reads' (LockedRun stamp run) recording = do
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
    unlogged (heldInHandover strict (Relay.modeOf stamp.session kept) event)
    plants <-
        Bifunctor.first (Refusing . StepRefused) $
            Steps.checked g strict kept ((.requirements) <$> reads'.reviewing) state n event
    let verifying = Fold.verifiersBy state n (foldMap fst (triageOf recording)) event
    {- The file registered or the brief's repair first, then the reviewers
    the outcome plants, then the outcome that names the file: the
    reviewers' await it leads to finds them, or it would pass at once. Only
    @review_plan.done@ plants, and its event reads no seq, so @n@ stays the
    file's next. A review's research loop's notes log its researchers'
    hand-backs as a source first, so the gather's end finds it. A triage
    logs each decision first, so the outcome finds every finding decided. A
    pr-review's triage plants its verifier groups next, before it, and
    the kernel's verify_plan.done follows it, so the verifiers' await
    finds the groups.
    -}
    Right
        ( Plan
            ( readFirst
                <> foldMap (.events) plants
                <> Fold.gatheredBy state.review.sources kept n event
                <> decisionsOf recording
                <> foldMap fst verifying
                <> [event]
                <> foldMap (pure . snd) verifying
            )
            (\after written -> printed told <> recordedAs after alike recording written)
        )
  where
    g = run.g
    state = run.state
    strict = strictness state.start
    kept = keptLines run
    (readFirst, told) = inputRead recording (namedFile reads'.wordsRead)
    -- The event's seq: the next, after what its input logs.
    n = nextSeq run + genericLength readFirst
    alike :: GapDraft -> [Scored]
    alike draft =
        GapSimilar.similar
            draft.text
            draft.source
            (snd (placeOf state.start kept))
            reads'.roots

-- | A line per note written under the topic, then the command to run next.
notedAs :: RunId -> Text -> [Written] -> Output
notedAs run topic written = printed (foldMap noted written <> nextLine)
  where
    noted w = "note " <> numberedText run w.envelope.seq <> " " <> topic <> "\n"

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

-- | The event a recording holds as typed, if it is one.
plainEvent :: Recording -> Maybe Event
plainEvent = \case
    Plain event -> Just event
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

{- | What a recording's input logs before the recording's own event, and the
line it prints. The file it names, read before the lock, is registered as an
artifact when it can be, and refuses nothing: the line names one it may not
read. A slice's brief that needed a repair logs it, and the line says what it
was read as.
-}
inputRead :: Recording -> Maybe (AbsPath, Contents) -> ([Event], Text)
inputRead recording file = case recording of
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
    AddsSlice _ _ repair _ -> foldMap joined repair
    ChangesSlice _ _ _ repair _ -> foldMap joined repair
    MovesSlice _ _ -> ([], "")
    AddsRequirement _ -> ([], "")
    Judging _ _ -> ([], "")
    JoinsFix _ -> ([], "")
    Triaging {} -> ([], "")
    Picking {} -> ([], "")
  where
    -- Not 'Shared.Repaired.repairLine': it prints the brief as typed, line breaks and all.
    joined repair =
        ([repaired repair], "read " <> repair.flag <> " as " <> repair.form <> "\n")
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

-- | The repair of a typed value, as the run logs it.
repaired :: Repair -> Event
repaired repair =
    Observed . Hook.InputRepaired $
        Hook.InputRepair (Hook.FlagName repair.flag) repair.given repair.form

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
    -- Never met: the shell appends a need's done in the need's own run first ('App.Shell.Links.closeNeed').
    NeedDone ref note -> Right (OfQuestion (UserNeededDone ref.seq note))
    MovesTask task moved ->
        onTask task (OfWorkgraph . (`TaskMoved` moved))
    AddsSlice rows rids _ slice -> OfWorkgraph . SliceAdded . slice <$> fixes rows rids
    ChangesSlice slice rows rids _ edit ->
        (\typed found -> OfWorkgraph (SliceChanged (edit typed found)))
            <$> fixes rows rids
            <*> refusedAs
                ( Bifunctor.first
                    (State.SliceRefused . Work.SpanGraph)
                    (Work.known Slice.sliceKind slice state.slices)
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
    Replan _ -> untaken stamp run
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
