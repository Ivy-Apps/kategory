{- | The read-only views of a run: @state show@, @state pending@ and @state
brief@; and the texts that need no run: a role's brief and how work begins.
-}
module App.Show (
    showRun,
    reviewerLines,
    labelled,
    section,
    pendingLines,
    answerLine,
    proofSourceText,
    replacedNote,
    LaterWords (..),
    laterWords,
    quoted,
    aboutText,
    gapHeadline,
    BriefRefusal (..),
    briefPart,
    brief,
    briefSection,
    taskBrief,
    Holding (..),
    WorkerBegin (..),
    workerBegin,
    rejoinBrief,
    beginText,
    beginExpected,
    forkedFlowOf,
    minutesSince,
    stallLine,
    limitLine,
    epicRow,
) where

import App.Command (briefCommand, noteLines)
import App.Next (
    Expected (RunsState),
    factLines,
    missedShown,
    missedStepHook,
    nothingRead,
    requirementsPath,
    taskLine,
 )
import App.Render qualified as Render
import Control.Applicative ((<|>))
import Control.Monad (mfilter)
import Data.Aeson (Value (String))
import Data.Bifunctor qualified as Bifunctor
import Data.Bool (bool)
import Data.Char (isControl, ord)
import Data.Foldable (find, fold, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, diffUTCTime)
import Engine.Graph.Flow (AgentRole (..), Runner (..), qualifyEvent, roleText)
import Engine.Graph.Graph (Edge (..), Node (..), OpenGraph (..), Place (..))
import Engine.Graph.Step (
    EventName (..),
    SomeStep (..),
    StateName,
    eventText,
    handedBackOutcome,
    spawnedOutcome,
    stateNameText,
    stepName,
 )
import Engine.Plan.Work (Breakdown (..), ChildRun (child), Work (..), asWork)
import Engine.Plan.Work qualified as Work
import Engine.Run.Codec (stopText)
import Engine.Run.Stored.Child (Child (run))
import Engine.Run.Stored.Event (Start (..))
import Engine.Run.Stored.Principal (
    ChildTask (..),
    Link (..),
    Parent (..),
    Principal (ByRole),
 )
import Facts.Gaps.Data.Stored.Gap (
    Closure (..),
    Evidence (..),
    Gap (..),
    GapStatus (Closed, FixProposed, Open),
    Tracked (..),
    gapAreaText,
    gapKindText,
    gapSourceText,
    gapTextText,
    severityText,
 )
import Facts.Gaps.Data.Stored.Gap qualified as Gap
import Facts.Notes.Data.Stored.Instruction (About (..), Instruction (..))
import Facts.Questions.Data.Derived.Pending (Pending (..), Waits (..))
import Facts.Questions.Data.Stored.Asking (Asker (..), Asking (..))
import Facts.Questions.Data.Stored.Decider (
    Decider (..),
    Proof (..),
    ProofSource (..),
 )
import Facts.Questions.Data.Stored.Question (
    Question (..),
    byWeight,
    kindName,
    otherNote,
    replyText,
    replyWords,
    rulingLine,
 )
import Facts.Review.Data.Stored.BodyKind (Reader (Verifier))
import Facts.Review.Data.Stored.Finding (
    Decision (..),
    Finding (..),
    findingIdText,
    locationPath,
    locationText,
 )
import Facts.Review.Data.Stored.Finding qualified as Finding
import Facts.Review.Data.Stored.Reviewer (ReviewerId (..), originText)
import Facts.Review.Data.Stored.Slot (Placed (..), Slot (..), slotText)
import Facts.Review.Data.Stored.Source qualified as Log (Diff (..))
import Facts.Review.Data.Stored.Verification (VerifierGroup)
import Facts.Review.Logic.Evolve qualified as Reviewer
import Facts.Review.Logic.Fence (fenced)
import Facts.Review.Logic.Log qualified as Log
import Facts.Review.Logic.Seed (Tiered (..))
import Facts.Review.Logic.Verification (quoteText)
import Facts.Review.Logic.Verifiers qualified as Verifier
import Facts.Review.View.Packet (packet, readerSources, verifierText)
import Facts.Workgraph.Data.Stored.Slice (Slice (..), SliceJob (..))
import Facts.Workgraph.Data.Stored.Step.Fan qualified as Fan
import Facts.Workgraph.Logic.Epic (
    Epic,
    epicBranch,
    epicPr,
    epicRepo,
    stageName,
 )
import Facts.Workgraph.Logic.Slice qualified as Slice
import Facts.Workgraph.Logic.Task (TaskWork)
import Facts.Workgraph.Logic.Task qualified as Task
import Numeric (showHex)
import Numeric.Natural (Natural)
import Processes.Chief.Logic.RelayedAnswer (
    Decided (..),
    askerBelow,
    askingOf,
    newestDecided,
    replacedBefore,
 )
import Processes.Handbacks.Logic.Handback qualified as Handback
import Processes.Handover.Data.Stored.SelfResume (selfResumeLine)
import Processes.Handover.Logic.Relay (engineerDir)
import Processes.Hooks.Data.Stored.Observation (
    Observation (WakeArmed),
    observationLine,
 )
import Processes.Hooks.Logic.Hook (
    Begin (..),
    HookName (HandbackHook, SpawnHook),
    hookName,
    opensChild,
 )
import Run.Catalog (AnyStep (..))
import Run.Commands (resumeInit)
import Run.Event (Envelope (..), Event (Observed, SelfResumed), labelsOf)
import Run.Fold (Holder (..), taskHolder)
import Run.Fold qualified as Fold
import Run.Job (BriefPart (..), Found (..), Job (..))
import Run.Job qualified as Job
import Run.Role (leads, ledBy, runnerRole)
import Run.Stall (Stall (..), Subject (..))
import Run.State (Answer (..), RunState (..), askedAt, fanAt, fanIn)
import Run.State qualified as State
import Run.Strictness (Strictness, strictness)
import Run.Table (
    Row (..),
    Steps,
    agentRoles,
    ciFixer,
    familyOf,
    prDescriber,
    prSimplifier,
    prVisualizer,
    refactorer,
    row,
    securityReferences,
    stepsRunBy,
 )
import Shared.Show (jsonText)
import Shared.Stored.Artifact (AbsPath, absPathText, uriText)
import Shared.Stored.FilePath (lineText, pathText)
import Shared.Stored.FlowName (
    FlowName (..),
    LedFlow (Fleet),
    ReviewedFlow (..),
    fixedFuel,
    flowText,
    namedFlowText,
 )
import Shared.Stored.Fuel (fuelLabel)
import Shared.Stored.Id (
    RunId,
    SliceId,
    SpanId,
    eventRefText,
    numberedText,
    runIdText,
 )
import Shared.Stored.Problem (problemText)
import Shared.Stored.QId (QId, qidText)
import Shared.Stored.RunLabel (RunLabel, runLabelText)
import Shared.Stored.StepArtifact (
    Base (..),
    Branch,
    DraftPr (..),
    EpicName,
    Repo (..),
    RunFlow (..),
    Shape (..),
    Task (..),
    TaskId,
    baseText,
    branchText,
    epicNameText,
    nonBlankText,
    pathWord,
    repoText,
    runFlowName,
    shaText,
    shellPathText,
    shortSha,
    taskIdText,
    topicText,
    urlText,
 )
import Shared.Stored.Text (oneLineText, verbatimText)
import Shared.Stored.Words (breaksLine, timeText, tshow)

{- | Where the run is and what it carries: step, mode, rounds, tasks,
the tasks of each breakdown a later one replaced, questions, rulings, the
lines each label is on, gaps, what the harness was observed doing (of a fleet
run's wakes armed, as it arms one per turn, only the newest), the steps
of its self-resumes with their times; and which hook records which of the
flow's events. The lines are the run's whole log: only a voided one tells
what an answer replaced.
-}
showRun :: Steps -> OpenGraph -> RunState -> NonEmpty Envelope -> Text
showRun steps g state logged =
    Text.unlines $
        [ "run: "
            <> runIdText state.run
            <> " ("
            <> flowText (runFlowName state.start.flow)
            <> ")"
        ]
            <> concat [linkLine parent.link | ByRole parent _ _ <- [state.start.principal]]
            <> ["step: " <> stateNameText (askedAt state)]
            <> factLines g nothingRead state
            <> foldMap replacedLines state.fans
            <> [ "stopped: " <> stopText stop
               | Just stop <- [state.stopped]
               ]
            <> concat
                [ noteLines note
                | Just note <- [state.refused]
                ]
            <> section "reviewers:" (reviewerLines state)
            <> section "pending:" (pendingLines state)
            <> section "rulings:" (foldMap ruled (byWeight state.rulings))
            <> section "answered:" (foldMap answered state.answers <> map snd later.alone)
            <> section
                "labels:"
                [ runLabelText label
                    <> ": "
                    <> Text.intercalate ", " (map (numberedText state.run) (toList seqs))
                | (label, seqs) <- Map.toList (labelled kept)
                ]
            <> section "gaps:" [gapShown n tracked | (n, tracked) <- state.gaps]
            <> section
                "observed:"
                [ tshow n <> " " <> observationLine seen
                | (n, seen) <- observed
                , n `notElem` staleArmings
                ]
            <> section
                "self-resume:"
                [ tshow e.seq <> " " <> timeText e.ts <> " " <> selfResumeLine step
                | e <- kept
                , SelfResumed step <- [e.event]
                ]
            <> section "hooks:" (hookLines steps g (strictness state.start))
  where
    (kept, _) = Fold.unvoided (toList logged)
    observed = [(e.seq, seen) | e <- kept, Observed seen <- [e.event]]
    staleArmings
        | state.start.flow == Leads Fleet =
            drop 1 (reverse [n | (n, WakeArmed _) <- observed])
        | otherwise = []
    later = laterWords state logged
    ruled ruling = rulingLine ruling : later.under ruling.qid
    answered answer =
        answerLine answer
            : replacedNote state.run logged answer.about.qid
                <> later.under answer.about.qid
    linkLine = \case
        InFan (Tasked task) -> ["task: " <> taskIdText task]
        InFan Untasked -> ["untasked: the parent handed on its request whole"]
        Direct -> []

-- | The tasks of each breakdown a later one replaced.
replacedLines :: TaskWork -> [Text]
replacedLines fan =
    concat
        [ section
            ("breakdown " <> tshow listed.seq <> ", replaced:")
            (map (taskLine old []) (Work.nodesOf Task.kind old))
        | old <- map asWork fan.replaced
        , Just listed <- [old.breakdown]
        ]

-- | Each live reviewer of the run, as 'Reviewer.reviewerLine' tells it: none before one is planted.
reviewerLines :: RunState -> [Text]
reviewerLines state =
    map
        (Reviewer.reviewerLine (State.fuelOf state) state.reviewers)
        (Work.nodesOf Reviewer.kind state.reviewers)

{- | A gap by its seq, typed, with where it was met, who saw it, its
evidence and where its fix stands.
-}
gapShown :: Natural -> Tracked -> Text
gapShown n tracked =
    tshow n
        <> " "
        <> gapHeadline gap
        <> " (area "
        <> gapAreaText gap.area
        <> ", by "
        <> roleText gap.reporter
        <> foldMap (", evidence " <>) (nonEmptyWords (map evidenceText gap.evidence))
        <> "): "
        <> case tracked.status of
            Open -> "open"
            FixProposed pr -> "fix proposed " <> uriText pr
            Closed (Fixed pr) -> "fixed " <> uriText pr
            Closed (WontFix why) -> "won't fix: " <> oneLineText why
            -- View's own 'Linked' takes the bare name.
            Gap.Linked root -> "same as " <> eventRefText root
  where
    gap = tracked.gap
    nonEmptyWords = \case
        [] -> Nothing
        evidence -> Just (Text.unwords evidence)
    evidenceText = \case
        OfEvent ref -> eventRefText ref
        OfUrl uri -> uriText uri

-- | A gap's source, kind, severity and quoted text: how @show@ and @resume@ list it.
gapHeadline :: Gap -> Text
gapHeadline gap =
    Text.unwords
        [ gapSourceText gap.source
        , gapKindText gap.kind
        , severityText gap.severity
        , "\"" <> gapTextText gap.text <> "\""
        ]

-- | The seqs of the lines that carry each label, oldest first: notes, questions and artifacts.
labelled :: [Envelope] -> Map RunLabel (NonEmpty Natural)
labelled logged =
    Map.fromListWith
        (flip (<>))
        [(label, e.seq :| []) | e <- logged, label <- Set.toList (labelsOf e.event)]

-- | A titled section, its items indented under it; none when it has no items.
section :: Text -> [Text] -> [Text]
section title = \case
    [] -> []
    items -> title : map ("  " <>) items

{- | A forwarded question and the answer that came down, and who decided it
when chief relayed it.
-}
answerLine :: Answer -> Text
answerLine answered =
    questionHead answered.about
        <> " - "
        <> case answered.decider of
            InAgentSession -> replyText kind answered.given
            UserSaid words' ->
                relayed ("the user, through chief: " <> quoted (verbatimText words'))
            ByProof proof ->
                relayed
                    ( "chief, on its own: "
                        <> quoted (quoteText proof.quote)
                        <> ", "
                        <> proofSourceText proof
                    )
  where
    kind = answered.about.kind
    relayed who =
        Text.unwords
            ( quoted (replyWords answered.given)
                : map
                    (\note -> "(" <> note <> ")")
                    (maybeToList (otherNote kind answered.given) <> [who])
            )

-- | Where a proof's quote stands: the line of chief's run, or the repo's file at its commit.
proofSourceText :: Proof -> Text
proofSourceText proof = case proof.foundIn of
    InstructedLine n -> instructed n
    PermittedPlan n _ -> instructed n
    RepoFile repo sha path at ->
        repoText repo
            <> "@"
            <> shortSha sha
            <> " "
            <> pathText path
            <> ":"
            <> lineText at
  where
    instructed n = "instructed " <> numberedText proof.chief n

{- | The line under an answer that replaced another one of chief's own: work
may stand on the old one. A question a child run asked had its answer handed
down, so that child is told too. None when nothing was replaced.
-}
replacedNote :: RunId -> NonEmpty Envelope -> QId -> [Text]
replacedNote run logged qid =
    [ "  replaced: chief had answered "
        <> quoted (replyWords old.reply)
        <> ". Check what you did with it"
        <> foldMap
            (\child -> " and tell run " <> runIdText child)
            (askerBelow run logged qid)
    | old <- maybeToList (replacedBefore logged qid)
    ]

{- | The user's words chief logged beside a question, as they came after its
answer or ruling and could not replace it.
-}
data LaterWords = LaterWords
    { under :: QId -> [Text]
    -- ^ The line to print under the question's answer or ruling, if there is one.
    , alone :: [(QId, Text)]
    -- ^ The same for each question with neither, as its task was parked.
    }

laterWords :: RunState -> NonEmpty Envelope -> LaterWords
laterWords state logged =
    LaterWords
        { under = \qid ->
            [ "  the user also said, " <> said one | one <- maybeToList (Map.lookup qid later)
            ]
        , alone =
            [ (qid, asked qid <> " - the user said, " <> said one)
            | (qid, one) <- Map.toList (Map.withoutKeys later closed)
            ]
        }
  where
    -- An answer newer than the words settled them: its line is no instruction.
    later =
        Map.mapMaybe
            (\one -> (one.reply,) <$> Map.lookup one.line state.instructions)
            (newestDecided state logged)
    closed =
        Set.fromList (map (.qid) state.rulings <> map (.about.qid) state.answers)
    said (reply, instruction) =
        "through chief: "
            <> quoted (replyWords reply)
            <> " ("
            <> quoted (verbatimText instruction.text)
            <> ")"
    asked qid =
        maybe
            (qidText qid)
            (questionHead . (.question))
            (askingOf logged qid)

questionHead :: Question -> Text
questionHead question =
    qidText question.qid
        <> " "
        <> kindName question.kind
        <> ": "
        <> oneLineText question.text

{- | Text as a JSON string on one line, so no line break or terminal escape in
it can fake a line. JSON itself leaves some of both as they are.
-}
quoted :: Text -> Text
quoted = Text.concatMap escaped . jsonText . String
  where
    escaped c
        | isControl c || breaksLine c =
            "\\u" <> Text.justifyRight 4 '0' (Text.pack (showHex (ord c) ""))
        | otherwise = Text.singleton c

-- | What the user's words are about: the question, and the reply they gave it.
aboutText :: About -> Text
aboutText about =
    "(the reply to "
        <> qidText about.question
        <> ": "
        <> quoted (replyWords about.reply)
        <> ")"

{- | What the hooks record of the flow's events, so no agent records them
by hand: the spawn and the hand-back of each step a subagent runs as a child
of a choice, the only steps whose spawn a hook sees ('opensChild'), at each
place this flow takes it, named in its scopes. A hook is best effort: the
last line names the commands that record a missed line by hand, but in a
strict run, which records by hook alone ('missedShown').
-}
hookLines :: Steps -> OpenGraph -> Strictness -> [Text]
hookLines steps g strict = case hooked of
    [] -> []
    _ ->
        hooked
            <> missedShown strict (Just (missedStepHook id))
  where
    hooked =
        [ line
        | role <- agentRoles steps
        , AnyStep l (SomeStep s) <- stepsRunBy steps role
        , opensChild l s
        , spawned <-
            Set.toList
                ( Set.fromList
                    [ event
                    | (place, event) <- Map.keys g.edges
                    , place.name == stepName s
                    , event == qualifyEvent place.scope (EventName (stepName s) spawnedOutcome)
                    ]
                )
        , line <-
            [ eventText spawned
                <> ": the "
                <> hookName SpawnHook
                <> " hook, as the lead spawns a "
                <> roleText role
            , eventText spawned {outcome = handedBackOutcome}
                <> ": the "
                <> hookName HandbackHook
                <> " hook, at its hand-back"
            ]
        ]

-- | Whole minutes from then to now: @5m@.
minutesSince :: UTCTime -> UTCTime -> Text
minutesSince now at = tshow (floor (diffUTCTime now at / 60) :: Integer) <> "m"

{- | A stall as @state next@ lists it: what, then how long it logged no
event, never a verdict on it; for the run, what to look at, and the way out
if it is stuck.
-}
stallLine :: UTCTime -> Stall -> Text
stallLine now stall = case stall.subject of
    ThisRun -> quiet "the run" <> " - check its workers; if stuck, state handover"
    Span role spanSeq -> quiet (roleText role <> " span " <> tshow spanSeq)
    Child run -> quiet ("child " <> runIdText run)
  where
    quiet subject = subject <> ": no events for " <> minutesSince now stall.quietSince

-- | The usage limit that stopped the lead's last turn, as @state next@ lists it ("Run.Wake").
limitLine :: UTCTime -> Text
limitLine at =
    "a usage limit stopped the lead at "
        <> timeText at
        <> "; go on with the step below"

-- | One line per open question, oldest first.
pendingLines :: RunState -> [Text]
pendingLines state = map line state.pending
  where
    line p =
        qidText p.asking.question.qid
            <> " "
            <> kindName p.asking.question.kind
            <> " "
            <> waiting p.waits
            <> " from "
            <> askerText p.asking.from
            <> ": "
            <> oneLineText p.asking.question.text
    waiting = \case
        ForTriage -> "to triage"
        ForAnswer -> "forwarded"
        ForLater why -> "parked (" <> oneLineText why <> ")"
    askerText = \case
        Itself -> "this run"
        Subagent (AgentRole role) -> role
        ChildRun run -> runIdText run

{- | Why a brief is not printed: the breakdown lacks the task, the plan
the slice, reviewer or verifier group, the role runs no step so named, or none where the
run is. The last two give the steps the role runs.
-}
data BriefRefusal
    = NoTask TaskId
    | NoGroup VerifierGroup
    | NoNode State.Refusal
    | NoSuchSection StateName [StateName]
    | NoStepHere [StateName]
    deriving stock (Eq, Show)

{- | The part of a role's brief named: the one renderer @state brief@ and
a worker's start share.
-}
briefPart ::
    Steps ->
    OpenGraph ->
    RunState ->
    -- | The worktree the run works at, where a child review run starts.
    AbsPath ->
    AgentRole ->
    BriefPart ->
    Either BriefRefusal Text
briefPart steps g state worktree agent = \case
    Whole task -> brief steps g state worktree agent task
    OfSlice slice -> sliceBrief steps g state agent slice
    OfReviewer slot -> reviewerBrief steps g state agent slot
    OfVerifier group -> verifierBrief steps g state agent group
    Section name -> Bifunctor.first (NoSuchSection name) (briefSection steps agent name)

{- | A role's brief skeleton: its 'stepBrief'; then the rule its hand-back
follows. A role that leads a flow, or runs the children of the run's fork
and leads their flow ('forkedFlowOf': a review-lead at a review fork or the
architect's review), a child run, gets its task's fields and the line that
starts its run under this one, on the task's flow: in the task's worktree
and notes dir when the breakdown names them, or a review run's in the
worktree this run works at. A task the breakdown lacks, or a step runner off
every step it runs, is refused.
-}
brief ::
    Steps ->
    OpenGraph ->
    RunState ->
    -- | The worktree the run works at, where a child review run starts.
    AbsPath ->
    AgentRole ->
    Maybe TaskId ->
    Either BriefRefusal Text
brief steps g state worktree agent task = case (leads agent <|> forkedFlowOf g state.at agent, task, fanAt state.at) of
    (Just flow, Nothing, Just _) -> Right (initLine state flow "<dir>" (Just "<id>"))
    -- At no fan-out the child takes no task: it names --parent alone.
    (Just flow, Nothing, Nothing) -> Right (untaskedBrief state worktree flow)
    (Just _, Just taskId, _) ->
        maybe
            (Left (NoTask taskId))
            (\holder -> Right (taskBrief state (fanIn state.fans holder.fan) holder.held))
            (taskHolder state taskId)
    (Nothing, _, _) ->
        maybe
            (Left (NoStepHere (map fst (runsOf steps agent))))
            Right
            (stepBrief steps g state agent)

{- | A slice worker's brief: the slice and its live version, which its
hand-back names on a @Brief:@ line, its worktree once the lead cut one, a fix
slice's problems, the slice's own brief, then the step's where the run is.
Refused for a slice the plan lacks.
-}
sliceBrief ::
    Steps ->
    OpenGraph ->
    RunState ->
    AgentRole ->
    SliceId ->
    Either BriefRefusal Text
sliceBrief steps g state agent slice = do
    found <-
        Bifunctor.first
            (NoNode . State.SliceRefused . Work.SpanGraph)
            (Work.known Slice.kind slice state.slices)
    pure
        ( Text.unlines
            ( Slice.briefHead slice version
                <> map Work.worktreeLine (maybeToList (Slice.worktreeOf state.slices slice))
                <> fixesLine found.job
                <> [ "Hand back with the line `"
                        <> Slice.briefLine version
                        <> "`: it says which brief you built."
                   , ""
                   , nonBlankText found.brief
                   , ""
                   ]
            )
            <> fold (stepBrief steps g state agent)
        )
  where
    version = Slice.liveVersion state.slices slice
    fixesLine = \case
        Builds -> []
        Fixes problems -> ["Fixes: " <> Text.intercalate ", " (map problemText (toList problems))]

{- | A verifier's brief for a planted group: the @Verifier:@ line its spawn
and hand-back hooks read, where it reads the diff, the security references
(above the findings, so a cut paste keeps them), on a retry why the last
hand-back was rejected, then each finding of the group with no verdict yet. A
finding's id, place and kept severity stay outside the fence; its title, why and fix are a reviewer's words, so they sit in an
@untrusted-data@ fence (OWASP LLM01:2025). So does the whole rejection: it
quotes the verifier's own lines and quotes, which can carry PR text. Then the
gathered sources a verifier reads, fenced as a reviewer's
('Facts.Review.View.Packet.readerSources'): the description when its author is
trusted, and the conversation with its threads on the group's files before
its timeline, our and app bots' comments labelled unverified automated
claims and fitted to its share ('Facts.Review.Logic.Conversation.forVerifier',
'Facts.Review.Logic.Conversation.fitView'). Then the step's brief where the run
is.
Refused for a group the run never planted.
-}
verifierBrief ::
    Steps ->
    OpenGraph ->
    RunState ->
    AgentRole ->
    VerifierGroup ->
    Either BriefRefusal Text
verifierBrief steps g state agent group = do
    found <-
        Bifunctor.first
            (const (NoGroup group))
            (Work.known Verifier.kind group state.verifiers)
    let groupFindings = mapMaybe (`Map.lookup` state.review.found) (toList found.findings)
        -- GitHub's thread path and a finding's are both repo-relative: they match exactly.
        groupPaths = Set.fromList (map (locationPath . (.finding.location)) groupFindings)
    pure
        ( Text.unlines
            ( [Verifier.briefPrefix <> " " <> Verifier.groupText group]
                <> reviewDirLine (Log.diffOf state.review)
                <> ( "For a security finding, read the reference whose \"read when\" matches before you rule on it:"
                        : securityReferences steps
                   )
                <> concat
                    [ "The last hand-back was rejected:"
                        : Text.lines (fenced "rejection" (nonBlankText why))
                    | Just why <- [Verifier.lastRejection group state.verifiers]
                    ]
                <> [ ""
                   , Verifier.briefMarker
                   , -- A verdict line has no Exposure slot: an extra word there fails its parse.
                     "Check the Exposure too: its cap is a ceiling, never a target, so rate by the bar's impact, and never write Exposure in the verdict line."
                   ]
                <> foldMap
                    findingLines
                    ( filter
                        ((`Map.notMember` state.review.verifications) . (.finding.id))
                        groupFindings
                    )
                <> case readerSources Verifier state.run (verifierText groupPaths state.review) of
                    [] -> []
                    gathered -> "" : gathered
            )
            <> fold (stepBrief steps g state agent)
        )

-- | One finding as its verifier reads it: the kernel's facts, then the reviewer's words in a fence.
findingLines :: Log.Logged -> [Text]
findingLines logged =
    [ ""
    , Text.unwords
        [ findingIdText logged.finding.id
        , locationText logged.finding.location
        , Finding.severityText keptSeverity
        ]
    , exposureLine logged.finding.exposure
    ]
        <> proofLine
        <> Text.lines
            ( fenced
                "finding"
                ( Text.unlines
                    [ nonBlankText logged.finding.title
                    , nonBlankText logged.finding.why
                    , "Fix: " <> nonBlankText logged.finding.fix
                    ]
                )
            )
  where
    -- Only kept findings are planted: the raised severity stands for no other call.
    keptSeverity = case logged.triage of
        Log.Triaged (Kept severity _) -> severity
        Log.Triaged (Dropped _) -> logged.finding.severity
        Log.Untriaged -> logged.finding.severity
    -- From the parsed enum, never the reviewer's raw word: it sits outside the fence.
    exposureLine = \case
        Finding.Stated exposure -> "Exposure: " <> Finding.exposureText exposure
        Finding.Unstated -> "Exposure: unstated"
    -- A Potential finding is proven only with the line its assumption holds at, so the verifier must know it is one.
    proofLine =
        [ "Proof: Potential"
        | Log.Triaged (Kept _ category) <- [logged.triage]
        , Just Finding.Potential <- [Finding.categoryConfidence category]
        ]

-- | Where a reviewer or verifier reads the diff, once the review recorded it.
reviewDirLine :: Maybe Log.Diff -> [Text]
reviewDirLine = \case
    Just Log.Diff {base = Just base, headSha = Just head'} ->
        [ "The review directory `$D`: line 1 of what `ctx diff "
            <> branchText base
            <> " "
            <> shaText head'
            <> "` prints."
        ]
    _ -> []

{- | A reviewer's brief for a reviewer of the plan: the @Reviewer:@ line its
spawn and hand-back hooks read, what it reviews, where it reads the diff, in
a pr-review which lines a finding may name, a group's requirements file, the
duties it carries for lanes the plan left out ('Reviewer.duties'), its slot's
packet, then the step's where the run is. Whole without the lead's prompt.
Refused for a reviewer the plan lacks.
-}
reviewerBrief ::
    Steps ->
    OpenGraph ->
    RunState ->
    AgentRole ->
    Slot ->
    Either BriefRefusal Text
reviewerBrief steps g state agent slot = do
    found <-
        Bifunctor.first
            (NoNode . State.ReviewerRefused . Reviewer.SpanRefused . Work.SpanGraph)
            (Work.known Reviewer.kind slot state.reviewers)
    packed <-
        Bifunctor.first
            (NoNode . State.ReviewRefused)
            (packet state.run state.review slot)
    pure
        ( Text.unlines
            ( [ Reviewer.briefPrefix <> " " <> slotText slot
              , "Reviews: " <> originText found.reviewer
              ]
                <> reviewDirLine (Log.diffOf state.review)
                <> onDiffLine state.start.flow
                <> requirementsLine slot.reviewer
                <> map
                    dutyLine
                    ( foldMap
                        (\tiered -> Reviewer.duties tiered.tier origin live slot)
                        state.tiered
                    )
                <> [""]
            )
            <> packed
            <> fold (stepBrief steps g state agent)
        )
  where
    live = Reviewer.liveSlots state.reviewers
    origin = Log.researchOrigin state.review
    requirementsLine = \case
        GroupId _ ->
            [ "The requirements file: " <> Text.pack (requirementsPath state.start.notes)
            ]
        LaneId _ -> []
    -- A pr-review drops a finding placed outside the diff's hunks.
    onDiffLine = \case
        Reviews PrReview _ ->
            [ "Give each finding a line of the new file the diff shows; for a deleted line, the nearest line left in its hunk. When the diff breaks code elsewhere, give the changed line and name the broken place in the why."
            ]
        Reviews Review _ -> []
        Leads _ -> []

-- | What a reviewer is told of a duty it carries for a lane the plan left out.
dutyLine :: Reviewer.Duty -> Text
dutyLine = \case
    Reviewer.RegressionsSteps ->
        "No regressions reviewer runs: you cover the `regressions` lane too. Follow the Regressions steps in your instructions and put those findings in your one `## Findings` list, never a `## Regressions` section."
    Reviewer.RedFirstTest ->
        "No tests reviewer runs: also ask whether each bug fix comes with a test that was red before it."
    -- The categories follow Google's code review guide, "Complexity" and
    -- "Comments": https://google.github.io/eng-practices/review/reviewer/looking-for.html
    Reviewer.UnaskedScope ->
        "Unasked scope: open the plan file the `plan:` line at the head of the requirements file names, then read the goal and decisions under that line and every requirement in the file, not only yours. Then read the whole `$D/diff`. Raise a Minor finding for each hunk that no goal, decision, requirement or ruling asks for and that adds an extra feature or option, unneeded back-compat, dead code, handling of one odd case, or a comment that narrates the change. Name the hunk and say why. Never flag tests of in-scope code, a generalization the plan chose, or what the repo's rules require. These findings may pass your word cap."

{- | A brief for a child that takes no task, to fill in: the fields a task
would give it, the request in the user's words, the plan it carries out and
when it is done, then the line that starts its run under this one and, after
it, what that new run records as to Fuel. Unlike a task's child, nothing
records its Fuel line for it.
-}
untaskedBrief :: RunState -> AbsPath -> FlowName -> Text
untaskedBrief state worktree = \case
    flow@ReviewFlow -> reviewBrief state worktree flow
    flow@PrReviewFlow -> reviewBrief state worktree flow
    flow@EngineerFlow -> requestBrief state flow
    flow@TenXFlow -> requestBrief state flow
    flow@ArchitectFlow -> requestBrief state flow
    flow@UpgraderFlow -> requestBrief state flow
    flow@FleetFlow -> requestBrief state flow

{- | A child review run's brief: the parent's Fuel, and the line that starts
its run on the parent's PR, else its diff from the base: it reviews the
parent's requirements and hands back once. The line starts in the parent's
worktree, which it @cd@s to first: a lead run through @cd <wt> &&@, as a
10x's engineer, spawns its review-lead in the session's directory.
-}
reviewBrief :: RunState -> AbsPath -> FlowName -> Text
reviewBrief state worktree flow =
    Text.unlines
        [ "Fuel: " <> maybe "<low|balanced|max>" fuelLabel state.fuel
        , "It reviews the parent run's requirements (state requirements lists them) and hands back once."
        , ""
        , "cd "
            <> pathWord (absPathText worktree)
            <> " && "
            <> Text.stripEnd (initLine state flow "<dir>" Nothing)
            <> " "
            <> reviewed
        , fuelStep flow
        ]
  where
    reviewed = case State.recordedPrUrl state of
        Just pr -> "--pr " <> urlText pr
        Nothing -> "--base " <> maybe "<branch>" (branchText . (.base)) state.drafted

-- | A brief for a child engineer or 10x that takes no task.
requestBrief :: RunState -> FlowName -> Text
requestBrief state flow =
    Text.unlines
        [ "Fuel: <low|balanced|max>"
        , "Base: <branch>"
        , "Branch: <branch>"
        , ""
        , "## The user's words"
        , "<the request, verbatim>"
        , ""
        , "## Plan"
        , "<the confirmed ticket or plan>"
        , ""
        , "## Acceptance criteria"
        , "- <a check the result passes>"
        , ""
        ]
        <> initLine state flow "<dir>" Nothing
        <> fuelStep flow
        <> "\n"

{- | What a child run started by a brief's init line records as to Fuel. It
follows the init line, never precedes it: a literal reader ran a fuel.set
named above the line on the parent run, before the child's existed.
-}
fuelStep :: FlowName -> Text
fuelStep flow = case fixedFuel flow of
    Nothing ->
        "Once init succeeds, record the Fuel line in a new call: state record fuel.set <level>."
    Just fuel ->
        "Your run starts past fuel, at " <> fuelLabel fuel <> ": record no fuel.set."

{- | A step runner's brief where the run is: the section of the step
'roleStep' names; none where the role runs none.
-}
stepBrief :: Steps -> OpenGraph -> RunState -> AgentRole -> Maybe Text
stepBrief steps g state agent =
    roleStep steps g state agent
        >>= either (const Nothing) Just . briefSection steps agent

{- | The step a role runs where the run is: the step the run is at, else
the step whose spawn led there, as a researcher's leads back to the
gather's pick before it starts, else the step a worker of the role hands
back to there ('Handback.stepHere'), as an implementer's @implement_slice@
at the slices' await.
-}
roleStep :: Steps -> OpenGraph -> RunState -> AgentRole -> Maybe StateName
roleStep steps g state agent = find (`elem` map fst (runsOf steps agent)) (named <> worked)
  where
    worked =
        [ stepName s
        | Just (_, AnyStep _ (SomeStep s)) <- [Handback.stepHere steps g state agent]
        ]
    named = case state.at of
        At place ->
            place.name
                : [ from.name
                  | ((from, event), edge) <- Map.toList g.edges
                  , event.outcome == spawnedOutcome
                  , edge.to == state.at
                  ]
        Out -> []
        Exit -> []

{- | A child engineer's brief head: its task's fields, then the line that
starts its run under this one, on the task's flow: in the task's worktree and
notes dir when the breakdown names them. A task whose child run waits on its
lead ('Work.waiting') is rejoined, never started again: its worktree holds
that run, so a new run's init there is refused.
-}
taskBrief :: RunState -> TaskWork -> Task -> Text
taskBrief state fan found = case waitingChild of
    Just child -> rejoinBrief state.epics found child
    Nothing ->
        briefWith
            state.epics
            found
            (initLine state found.flow notes (Just (taskIdText found.id)))
  where
    notes =
        maybe
            "<dir>"
            ( engineerNotes
                (Task.rounds fan found.id)
                (Work.tries Task.kind fan found.id)
                found.branch
            )
            found.repo
    waitingChild =
        listToMaybe
            [ c.child.run
            | c <- Work.waiting Task.kind fan
            , ((.id) <$> Task.childTask fan c.child.run) == Just found.id
            ]

-- | The brief head that rejoins the task's child run where it stands, in the task's worktree.
rejoinBrief :: Map EpicName Epic -> Task -> RunId -> Text
rejoinBrief epics found child = briefWith epics found (resumeInit child <> "\n")

{- | The task's fields, then this init line, in the task's worktree when the
breakdown names one. The base names the epic's branch, the one the child's
PR targets: a child given @on_epic:<name>@ opened its PR on @main@.
-}
briefWith :: Map EpicName Epic -> Task -> Text -> Text
briefWith epics found taskInit =
    Text.unlines taskLines
        <> "\n"
        <> maybe
            ""
            (\path -> "cd " <> Text.pack (shellPathText path) <> " && ")
            found.worktree
        <> taskInit
  where
    taskLines =
        [ "Task: " <> taskIdText found.id
        , "Title: " <> nonBlankText found.title
        , "Fuel: " <> fuelLabel found.fuel
        , "Base: " <> baseBranchText epics found.base
        , "Branch: " <> branchText found.branch
        , "Depends on: " <> listed (map taskIdText found.deps)
        , "QA: " <> yesNo found.qa
        , "Heavy: " <> yesNo found.heavy
        , "Security-sensitive: " <> listed (map topicText (Set.toList found.security))
        ]
            <> case found.shape of
                OwnPr -> []
                RoundOn url -> ["Round on PR: " <> urlText url]
    listed = \case
        [] -> "none"
        items -> Text.intercalate ", " items
    yesNo = bool "no" "yes"

{- | A base as a brief names it: an epic's by its branch, which the epic
holds from its opening on, any other as 'baseText' spells it.
-}
baseBranchText :: Map EpicName Epic -> Base -> Text
baseBranchText epics base = case base of
    OnEpic name -> maybe (baseText base) (branchText . epicBranch) (Map.lookup name epics)
    OnDefault -> baseText base
    OnTask _ -> baseText base

-- | The line that starts a child run under this one: on this flow, in these notes, taking this task, if at a fan-out.
initLine :: RunState -> FlowName -> Text -> Maybe Text -> Text
initLine state flow notesText taskText =
    "state init --notes "
        <> notesText
        <> flowFlag
        <> " --parent "
        <> runIdText state.run
        <> foldMap (" --task " <>) taskText
        <> "\n"
  where
    -- The default flow is left out, so an engineer's line reads as it always has.
    flowFlag = maybe "" (" --flow " <>) (namedFlowText flow)

{- | The notes dir the engineer skill names for a task's run ('engineerDir').
The run of the task's nth round gets @-r<n>@, and a retry, a child beyond one
per round, @-t<n>@ for the nth child of the task (#429): an earlier run's dir
is finished. As the task's children only grow, each child's dir is fresh.
-}
engineerNotes :: Int -> Int -> Branch -> Repo -> Text
engineerNotes rounds tried = engineerDir (roundSuffix <> trySuffix)
  where
    roundSuffix = if rounds > 0 then "-r" <> tshow rounds else ""
    trySuffix = if tried > rounds then "-t" <> tshow (tried + 1) else ""

{- | One section of a role's brief: the task text of the step named, then
the rules its hand-back follows; the role's step names when it runs no such step.
-}
briefSection :: Steps -> AgentRole -> StateName -> Either [StateName] Text
briefSection steps agent name = case filter ((== name) . fst) runs of
    [] -> Left (map fst runs)
    named -> Right (sections named <> rulesOf steps agent)
  where
    runs = runsOf steps agent

-- | Each step a role runs, by name, with its row.
runsOf :: Steps -> AgentRole -> [(StateName, Row)]
runsOf steps agent =
    [(stepName s, row steps s) | AnyStep _ (SomeStep s) <- stepsRunBy steps agent]

sections :: [(StateName, Row)] -> Text
sections steps =
    Text.concat
        ["## " <> stateNameText name <> "\n\n" <> r.task <> "\n\n" | (name, r) <- steps]

-- | The rules every step runner's hand-back follows: the token line, then its family's 'ruleOf'.
rulesOf :: Steps -> AgentRole -> Text
rulesOf steps agent = Render.handbackRule <> "\n" <> ruleOf (familyOf steps agent)

-- | The rule a family's hand-back follows: the stop rule, a fixer's with its Touches line, or a review-lead's plan-wrong line.
ruleOf :: AgentRole -> Text
ruleOf family
    | family
        `elem` [ Fan.implementer
               , refactorer
               , prDescriber
               , prVisualizer
               , prSimplifier
               , ciFixer
               ] =
        Render.stopRule
    | family == Fan.fixer = Render.stopRule <> Render.touchesRule
    | family == Fan.reviewLead = Render.planWrong
    | otherwise = ""

{- | How a spawned agent stands toward the run's spans as it starts: linked
to its span already (a resume, a teammate's message, or a spawn hook that
ran first), or unlinked, while other agents hold these spans.
-}
data Holding = Linked SpanId | Unlinked (Set SpanId) Job.Prompted
    deriving stock (Eq, Show)

{- | A spawned worker's start at its run: told a lead's start at a fork of
child runs of the flow its role leads; its job, kept from its link or taken
as the one that fits ('Job.starting'); continuing the span its link names,
which ended, as a message resumed it; or neither one
job nor a lead's start, as none or several fit.
-}
data WorkerBegin = LeadsFork | Keeps Job | Takes Job | Continuing SpanId | Unresolved
    deriving stock (Eq, Show)

{- | A spawned worker's start at the run its worktree holds: a worker
linked already keeps its span's job, never taking another; an unlinked one
takes the open span of its role no other agent holds that 'Job.starting'
picks. A worker whose brief names no node works the step its role runs
where the run is.
-}
workerBegin ::
    Steps -> OpenGraph -> RunState -> AgentRole -> Holding -> WorkerBegin
workerBegin steps g state role holding
    | isJust (forkedFlowOf g state.at role) = LeadsFork
    | otherwise = case holding of
        Linked spanId -> maybe (Continuing spanId) Keeps (find ((== spanId) . (.spanId)) jobs)
        Unlinked held prompted -> case Job.starting role held prompted jobs of
            OneJob job -> Takes job
            NoJob -> Unresolved
            Jobs {} -> Unresolved
  where
    jobs = Job.jobsOf (roleStep steps g state) state.workers

{- | What a hook tells as work begins (#403): a spawned lead and a lead
skill how its run starts. A step runner with no run in its worktree is told
nothing: its spawner's prompt is its brief. At a run, its one job's brief
('workerBegin'), or the line naming its @state brief@ when that passes
'contextCap'; nothing when no one job is found. A worker of a role whose run is at a
fork of child runs of that role's flow ('ChildRuns') is told the lead's
start: a review-lead at a review fork. Stated as facts, as imperative text
in a hook's context can read as an injected order.
-}
beginText ::
    Steps -> Maybe (OpenGraph, RunState, AbsPath, WorkerBegin) -> Begin -> Text
beginText steps run = \case
    SpawnedLead -> leadBegins
    SpawnedWorker _ -> case run of
        Nothing -> ""
        Just (g, state, worktree, begun) -> case begun of
            LeadsFork -> leadBegins
            Keeps job -> jobText g state worktree job
            Takes job -> jobText g state worktree job
            -- A continued agent holds its context: its prompt is a message.
            Continuing _ -> ""
            -- Its prompt is its brief.
            Unresolved -> ""
    TypedSkill _ _ -> skillBegins
    CalledSkill _ -> skillBegins
  where
    leadBegins =
        "state: this lead's run is driven by `state`. Its first command is the `state init` line in its prompt, as written; "
            <> "then `state next`, until it prints DONE.\n"
    skillBegins =
        "state: this skill begins with `state`: `state init ...`, then `state next`.\n"
    -- A job whose brief does not render, or names no part, leaves the spawner's prompt the brief.
    jobText g state worktree job = case job.part of
        Just part -> case briefPart steps g state worktree job.role part of
            Right text
                | utf16Units text <= contextCap -> text
                | otherwise -> printedBy (briefCommand job.role part)
            Left _ -> ""
        Nothing -> ""
    printedBy command = "state: this worker's brief is printed by `" <> command <> "`.\n"

{- | The first call 'beginText' states, where it states one, as a dry run
holds a model's first call to it: a lead's and a lead skill's @state init@,
A worker states none: its brief is the prompt's, whose first step is its
role's prose. A job's brief past 'contextCap' names its @state brief@ line,
but its size is not known here: no expectation for it.
-}
beginExpected :: Maybe WorkerBegin -> Begin -> Maybe Expected
beginExpected begun = \case
    SpawnedLead -> Just initRun
    SpawnedWorker _ -> case begun of
        Nothing -> Nothing
        Just LeadsFork -> Just initRun
        Just (Keeps _) -> Nothing
        Just (Takes _) -> Nothing
        Just (Continuing _) -> Nothing
        Just Unresolved -> Nothing
    TypedSkill _ _ -> Just initRun
    CalledSkill _ -> Just initRun
  where
    initRun = RunsState "init"

{- | The most a hook's context may hold, in UTF-16 code units: past it,
Claude Code shows the model only a 2,000-character preview
(code.claude.com/docs/en/hooks#json-output). The docs say characters; the
client is JavaScript, whose string length counts UTF-16 units.
-}
contextCap :: Int
contextCap = 10000

-- | A text's length in UTF-16 code units: a character past the BMP takes two.
utf16Units :: Text -> Int
utf16Units = Text.foldl' (\n c -> n + if fromEnum c > 0xFFFF then 2 else 1) 0

{- | The flow the role leads, when the run is at a fork whose children it
runs: runs of that flow, or agents of its role, as the architect's
review-leads, each of which starts its run as the parent's direct child.
Agents of a role that leads several flows run its first: the review-lead's
is the review flow.
-}
forkedFlowOf :: OpenGraph -> Node -> AgentRole -> Maybe FlowName
forkedFlowOf g at agent =
    mfilter ((== agent) . runnerRole) (Fold.forkingRunner g at) >>= \case
        ChildRuns flow -> Just flow
        Agents _ -> listToMaybe (ledBy agent)

{- | An epic as a row: its name, repo, branch, stage and its final PR once
it has one, as the resume packet's @epics@ section lists it.
-}
epicRow :: EpicName -> Epic -> Text
epicRow name epic =
    Text.unwords
        ( [ epicNameText name
          , repoText (epicRepo epic)
          , branchText (epicBranch epic)
          , stageName epic
          ]
            <> foldMap (pure . urlText) (epicPr epic)
        )
