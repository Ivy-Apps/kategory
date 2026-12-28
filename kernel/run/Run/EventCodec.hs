{- | An envelope as an @events@ row and back, the @runs@ row its first
event makes, and the payload's JSON: one I-JSON object (RFC 7493) per event,
its keys by type. Every union is an object tagged by its @kind@ key (RFC
8927's discriminator); an enum is lowercase snake_case; an optional key is
left out, never null. The columns are "Shared.Stored.Field"'s.
-}
module Run.EventCodec (
    eventRow,
    runRow,
    Decoded (..),
    RetiredEvent (..),
    UnknownEvent (..),
    decodeRow,
    dumpLine,
    eventDecoders,
    outcomeParsers,
    taskStateKind,
) where

import Control.Monad (when)
import Data.Aeson (
    Object,
    Value,
    eitherDecodeStrictText,
    withObject,
    (.!=),
    (.:),
    (.:?),
    (.=),
 )
import Data.Aeson.Encoding (
    Encoding,
    encodingToLazyByteString,
    list,
    pair,
    pairs,
    unsafeToEncoding,
 )
import Data.Aeson.Key qualified as Aeson (Key)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, Series, parseEither)
import Data.Bifunctor (first)
import Data.Foldable (find, toList)
import Data.Functor ((<&>))
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Lazy qualified as Lazy
import Data.Text.Lazy.Encoding qualified as Lazy
import Engine.Graph.Flow (AgentRole (..), roleText, unqualify)
import Engine.Graph.Step (StateName (..), eventText)
import Engine.Run.Codec (
    causeText,
    handoverReasonText,
    modelData,
    modelOf,
    reasonText,
    responseData,
    responseOf,
    tokenWordName,
    waitingText,
 )
import Engine.Run.Stored.Child (Child (..), Said (..), Stop (..))
import Engine.Run.Stored.Concern (Concern (..), concernItems)
import Engine.Run.Stored.Event (
    AgentLaunch (..),
    EngineEvent (..),
    Note (..),
    RefusalCode (..),
    Session (..),
    Start (..),
 )
import Engine.Run.Stored.Principal (
    ChildTask (..),
    Link (..),
    Op (..),
    Parent (..),
    Principal (..),
 )
import Engine.Run.Stored.Span (
    AgentGone (..),
    Checkout (..),
    Harness (..),
    SpanEnding (..),
    SpanOrigin (..),
    SpanStart (..),
    TokenWord (..),
    Told (..),
    parseHarness,
 )
import Engine.Run.Stored.Weight (Weight (..))
import Engine.Store.EventRow (EventRow (..))
import Engine.Store.RunRow (RunRow (..))
import Engine.Store.Upcast (
    Upcasts (..),
    shipped,
    typeOf,
    upcastFrom,
    versionOf,
 )
import Facts.Feedback.Api (FeedbackEvent (..))
import Facts.Feedback.Data.Stored.Feedback (sentimentText)
import Facts.Gaps.Api (GapEvent (..))
import Facts.Gaps.Data.Stored.Gap (
    Closure (..),
    Evidence (..),
    Gap (..),
    GapArea (..),
    GapMove (..),
    GapSource,
    gapAreaText,
    gapKindText,
    gapSourceText,
    gapTextText,
    parseGapText,
    severityText,
 )
import Facts.Gaps.Data.Stored.Gap qualified as Gap
import Facts.Notes.Api (NoteEvent (..))
import Facts.Notes.Data.Stored.Instruction (
    About (..),
    Instruction (..),
    InstructionKind (RuleInstruction),
    instructionKindText,
 )
import Facts.Notes.Data.Stored.Stopgap (
    StopgapAt (..),
    parseStopgapKey,
    stopgapKeyText,
 )
import Facts.Questions.Api (QuestionEvent (..))
import Facts.Questions.Data.Stored.Asking (Asker (..), Asking (..))
import Facts.Questions.Data.Stored.Codec (questionKindName)
import Facts.Questions.Data.Stored.Decider (
    Decider (..),
    Proof (..),
    ProofSource (..),
 )
import Facts.Questions.Data.Stored.Need (Need (..))
import Facts.Questions.Data.Stored.Question (
    Above (..),
    Basis (..),
    Kind (..),
    Proposal (..),
    Question (..),
 )
import Facts.Requirements.Api (RequirementEvent (..))
import Facts.Requirements.Data.Stored.Requirement qualified as Requirement
import Facts.Review.Api (ReviewEvent (..))
import Facts.Review.Data.Stored.Cause qualified as Cause (
    Listing (..),
    Owner (..),
    causeIdText,
    laneSlot,
    laneSlotOf,
    parseCauseId,
 )
import Facts.Review.Data.Stored.Conversation qualified as Conversation (
    Anchor (..),
    Association (..),
    Author (..),
    BotComment (..),
    Comment (..),
    Conversation (..),
    Entry (..),
    EntryKind (..),
    Reason (..),
    ReviewThread (..),
    ThreadFile (..),
    Trusted,
    Visibility (..),
    associationOf,
    associationText,
    trusted,
    trustedValue,
 )
import Facts.Review.Data.Stored.Finding qualified as Review
import Facts.Review.Data.Stored.Raise (Raise (..), RaisedIn (..), raisedConcern)
import Facts.Review.Data.Stored.Repair (
    Repair (..),
    RepairCase (..),
    repairCase,
    repairCaseText,
 )
import Facts.Review.Data.Stored.Reviewer (
    Depth,
    Lane (..),
    LockedReviewer (..),
    Reviewer (..),
    ReviewerId (..),
    depthText,
    parseReviewerId,
    reviewerId,
    reviewerIdText,
 )
import Facts.Review.Data.Stored.ReviewerMove (ReviewerMove (..))
import Facts.Review.Data.Stored.Shard (Shard (..))
import Facts.Review.Data.Stored.Shard qualified as Log (ShardScope (..))
import Facts.Review.Data.Stored.Slot (Placed (..), ShardRef (..), Slot (..))
import Facts.Review.Data.Stored.Source (
    Change (..),
    ChangeCase (..),
    DiffFile (..),
    Hunk (..),
    SourceKind (..),
    TestMarks (..),
    changeCase,
    changeCaseText,
    filterName,
    sourceKind,
    sourceKindText,
    sourceOriginText,
 )
import Facts.Review.Data.Stored.Source qualified as Log (Diff (..), Source (..))
import Facts.Review.Data.Stored.Source qualified as Noise (AttrState (..))
import Facts.Review.Data.Stored.Verification qualified as Verification (
    Evidence (..),
    FixVerdict (..),
    FixVerdictCase (..),
    Reach (..),
    Reason (..),
    Verification (..),
    VerificationCase (..),
    VerifierGroup (..),
    fixVerdictCase,
    fixVerdictCaseText,
    verificationCase,
    verificationCaseText,
 )
import Facts.Review.Logic.Conversation qualified as Conversation
import Facts.Review.Logic.Gather (threadOwner)
import Facts.Review.Logic.Log qualified as Log
import Facts.Workgraph.Api (WorkgraphEvent (..))
import Facts.Workgraph.Data.Stored.Codec (sliceEndingText, taskStateKind)
import Facts.Workgraph.Data.Stored.EpicMove (EpicMove (..))
import Facts.Workgraph.Data.Stored.Slice (
    Slice (..),
    SliceJob (..),
    SliceMove (..),
 )
import Facts.Workgraph.Data.Stored.TaskState (DepsEdit (..), TaskState (..))
import Numeric.Natural (Natural)
import Processes.Chief.Data.Stored.Event qualified as Chief
import Processes.Handbacks.Data.Stored.Refusal (
    RefusalCase (..),
    refusalCase,
    refusalCaseText,
 )
import Processes.Handbacks.Data.Stored.Refusal qualified as HandbackRefusal
import Processes.Handover.Data.Stored.Handover (Handover (..))
import Processes.Handover.Data.Stored.SelfResume (
    Launch (..),
    SelfResume (..),
    Successor (..),
    Tokens (..),
    relayRefusalText,
    spawnRefusalText,
 )
import Processes.Hooks.Data.Stored.Codec (watchdogWaitData, watchdogWaitOf)
import Processes.Hooks.Data.Stored.Observation (
    Observation (..),
    Quiet (..),
    WakeDecision (..),
    decisionReasonText,
    decisionText,
    errorKindText,
    sessionEndReasonText,
    sleepReasonText,
    wakeReasonText,
 )
import Run.Catalog (AnyOutcome, outcomeData, outcomeDecoders)
import Run.Event (Envelope (..), Event (..), Source (..), eventType)
import Run.Role (drawnDecoders)
import Shared.Stored.Artifact (
    AbsPath,
    Artifact (File),
    FileArtifact (..),
    FileRef (..),
    Size (..),
    Uri,
    absPath,
    absPathText,
    fileKindText,
    parseSha256,
    parseUri,
    sha256Text,
    uriText,
    urlKindText,
 )
import Shared.Stored.Artifact qualified as Registry (Artifact (Url))
import Shared.Stored.Codec (ijsonNatural)
import Shared.Stored.Field qualified as Field
import Shared.Stored.FilePath qualified as Review (Line, lineFrom, lineNumber)
import Shared.Stored.FlowName (FlowName, flowKind, flowText)
import Shared.Stored.Fuel (Area, parseByName)
import Shared.Stored.IJson (ijsonOf, ijsonValue)
import Shared.Stored.Id (
    AgentId (..),
    Digest,
    Key (..),
    RunId,
    SessionId,
    ShardId,
    SliceId,
    SpanId (..),
    TaskRef (..),
    eventIdText,
    eventRefText,
    parseEventId,
    parseEventRef,
    parseRunId,
    parseShardId,
    parseSliceId,
    runIdText,
    shardIdText,
    sliceIdText,
 )
import Shared.Stored.LineCounts (LineCounts (..), Lines (..))
import Shared.Stored.PlanFile qualified as Chief (PlanFile (..))
import Shared.Stored.Problem (Problem (..))
import Shared.Stored.QId (QId, parseQId, qidText)
import Shared.Stored.Quote qualified as Verification (Quote (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.RunLabel (RunLabel, parseRunLabel, runLabelText)
import Shared.Stored.StepArtifact (
    Branch (..),
    Check (..),
    EpicName,
    Label (..),
    Repo,
    ReviewTarget (..),
    RunFlow (..),
    Sha,
    TaskId (..),
    Url (..),
    areaName,
    named,
    parseRepo,
    planData,
    planOf,
    repoText,
    runFlowName,
    shapeData,
    shapeOf,
    tag,
    tagged,
    taskEncoding,
    taskIdText,
    unknownCase,
    urlData,
    urlOf,
    urlText,
 )
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Text (
    OneLine,
    Verbatim,
    oneLineText,
    parseOneLine,
    parseVerbatim,
    verbatimText,
 )
import Shared.Stored.Tier (Tier (..), tierText)
import Shared.Stored.Trigger (Trigger (..), parseTrigger, triggerText)

eventRow :: Envelope -> EventRow
eventRow e =
    EventRow
        { runId = Field.encode Field.runId e.run
        , seq = fromIntegral e.seq
        , schemaVersion = versionOf shipped (eventType e.event)
        , eventType = eventType e.event
        , time = Field.encode Field.time e.ts
        , sessionId = Field.encode Field.session <$> e.session
        , headSha = Field.encode Field.sha <$> e.head
        , hookDigest = case e.source of
            Cli -> Nothing
            Hook digest -> Just (Field.encode Field.digest digest)
        , payload = payloadText e.event
        }

{- | The run's @runs@ row, when this is its first event, @started@: a pure
function of it, so the index cannot say what the log does not.
-}
runRow :: Envelope -> Maybe RunRow
runRow e = case e of
    Envelope {seq = 1, event = OfEngine (Started start)} ->
        Just
            RunRow
                { id = Field.encode Field.runId e.run
                , parentRunId = Field.encode Field.runId <$> parentOf start.principal
                , flow = flowText (runFlowName start.flow)
                , notesDir = Text.pack start.notes
                , createdAt = Field.encode Field.time e.ts
                }
    Envelope {} -> Nothing
  where
    parentOf = \case
        ByRole parent _ _ -> Just parent.run
        ByUser _ -> Nothing
        ByCaller _ -> Nothing

{- | What a row reads as. Total: every row is one of these, so dump, reports
and SQL read any row, while an append refuses a run holding an 'Unknown'.
-}
data Decoded
    = Known Envelope
    | -- | A type that left the domain: the fold skips it.
      Retired RetiredEvent
    | {- | A row this kernel cannot read: an unknown type, another payload
      version, or a column or payload that does not fit.
      -}
      Unknown UnknownEvent
    deriving stock (Eq, Show)

data RetiredEvent = RetiredEvent
    { eventType :: Text
    , payload :: Text
    , digest :: Maybe Digest
    {- ^ The hook's record it was, if a hook wrote it: still seen, so the
    hook fired again appends nothing.
    -}
    }
    deriving stock (Eq, Show)

data UnknownEvent = UnknownEvent
    {eventType :: Text, schemaVersion :: Int64, payload :: Text}
    deriving stock (Eq, Show)

{- | The row read through these upcasts: its type renamed by the alias table
first, then retired, read, or not readable.
-}
decodeRow :: Upcasts -> EventRow -> Decoded
decodeRow upcasts row
    | Set.member kind upcasts.retired =
        maybe unknown Retired $ do
            digest <- hookDigest
            pure RetiredEvent {eventType = kind, payload = row.payload, digest}
    | otherwise = maybe unknown Known $ do
        run <- Field.decode Field.runId row.runId
        n <- Field.natural row.seq
        ts <- Field.decode Field.time row.time
        session <- traverse (Field.decode Field.session) row.sessionId
        sha <- traverse (Field.decode Field.sha) row.headSha
        source <- maybe Cli Hook <$> hookDigest
        event <-
            either
                (const Nothing)
                Just
                (decodePayload upcasts kind row.schemaVersion row.payload)
        pure Envelope {source, seq = n, ts, run, head = sha, session, event}
  where
    kind = typeOf upcasts row.eventType
    -- Nothing when the column holds text that is no digest.
    hookDigest = traverse (Field.decode Field.digest) row.hookDigest
    unknown =
        Unknown
            UnknownEvent
                { eventType = row.eventType
                , schemaVersion = row.schemaVersion
                , payload = row.payload
                }

{- | The row as one JSON Lines line (jsonlines.org), without its newline:
every column a key in the table's order, @null@ for NULL, and @data@ spliced
verbatim from its text, a JSON object by the table's CHECK, so a duplicate
key or the key order survives. @position@, the store's own order across
runs, is left out: a run's order is its seq.
-}
dumpLine :: EventRow -> Text
dumpLine row =
    Lazy.toStrict . Lazy.decodeUtf8 . encodingToLazyByteString . pairs $
        "run_id" .= row.runId
            <> "seq" .= row.seq
            <> "schema_version" .= row.schemaVersion
            <> "type" .= row.eventType
            <> "time" .= row.time
            <> "session_id" .= row.sessionId
            <> "head_sha" .= row.headSha
            <> "hook_digest" .= row.hookDigest
            <> pair "data" (unsafeToEncoding (Text.encodeUtf8Builder row.payload))

-- | An event's payload, the store's @data@: one JSON object, its keys by type.
payloadText :: Event -> Text
payloadText =
    Lazy.toStrict . Lazy.decodeUtf8 . encodingToLazyByteString . pairs . eventData

{- | The event of this type whose payload, at this version, this is, read
at the type's version today; or why it does not read. A key no case names
is ignored (RFC 7493 s4.2, Must-Ignore).
-}
decodePayload :: Upcasts -> Text -> Int64 -> Text -> Either Text Event
decodePayload upcasts kind version raw =
    first
        Text.pack
        (eitherDecodeStrictText raw >>= parseEither (withObject "data" upcastThenRead))
  where
    upcastThenRead obj = case upcastFrom upcasts kind version obj of
        Just today -> eventOf kind today
        Nothing -> fail ("no version " <> show version <> " of " <> show kind)

eventData :: Event -> Series
eventData = \case
    OfEngine (Started start) ->
        "flow" .= flowText (runFlowName start.flow)
            <> "notes_dir" .= start.notes
            <> "worktree" .= absPathText start.worktree
            <> repoData start.repo
            <> foldMap (("deadline" .=) . Field.encode Field.time) start.deadline
            <> reviewsData start.flow
            <> pair "principal" (principalEncoding start.principal)
            <> "interface" .= map opText (Set.toList start.interface)
    OfEngine (Extended why) -> "reason" .= why
    OfGap (Gapped gap) ->
        "source" .= gapSourceText gap.source
            <> "gap_kind" .= gapKindText gap.kind
            <> "severity" .= severityText gap.severity
            <> "area" .= gapAreaText gap.area
            <> "text" .= gapTextText gap.text
            <> "reporter" .= roleText gap.reporter
            <> pair "evidence" (list evidenceEncoding gap.evidence)
    Took _ outcome -> outcomeData outcome
    OfEngine (Stopped stop) -> stopData causeText stop
    OfEngine (Reopened why) -> "reason" .= why
    OfEngine (Overridden (StateName to) why) -> "to" .= to <> "reason" .= why
    OfEngine (Refused note) ->
        "code" .= note.code.codeText <> "message" .= note.message <> "fix" .= note.fix
    OfQuestion (Asked Asking {question, step = StateName step, from} labels) ->
        qidData question.qid
            <> "question_kind" .= questionKindName question.kind
            <> "question" .= oneLineText question.text
            <> "step" .= step
            <> pair "from" (askerEncoding from)
            <> labelsData labels
    -- #360 writes the kind, though it is only ever Security.
    OfQuestion (RetaggedSecurity qid) -> qidData qid <> "question_kind" .= questionKindName Security
    OfQuestion (RuledOn qid proposal) ->
        qidData qid
            <> "answer" .= oneLineText proposal.answer
            <> "reason" .= oneLineText proposal.why
            <> "cost" .= oneLineText proposal.cost
            <> pair "basis" (basisEncoding proposal.basis)
            <> weightData proposal.weight
    OfQuestion (Forwarded qid to) -> qidData qid <> pair "to" (partyEncoding to)
    OfQuestion (Answered qid reply by decider) ->
        qidData qid
            <> replyData reply
            <> pair "by" (partyEncoding by)
            <> deciderData decider
    OfQuestion (QuestionParked qid why) -> qidData qid <> "reason" .= oneLineText why
    OfWorkgraph (Spawned child) -> spawnedData child
    OfWorkgraph (Spawning ref) -> taskRefData ref
    OfWorkgraph (Resumed child ref) -> "child" .= runIdText child <> foldMap taskRefData ref
    OfWorkgraph (Gone child cause) -> "child" .= runIdText child <> goneData cause
    OfWorkgraph (HandedBack child ref said) -> "child" .= runIdText child <> foldMap taskRefData ref <> saidData said
    OfWorkgraph (TaskMoved ref moved) -> taskRefData ref <> pair "state" (taskStateEncoding moved)
    OfWorkgraph (Held ref url) -> taskRefData ref <> urlData url
    OfWorkgraph (ActedOn ref url) -> taskRefData ref <> urlData url
    OfWorkgraph (TaskAdded n task) -> "breakdown" .= n <> pair "task" (taskEncoding task)
    OfWorkgraph (TaskChanged n task) -> "breakdown" .= n <> pair "task" (taskEncoding task)
    OfWorkgraph (TaskDropped ref) -> taskRefData ref
    OfEngine Restarted -> mempty
    OfEngine (WorkerHandedBack (AgentRole role) line) -> "role" .= role <> "line" .= oneLineText line
    OfEngine (AgentEnded agent) -> "agent" .= agent.agentIdText
    OfEngine (Voided n why) -> "seq" .= n <> "reason" .= why
    OfEngine (WorktreeMoved worktree repo) -> "worktree" .= absPathText worktree <> repoData repo
    OfNote (ArtifactLogged artifact from by labels tier) ->
        artifactData artifact
            <> foldMap ("derived_from" .=) from
            <> foldMap (("span" .=) . (.spanSeq)) by
            <> labelsData labels
            <> tierData tier
    OfNote (Noted topic text labels tier) ->
        "topic" .= topic <> "text" .= text <> labelsData labels <> tierData tier
    -- The target is its line's seq in this run, as a void names its line.
    OfNote (Retiered n tier) -> "target" .= n <> tierData tier
    HandedOver handover ->
        "reason" .= handoverReasonText handover.reason
            <> "summary" .= verbatimText handover.summary
            <> "next_steps" .= fmap verbatimText handover.next
    OfEngine (SessionStarted session) ->
        "harness" .= (\(Harness name) -> name) session.harness
            <> foldMap (("transcript_path" .=) . absPathText) session.transcript
            <> foldMap (("launch_dir" .=) . absPathText) session.launchDir
            <> "source" .= triggerText session.trigger
            <> modelData session.model
            <> case session.trigger of
                ByInit agent -> foldMap (("agent" .=) . (.agentIdText)) agent
                ByHarness _ -> mempty
    -- The gap is its line's seq in this run, as a void names its line.
    OfGap (GapMoved n move) ->
        "gap" .= n <> case move of
            Propose pr -> "pr_url" .= uriText pr
            Close (Fixed pr) -> "pr_url" .= uriText pr
            Close (WontFix why) -> "reason" .= oneLineText why
    OfGap (GapSourced n source) -> "gap" .= n <> "source" .= gapSourceText source
    OfGap (GapSame n root) -> "gap" .= n <> "root" .= eventRefText root
    -- The family only when it is not the role itself, as a line without it reads.
    OfEngine (SpanStarted start) ->
        "agent_role" .= roleText start.role
            <> ( if start.family == start.role
                    then mempty
                    else "agent_family" .= roleText start.family
               )
            <> "harness" .= (\(Harness name) -> name) start.harness
            <> "brief" .= start.brief
            <> foldMap (("parent_span" .=) . (.spanSeq)) start.parent
            <> modelData start.model
            <> foldMap (\(StateName step) -> "step" .= step) start.step
            <> checkoutData start.checkout
            <> originData start.origin
    OfEngine (SpanEnded ended ending response head') ->
        "span" .= ended.spanSeq
            <> endingData ending
            <> responseData response
            <> foldMap (("head_revision" .=) . Field.encode Field.sha) head'
    OfEngine (SpanBound bound agent) -> "span" .= bound.spanSeq <> "agent" .= agent.agentIdText
    OfWorkgraph (EpicMoved epic move) ->
        "epic" .= Artifact.epicNameText epic <> case move of
            Opens repo branch -> "repo" .= repoText repo <> "branch" .= Artifact.branchText branch
            Readies pr -> "pr_url" .= urlText pr
            Merges -> mempty
    OfWorkgraph (TaskHead ref sha) -> taskRefData ref <> "head_sha" .= Field.encode Field.sha sha
    OfWorkgraph (TaskBaseChanged ref base reason deps) ->
        taskRefData ref
            <> Artifact.baseData base
            <> "reason" .= Artifact.nonBlankText reason
            <> depsData deps
    OfNote (Instructed instruction replaces) ->
        "instruction_kind" .= instructionKindText instruction.kind
            <> "text" .= verbatimText instruction.text
            <> foldMap (pair "about" . aboutEncoding) instruction.about
            <> foldMap ("replaces" .=) replaces
    OfEngine (Launched launch) ->
        "repo" .= repoText launch.repo
            <> "worktree" .= absPathText launch.worktree
            <> "branch" .= Artifact.branchText launch.branch
            <> "title" .= Artifact.nonBlankText launch.title
            <> "session_id" .= Field.encode Field.session launch.session
    OfQuestion (UserNeeded need) ->
        "text" .= Artifact.nonBlankText need.text
            <> pair "blocks" (list (pairs . taskRefData) (Set.toList need.blocks))
            <> foldMap (("url" .=) . uriText) need.url
    OfQuestion (UserNeededDone n note) -> "need" .= n <> foldMap (("note" .=) . Artifact.nonBlankText) note
    OfNote (StopgapSet at value reason) ->
        stopgapAtData at
            <> "value" .= ijsonValue value
            <> "reason" .= Artifact.nonBlankText reason
    OfNote (StopgapUnset at reason) -> stopgapAtData at <> "reason" .= Artifact.nonBlankText reason
    OfWorkgraph (SliceAdded slice) -> sliceData slice
    OfWorkgraph (SliceChanged slice) -> sliceData slice
    OfWorkgraph (SliceDropped slice) -> "slice" .= sliceIdText slice
    OfWorkgraph (SliceMoved slice move) ->
        "slice" .= sliceIdText slice <> case move of
            WorkerSent version -> "version" .= version
            WorkerStopped -> mempty
            WorkerEnded version ending touches ->
                "version" .= version
                    <> "ending" .= sliceEndingText ending
                    <> touchedData touches
            SliceMerged sha counted ->
                "head_sha" .= Field.encode Field.sha sha <> foldMap lineCountsData counted
            WorktreeCut worktree -> "worktree" .= absPathText worktree
    OfRequirement (RequirementAdded rid requirement) ->
        requirementIdData rid
            <> "source" .= Requirement.sourceText requirement.source
            <> "text" .= Artifact.nonBlankText requirement.text
    OfRequirement (RequirementChanged rid text) ->
        requirementIdData rid <> "text" .= Artifact.nonBlankText text
    OfRequirement (RequirementDropped rid) -> requirementIdData rid
    OfFeedback (FedBack sentiment text) ->
        "sentiment" .= sentimentText sentiment <> "text" .= Artifact.nonBlankText text
    OfReview (ReviewerPlanted placed) ->
        reviewerData placed.reviewer <> shardRefData placed.shard
    OfReview (ReviewerDropped slot) -> slotData slot
    OfReview (ReviewerMoved slot move) ->
        slotData slot <> case move of
            ReviewerSent -> mempty
            ReviewerHandedBack told handback -> toldData told <> foldMap ("handback" .=) handback
            ReviewerStopped -> mempty
    OfReview (ReviewGathered origin source) ->
        "source" .= sourceKindText (sourceKind source)
            <> "origin" .= sourceOriginText origin
            <> sourceData source
    OfReview (CausesListed listed) ->
        "causes" .= map Artifact.nonBlankText listed.titles
            <> "silent" .= listed.silent
    OfReview (CauseOwned cause owner) ->
        "cause" .= Cause.causeIdText cause <> case owner of
            Cause.OwnedBy lane -> slotData (Cause.laneSlotOf lane)
            Cause.Settled why -> "settled" .= Artifact.nonBlankText why
    OfReview (ShardPlanned shard) ->
        "shard" .= shardIdText shard.id
            <> "title" .= Artifact.nonBlankText shard.title
            <> "why" .= Artifact.nonBlankText shard.why
            <> "assigned" .= fmap Review.pathText shard.assigned
            <> "context" .= map Review.pathText shard.context
            -- Optional, so a shard of no port writes what an older kernel wrote.
            <> case shard.ports of
                [] -> mempty
                ports -> "ports" .= map Review.pathText ports
            <> shardScopeData shard.scope
    OfReview (ShardDropped shard) -> "shard" .= shardIdText shard
    OfReview (FileDeferred path reason) ->
        "path" .= Review.pathText path <> "reason" .= Artifact.nonBlankText reason
    OfReview (FileReviewed reviewer shard path) ->
        reviewerIdData reviewer <> shardRefData shard <> "path" .= Review.pathText path
    OfReview (FindingRaised raise finding) ->
        findingIdData finding.id
            <> raiseData finding.id raise
            <> locationData finding.location
            <> "severity" .= Review.severityName finding.severity
            <> "title" .= Artifact.nonBlankText finding.title
            <> "why" .= Artifact.nonBlankText finding.why
            <> "fix" .= Artifact.nonBlankText finding.fix
            <> exposureData finding.exposure
    OfReview (FindingTriaged fid decision) ->
        findingIdData fid
            <> "decision" .= Review.decisionCaseText (Review.decisionCase decision)
            <> case decision of
                Review.Kept severity category ->
                    "severity" .= Review.severityName severity <> categoryData category
                Review.Dropped reason -> dropReasonData reason
    OfReview (FindingVerified fid verification) -> findingIdData fid <> verificationData verification
    OfReview (VerifierPlanted (Verification.VerifierGroup n) findings) ->
        "group" .= n <> findingIdsData findings
    OfReview (VerifiersPastCap findings) -> findingIdsData findings
    OfReview (ConcernDropped cid discard) ->
        "concern" .= Review.concernIdText cid
            <> dropReasonData (Review.Discarded discard)
    OfReview (RequirementJudged slot rid judgement reason) ->
        slotData slot
            <> requirementIdData rid
            <> "judgement" .= Artifact.judgementName judgement
            <> "reason" .= Artifact.nonBlankText reason
    Observed observation -> observationData observation
    SelfResumed step -> selfResumeData step
    Chief event -> chiefEventData event

eventOf :: Text -> Object -> Parser Event
eventOf kind obj = case Map.lookup kind eventDecoderMap of
    Just decoder -> decoder obj
    Nothing -> case Map.lookup step outcomeParsers of
        Just parser -> Took scope <$> parser obj
        Nothing -> fail ("unknown event type " <> show kind)
  where
    (scope, step) = unqualify kind

eventDecoderMap :: Map Text (Object -> Parser Event)
eventDecoderMap = Map.fromList eventDecoders

{- | Each kernel event type's wire name and payload decoder, a name once:
'eventDecoderMap' keeps the last of a repeat. Outcomes are 'outcomeParsers'.
-}
eventDecoders :: [(Text, Object -> Parser Event)]
eventDecoders =
    [ ("started", fmap (OfEngine . Started) . startOf)
    , ("extend", \obj -> OfEngine . Extended <$> obj .: "reason")
    , ("gap", fmap (OfGap . Gapped) . gapOf)
    , ("stop", fmap (OfEngine . Stopped) . stopOf causeText)
    , ("reopened", \obj -> OfEngine . Reopened <$> obj .: "reason")
    ,
        ( "overridden"
        , \obj ->
            (\a b -> OfEngine (Overridden a b)) . StateName
                <$> obj .: "to"
                <*> obj .: "reason"
        )
    , {- The required @code@ changes v1 in place, against the rule that a new
      required key bumps the version: no store with the older shape shipped
      (kernel-v2.db is the epic's only), so no reader meets a row without it.
      -}

        ( "refused"
        , \obj ->
            OfEngine . Refused
                <$> (Note . RefusalCode <$> obj .: "code" <*> obj .: "message" <*> obj .: "fix")
        )
    ,
        ( "asked"
        , \obj -> (\a b -> OfQuestion (Asked a b)) <$> askingOf obj <*> labelsOf obj
        )
    ,
        ( "retagged"
        , \obj ->
            OfQuestion . RetaggedSecurity
                <$> qidOf obj
                <* (obj .: "question_kind" >>= security)
        )
    ,
        ( "ruled"
        , \obj ->
            (\a b -> OfQuestion (RuledOn a b))
                <$> qidOf obj
                <*> ( Proposal
                        <$> oneLineAt "answer" obj
                        <*> oneLineAt "reason" obj
                        <*> oneLineAt "cost" obj
                        <*> (obj .: "basis" >>= basisOf)
                        <*> weightOf obj
                    )
        )
    ,
        ( "forwarded"
        , \obj ->
            (\a b -> OfQuestion (Forwarded a b)) <$> qidOf obj <*> (obj .: "to" >>= partyOf)
        )
    ,
        ( "answered"
        , \obj ->
            (\a b c d -> OfQuestion (Answered a b c d))
                <$> qidOf obj
                <*> replyOf obj
                <*> (obj .: "by" >>= partyOf)
                <*> deciderOf obj
        )
    ,
        ( "parked"
        , \obj ->
            (\a b -> OfQuestion (QuestionParked a b))
                <$> qidOf obj
                <*> oneLineAt "reason" obj
        )
    , {- The required @breakdown@ beside a task, through @task_added@, changes v1
      in place, as @refused@'s @code@ does: no store with the older shape shipped.
      -}
      ("spawned", fmap (OfWorkgraph . Spawned) . spawnedOf)
    , ("spawning", fmap (OfWorkgraph . Spawning) . taskRefOf)
    ,
        ( "resumed"
        , \obj -> (\a b -> OfWorkgraph (Resumed a b)) <$> childOf obj <*> childTaskRefOf obj
        )
    ,
        ( "gone"
        , \obj -> (\a b -> OfWorkgraph (Gone a b)) <$> childOf obj <*> goneOf obj
        )
    ,
        ( "handed_back"
        , \obj ->
            (\a b c -> OfWorkgraph (HandedBack a b c))
                <$> childOf obj
                <*> childTaskRefOf obj
                <*> saidOf obj
        )
    ,
        ( "task"
        , \obj ->
            (\a b -> OfWorkgraph (TaskMoved a b))
                <$> taskRefOf obj
                <*> (obj .: "state" >>= taskStateOf)
        )
    ,
        ( "held"
        , \obj -> (\a b -> OfWorkgraph (Held a b)) <$> taskRefOf obj <*> urlOf obj
        )
    ,
        ( "acted"
        , \obj -> (\a b -> OfWorkgraph (ActedOn a b)) <$> taskRefOf obj <*> urlOf obj
        )
    ,
        ( "task_added"
        , \obj ->
            (\a b -> OfWorkgraph (TaskAdded a b))
                <$> breakdownSeqOf obj
                <*> (obj .: "task" >>= Artifact.taskOf)
        )
    ,
        ( "task_changed"
        , \obj ->
            (\a b -> OfWorkgraph (TaskChanged a b))
                <$> breakdownSeqOf obj
                <*> (obj .: "task" >>= Artifact.taskOf)
        )
    , ("task_dropped", fmap (OfWorkgraph . TaskDropped) . taskRefOf)
    , ("restarted", \_ -> pure (OfEngine Restarted))
    ,
        ( "worker_handed_back"
        , \obj ->
            (\a b -> OfEngine (WorkerHandedBack a b)) . AgentRole
                <$> obj .: "role"
                <*> oneLineAt "line" obj
        )
    , ("agent_ended", \obj -> OfEngine . AgentEnded . AgentId <$> obj .: "agent")
    ,
        ( "voided"
        , \obj ->
            (\a b -> OfEngine (Voided a b))
                <$> (obj .: "seq" >>= ijsonNatural)
                <*> obj .: "reason"
        )
    ,
        ( "worktree_moved"
        , \obj ->
            (\a b -> OfEngine (WorktreeMoved a b))
                <$> (obj .: "worktree" >>= pathOf)
                <*> repoOf obj
        )
    ,
        ( "artifact"
        , \obj ->
            (\a b c d e -> OfNote (ArtifactLogged a b c d e))
                <$> artifactOf obj
                <*> (obj .:? "derived_from" >>= traverse ijsonNatural)
                <*> (obj .:? "span" >>= traverse spanIdOf)
                <*> labelsOf obj
                <*> tierOf obj
        )
    ,
        ( "note"
        , \obj ->
            (\a b c d -> OfNote (Noted a b c d))
                <$> obj .: "topic"
                <*> obj .: "text"
                <*> labelsOf obj
                <*> tierOf obj
        )
    ,
        ( "retiered"
        , \obj ->
            (\a b -> OfNote (Retiered a b))
                <$> (obj .: "target" >>= ijsonNatural)
                <*> (obj .: "tier" >>= tierNamed)
        )
    ,
        ( "handover"
        , \obj ->
            HandedOver
                <$> ( Handover
                        <$> (obj .: "reason" >>= named "handover reason" (parseByName handoverReasonText))
                        <*> verbatimAt "summary" obj
                        <*> (obj .: "next_steps" >>= traverse (named "verbatim words" parseVerbatim))
                    )
        )
    ,
        ( "session_started"
        , \obj ->
            OfEngine . SessionStarted
                <$> ( Session
                        <$> (obj .: "harness" >>= named "harness" parseHarness)
                        <*> (obj .:? "transcript_path" >>= traverse pathOf)
                        <*> (obj .:? "launch_dir" >>= traverse pathOf)
                        <*> ( obj .:? "agent"
                                >>= \agent -> obj .: "source" >>= named "source" (parseTrigger (AgentId <$> agent))
                            )
                        <*> modelOf obj
                    )
        )
    ,
        ( "gap_fix_proposed"
        , \obj -> (\a b -> OfGap (GapMoved a b)) <$> gapSeq obj <*> (Propose <$> prUri obj)
        )
    ,
        ( "gap_fixed"
        , \obj ->
            (\a b -> OfGap (GapMoved a b)) <$> gapSeq obj <*> (Close . Fixed <$> prUri obj)
        )
    ,
        ( "gap_wont_fix"
        , \obj ->
            (\a b -> OfGap (GapMoved a b))
                <$> gapSeq obj
                <*> (Close . WontFix <$> oneLineAt "reason" obj)
        )
    ,
        ( "gap_sourced"
        , \obj ->
            (\a b -> OfGap (GapSourced a b))
                <$> gapSeq obj
                <*> (obj .: "source" >>= gapSourceOf)
        )
    ,
        ( "gap_same"
        , \obj ->
            (\a b -> OfGap (GapSame a b))
                <$> gapSeq obj
                <*> (obj .: "root" >>= named "root, <run>:<seq>" parseEventRef)
        )
    , -- A line without a family, as every line before families, is its role's own.

        ( "span_started"
        , \obj -> do
            role <- AgentRole <$> obj .: "agent_role"
            family <- maybe role AgentRole <$> obj .:? "agent_family"
            OfEngine . SpanStarted
                <$> ( SpanStart role family
                        <$> (obj .: "harness" >>= named "harness" parseHarness)
                        <*> obj .: "brief"
                        <*> (obj .:? "parent_span" >>= traverse spanIdOf)
                        <*> modelOf obj
                        <*> (fmap StateName <$> obj .:? "step")
                        <*> checkoutOf obj
                        <*> (maybe Fresh Continues <$> (obj .:? "continues" >>= traverse spanIdOf))
                    )
        )
    ,
        ( "span_ended"
        , \obj ->
            (\a b c d -> OfEngine (SpanEnded a b c d))
                <$> (obj .: "span" >>= spanIdOf)
                <*> endingOf obj
                <*> responseOf obj
                <*> ( obj .:? "head_revision"
                        >>= traverse (named "head revision" (Field.decode Field.sha))
                    )
        )
    ,
        ( "span_bound"
        , \obj ->
            (\a b -> OfEngine (SpanBound a b))
                <$> (obj .: "span" >>= spanIdOf)
                <*> (AgentId <$> obj .: "agent")
        )
    ,
        ( "epic_opened"
        , \obj ->
            (\a b -> OfWorkgraph (EpicMoved a b))
                <$> epicOf obj
                <*> ( Opens
                        <$> (obj .: "repo" >>= named "repo" parseRepo)
                        <*> (Branch <$> obj .: "branch")
                    )
        )
    ,
        ( "epic_ready"
        , \obj ->
            (\a b -> OfWorkgraph (EpicMoved a b))
                <$> epicOf obj
                <*> (Readies . Url <$> obj .: "pr_url")
        )
    ,
        ( "epic_merged"
        , \obj -> (\a b -> OfWorkgraph (EpicMoved a b)) <$> epicOf obj <*> pure Merges
        )
    ,
        ( "task_head"
        , \obj ->
            (\a b -> OfWorkgraph (TaskHead a b))
                <$> taskRefOf obj
                <*> headShaAt obj
        )
    ,
        ( "task_base_changed"
        , \obj ->
            (\a b c d -> OfWorkgraph (TaskBaseChanged a b c d))
                <$> taskRefOf obj
                <*> (obj .: "base" >>= Artifact.baseOf)
                <*> (obj .: "reason" >>= named "reason" Artifact.parseNonBlank)
                <*> (maybe DepsKept (DepsSet . Set.fromList . map TaskId) <$> obj .:? "deps")
        )
    ,
        ( "instructed"
        , \obj ->
            (\a b -> OfNote (Instructed a b))
                <$> instructionOf obj
                <*> (obj .:? "replaces" >>= traverse ijsonNatural)
        )
    ,
        ( "launched"
        , \obj ->
            OfEngine . Launched
                <$> ( AgentLaunch
                        <$> (obj .: "repo" >>= named "repo" parseRepo)
                        <*> (obj .: "worktree" >>= pathOf)
                        <*> (Branch <$> obj .: "branch")
                        <*> nonBlankAt "title" obj
                        <*> sessionAt obj
                    )
        )
    ,
        ( "user_needed"
        , \obj ->
            OfQuestion . UserNeeded
                <$> ( Need
                        <$> nonBlankAt "text" obj
                        <*> (Set.fromList <$> (obj .: "blocks" >>= traverse (withObject "block" taskRefOf)))
                        <*> (obj .:? "url" >>= traverse (named "absolute URI" parseUri))
                    )
        )
    ,
        ( "user_needed_done"
        , \obj ->
            (\a b -> OfQuestion (UserNeededDone a b))
                <$> (obj .: "need" >>= ijsonNatural)
                <*> (obj .:? "note" >>= traverse (named "note" Artifact.parseNonBlank))
        )
    ,
        ( "stopgap_set"
        , \obj ->
            (\a b c -> OfNote (StopgapSet a b c))
                <$> stopgapAtOf obj
                <*> (obj .: "value" >>= either (fail . show) pure . ijsonOf)
                <*> nonBlankAt "reason" obj
        )
    ,
        ( "stopgap_unset"
        , \obj ->
            (\a b -> OfNote (StopgapUnset a b))
                <$> stopgapAtOf obj
                <*> nonBlankAt "reason" obj
        )
    , ("slice_added", fmap (OfWorkgraph . SliceAdded) . sliceOf)
    , ("slice_changed", fmap (OfWorkgraph . SliceChanged) . sliceOf)
    , ("slice_dropped", fmap (OfWorkgraph . SliceDropped) . sliceIdAt)
    ,
        ( "slice_spawned"
        , \obj ->
            (\a b -> OfWorkgraph (SliceMoved a b))
                <$> sliceIdAt obj
                <*> (WorkerSent <$> (obj .: "version" >>= ijsonNatural))
        )
    ,
        ( "slice_stopped"
        , \obj ->
            (\a b -> OfWorkgraph (SliceMoved a b)) <$> sliceIdAt obj <*> pure WorkerStopped
        )
    ,
        ( "slice_handed_back"
        , \obj ->
            (\a b -> OfWorkgraph (SliceMoved a b))
                <$> sliceIdAt obj
                <*> ( WorkerEnded
                        <$> (obj .: "version" >>= ijsonNatural)
                        <*> (obj .: "ending" >>= named "slice ending" (parseByName sliceEndingText))
                        <*> touchedOf obj
                    )
        )
    ,
        ( "slice_merged"
        , \obj ->
            (\a b -> OfWorkgraph (SliceMoved a b))
                <$> sliceIdAt obj
                <*> ( SliceMerged
                        <$> headShaAt obj
                        <*> lineCountsIn obj
                    )
        )
    ,
        ( "slice_worktree"
        , \obj ->
            (\a b -> OfWorkgraph (SliceMoved a b))
                <$> sliceIdAt obj
                <*> (WorktreeCut <$> (obj .: "worktree" >>= pathOf))
        )
    ,
        ( "requirement_added"
        , \obj ->
            (\a b -> OfRequirement (RequirementAdded a b))
                <$> requirementIdAt obj
                <*> ( Requirement.Requirement
                        <$> ( obj .: "source"
                                >>= named "requirement source" (parseByName Requirement.sourceText)
                            )
                        <*> nonBlankAt "text" obj
                    )
        )
    ,
        ( "requirement_changed"
        , \obj ->
            (\a b -> OfRequirement (RequirementChanged a b))
                <$> requirementIdAt obj
                <*> nonBlankAt "text" obj
        )
    ,
        ( "requirement_dropped"
        , fmap (OfRequirement . RequirementDropped) . requirementIdAt
        )
    , {- The @feedback@ shape changes v1 in place, as @refused@'s @code@ does:
      no store with the older shape shipped.
      -}

        ( "feedback"
        , \obj ->
            (\a b -> OfFeedback (FedBack a b))
                <$> (obj .: "sentiment" >>= named "sentiment" (parseByName sentimentText))
                <*> nonBlankAt "text" obj
        )
    , {- @after@ is retired (v2, #838) with the shards' second wave. Old rows
      still hold it, so the key never comes back with another meaning.
      -}

        ( "reviewer_planted"
        , \obj ->
            OfReview . ReviewerPlanted
                <$> (Placed <$> reviewerOf obj <*> shardRefAt obj)
        )
    , ("reviewer_dropped", fmap (OfReview . ReviewerDropped) . slotAt)
    ,
        ( "reviewer_spawned"
        , \obj -> (\a b -> OfReview (ReviewerMoved a b)) <$> slotAt obj <*> pure ReviewerSent
        )
    ,
        ( "reviewer_stopped"
        , \obj ->
            (\a b -> OfReview (ReviewerMoved a b)) <$> slotAt obj <*> pure ReviewerStopped
        )
    ,
        ( "reviewer_handed_back"
        , \obj ->
            (\a b -> OfReview (ReviewerMoved a b))
                <$> slotAt obj
                <*> (ReviewerHandedBack <$> toldOf obj <*> obj .:? "handback")
        )
    ,
        ( "gathered"
        , \obj ->
            (\a b -> OfReview (ReviewGathered a b))
                <$> (obj .: "origin" >>= named "source origin" (parseByName sourceOriginText))
                <*> sourceOf obj
        )
    ,
        ( "causes_listed"
        , \obj ->
            OfReview . CausesListed
                <$> ( Cause.Listing
                        <$> (obj .: "causes" >>= traverse (named "cause title" Artifact.parseNonBlank))
                        <*> obj .: "silent"
                    )
        )
    ,
        ( "cause_owned"
        , \obj ->
            (\a b -> OfReview (CauseOwned a b))
                <$> (obj .: "cause" >>= named "cause id, C<n>" Cause.parseCauseId)
                <*> ( obj .:? "settled" >>= \case
                        Just why -> Cause.Settled <$> named "settled why" Artifact.parseNonBlank why
                        Nothing ->
                            slotAt obj
                                >>= maybe
                                    (fail "a cause's owner is a lane's slot, never a group's")
                                    (pure . Cause.OwnedBy)
                                    . Cause.laneSlot
                    )
        )
    , -- @after@ is retired here too, as on @reviewer_planted@.

        ( "shard"
        , \obj ->
            OfReview . ShardPlanned
                <$> ( Shard
                        <$> (obj .: "shard" >>= shardIdNamed)
                        <*> nonBlankAt "title" obj
                        <*> nonBlankAt "why" obj
                        <*> (obj .: "assigned" >>= traverse pathNamed)
                        <*> (obj .: "context" >>= traverse pathNamed)
                        <*> (obj .:? "ports" .!= [] >>= traverse pathNamed)
                        <*> shardScopeOf obj
                    )
        )
    ,
        ( "shard_dropped"
        , \obj -> OfReview . ShardDropped <$> (obj .: "shard" >>= shardIdNamed)
        )
    ,
        ( "file_deferred"
        , \obj ->
            (\a b -> OfReview (FileDeferred a b))
                <$> (obj .: "path" >>= pathNamed)
                <*> nonBlankAt "reason" obj
        )
    ,
        ( "file_reviewed"
        , \obj ->
            (\a b c -> OfReview (FileReviewed a b c))
                <$> reviewerIdAt obj
                <*> shardRefAt obj
                <*> (obj .: "path" >>= pathNamed)
        )
    ,
        ( "finding"
        , \obj -> do
            finding <-
                Review.Finding
                    <$> findingIdAt obj
                    <*> locationAt obj
                    <*> findingSeverityAt obj
                    <*> nonBlankAt "title" obj
                    <*> nonBlankAt "why" obj
                    <*> nonBlankAt "fix" obj
                    <*> exposureAt obj
            (\a b -> OfReview (FindingRaised a b))
                <$> raiseAt finding.id obj
                <*> pure finding
        )
    ,
        ( "concern_dropped"
        , \obj ->
            (\a b -> OfReview (ConcernDropped a b))
                <$> (obj .: "concern" >>= concernIdNamed)
                <*> ( dropReasonAt obj >>= \case
                        Review.Discarded discard -> pure discard
                        Review.Fixed -> fail "a concern is dropped as a new finding is, never fixed"
                        Review.Refuted -> fail "a concern is dropped as a new finding is, never refuted"
                    )
        )
    ,
        ( "triaged"
        , \obj ->
            (\a b -> OfReview (FindingTriaged a b))
                <$> findingIdAt obj
                <*> ( obj .: "decision" >>= named "decision" (parseByName Review.decisionCaseText) >>= \case
                        Review.KeptCase -> Review.Kept <$> findingSeverityAt obj <*> categoryAt obj
                        Review.DroppedCase -> Review.Dropped <$> dropReasonAt obj
                    )
        )
    ,
        ( "verified"
        , \obj ->
            (\a b -> OfReview (FindingVerified a b))
                <$> findingIdAt obj
                <*> verificationAt obj
        )
    ,
        ( "verifier_planted"
        , \obj ->
            (\a b -> OfReview (VerifierPlanted a b))
                <$> (obj .: "group" >>= verifierGroupOf)
                <*> findingIdsAt obj
        )
    , ("verifiers_past_cap", fmap (OfReview . VerifiersPastCap) . findingIdsAt)
    ,
        ( "requirement_judged"
        , \obj ->
            (\a b c d -> OfReview (RequirementJudged a b c d))
                <$> slotAt obj
                <*> requirementIdAt obj
                <*> (obj .: "judgement" >>= named "judgement" (parseByName Artifact.judgementName))
                <*> nonBlankAt "reason" obj
        )
    ,
        ( "agent_error"
        , \obj ->
            fmap Observed $
                AgentErrored . maybe Main (AgentKey . AgentId)
                    <$> obj .:? "agent"
                    <*> (obj .: "error_type" >>= named "error type" (parseByName errorKindText))
                    <*> obj .: "detail"
        )
    ,
        ( "session_ended"
        , \obj ->
            fmap Observed $
                SessionEnded
                    <$> ( obj .: "reason"
                            >>= named "session end reason" (parseByName sessionEndReasonText)
                        )
                    <*> (obj .:? "context_peak_tokens" >>= traverse ijsonNatural)
        )
    , ("watchdog_wait", fmap (Observed . WatchdogWaited) . watchdogWaitOf)
    ,
        ( "wake_armed"
        , \obj -> Observed . WakeArmed . Quiet <$> (obj .: "after_seconds" >>= ijsonNatural)
        )
    ,
        ( "wake_checked"
        , \obj ->
            fmap Observed $
                WakeChecked
                    <$> ( obj .: "decision" >>= \case
                            "woke" ->
                                Woke
                                    <$> (obj .: "reason" >>= named "wake reason" (parseByName wakeReasonText))
                            "slept" ->
                                Slept
                                    <$> (obj .: "reason" >>= named "sleep reason" (parseByName sleepReasonText))
                            other -> unknownCase "wake decision" other
                        )
                    <*> (Quiet <$> (obj .: "quiet_seconds" >>= ijsonNatural))
        )
    , ("handover_context", fmap (Observed . HandoverContext) . inputTokensAt)
    , ("resume_context", fmap (Observed . ResumeContext) . inputTokensAt)
    ,
        ( "item_loaded"
        , \obj ->
            fmap Observed $
                ItemLoaded
                    <$> (obj .: "seq" >>= ijsonNatural)
                    <*> tokensAt obj
        )
    ,
        ( "handback_refused"
        , \obj ->
            fmap Observed $
                HandbackRefused . maybe Main (AgentKey . AgentId)
                    <$> obj .:? "agent"
                    <*> (AgentRole <$> obj .: "role")
                    <*> (obj .:? "span" >>= traverse spanIdOf)
                    <*> handbackRefusalOf obj
                    <*> obj .: "handback"
        )
    ,
        ( "handback_repaired"
        , \obj ->
            fmap Observed $
                HandbackRepaired . AgentRole
                    <$> obj .: "role"
                    <*> findingIdAt obj
                    <*> repairOf obj
        )
    , ("hard_stop_crossed", fmap (SelfResumed . HardStopCrossed) . tokensAt)
    , ("drain_started", fmap (SelfResumed . DrainStarted) . tokensAt)
    ,
        ( "spawn_refused"
        , \obj ->
            fmap SelfResumed $
                SpawnRefused . fmap AgentRole
                    <$> obj .:? "role"
                    <*> (obj .: "reason" >>= named "spawn refusal" (parseByName spawnRefusalText))
        )
    , ("drain_finished", \_ -> pure (SelfResumed DrainFinished))
    ,
        ( "successor_launched"
        , \obj ->
            fmap SelfResumed $
                SuccessorLaunched
                    <$> ( Launch
                            <$> ( Successor
                                    <$> nonBlankAt "session_name" obj
                                    <*> nonBlankAt "tmux_session" obj
                                    <*> nonBlankAt "platform" obj
                                )
                            <*> (obj .: "restart" >>= ijsonNatural)
                        )
        )
    ,
        ( "relay_refused"
        , \obj ->
            SelfResumed . RelayRefused
                <$> (obj .: "reason" >>= named "relay refusal" (parseByName relayRefusalText))
        )
    , ("predecessor_ended", \_ -> pure (SelfResumed PredecessorEnded))
    , ("revived", \_ -> pure (SelfResumed Revived))
    , ("items_shown", fmap (Chief . Chief.ItemsShown) . shownAt)
    ,
        ( "chief_acted"
        , fmap (Chief . Chief.Acted) . actOf
        )
    ]

gapSeq :: Object -> Parser Natural
gapSeq obj = obj .: "gap" >>= ijsonNatural

nonBlankAt :: Aeson.Key -> Object -> Parser Artifact.NonBlank
nonBlankAt key obj = obj .: key >>= named "non-blank line" Artifact.parseNonBlank

prUri :: Object -> Parser Uri
prUri obj = obj .: "pr_url" >>= named "absolute URI" parseUri

headShaAt :: Object -> Parser Sha
headShaAt obj = obj .: "head_sha" >>= headShaNamed

-- | The commit, when the row names one.
headShaIn :: Object -> Parser (Maybe Sha)
headShaIn obj = obj .:? "head_sha" >>= traverse headShaNamed

headShaNamed :: Text -> Parser Sha
headShaNamed = named "head sha" (Field.decode Field.sha)

sessionAt :: Object -> Parser SessionId
sessionAt obj = obj .: "session_id" >>= named "session" (Field.decode Field.session)

tokensAt :: Object -> Parser Tokens
tokensAt obj = Tokens <$> (obj .: "tokens" >>= ijsonNatural)

inputTokensAt :: Object -> Parser Tokens
inputTokensAt obj = Tokens <$> (obj .: "input_tokens" >>= ijsonNatural)

{- | Keyed by the event names the layers give each outcome, so a renamed
outcome changes the wire with it. A step inside a scope logs its outcome
under the qualified name, @security/review.rows@.
-}
outcomeParsers :: Map Text (Object -> Parser AnyOutcome)
outcomeParsers = Map.fromList (map (first eventText) (outcomeDecoders <> drawnDecoders))

spanIdOf :: Natural -> Parser SpanId
spanIdOf n = SpanId <$> ijsonNatural n

{- | How a span ended, as OpenTelemetry's status and the kernel's token: only
@ok@ with a token ('toldData') and the hand-back, or @error@ with its type
and neither.
Any other pair is refused, so a wrong row reads as 'Unknown'. A closing
message is an optional @final_message@ beside the @error@: a reader that
knows no such key still reads no hand-back (Must-Ignore, RFC 7493).
-}
endingData :: SpanEnding -> Series
endingData = \case
    WithHandback told handback ->
        "status_code" .= ("ok" :: Text)
            <> toldData told
            <> "handback" .= handback
    NoHandback message ->
        "status_code" .= ("error" :: Text)
            <> "error_type" .= ("no_handback" :: Text)
            <> foldMap ("final_message" .=) message

endingOf :: Object -> Parser SpanEnding
endingOf obj =
    obj .: "status_code" >>= \case
        "ok" ->
            absent "error_type"
                *> absent "final_message"
                *> (WithHandback <$> toldOf obj <*> obj .: "handback")
        "error" ->
            absent "handback_token"
                *> absent "handback_error"
                *> absent "handback"
                *> ( obj .: "error_type" >>= \case
                        "no_handback" -> NoHandback <$> obj .:? "final_message"
                        other -> unknownCase "error type" other
                   )
        other -> unknownCase "status code" other
  where
    absent :: Aeson.Key -> Parser ()
    absent key =
        (obj .:? key :: Parser (Maybe Value)) >>= \case
            Nothing -> pure ()
            Just _ -> fail (show key <> " has no place beside this status_code")

{- | A finding's place: @location@ is @path@ or @path:start@, as every kernel
reads it, and a range of more than one line adds its end as @end_line@, a
new optional key, so an older kernel still reads the event, at its start.
-}
locationData :: Review.Location -> Series
locationData = \case
    Review.InFile path -> "location" .= Review.pathText path
    Review.AtLines path lines' ->
        "location"
            .= Review.locationText (Review.atLine path (Review.linesStart lines'))
            <> foldMap (("end_line" .=) . Review.lineNumber) (Review.rangeEnd lines')

-- | Strict: an @end_line@ only on a line, and past it.
locationAt :: Object -> Parser Review.Location
locationAt obj = do
    location <-
        obj .: "location" >>= named "location, path[:line]" Review.parseLocation
    obj .:? "end_line" >>= \case
        Nothing -> pure location
        Just n -> case (location, Review.lineFrom n) of
            (Review.AtLines path lines', Just end)
                | end > Review.linesStart lines' ->
                    pure (Review.AtLines path (Review.spanning (Review.linesStart lines') end))
            _ -> fail "\"end_line\" is a line past the location's own"

{- | A hand-back as its end event tells it: the token, beside it what the
kernel did not read as @handback_concern@, or in an older log the finding
bullets it dropped as @handback_dropped@, either not empty, and for a
rejected one @failed@ with the reason as @handback_error@. An event logged
before the kernel rejected or dropped any has none of these and reads as
told. At most one of the three keys: @handback_error@ is refused beside any
token but @failed@, so a ready hand-back never carries an error.
-}
toldData :: Told -> Series
toldData = \case
    Told word -> "handback_token" .= tokenWordName word
    Concerned word concern ->
        "handback_token" .= tokenWordName word
            <> "handback_concern" .= concernItems concern
    Trimmed word dropped ->
        "handback_token" .= tokenWordName word <> "handback_dropped" .= dropped
    Rejected reason ->
        "handback_token" .= tokenWordName FailedWord
            <> "handback_error" .= Artifact.nonBlankText reason

toldOf :: Object -> Parser Told
toldOf obj = do
    word <-
        obj .: "handback_token" >>= named "handback token" (parseByName tokenWordName)
    concern <- obj .:? "handback_concern"
    dropped <- obj .:? "handback_dropped"
    error' <- obj .:? "handback_error"
    case (concern, dropped, error') of
        (Nothing, Nothing, Nothing) -> pure (Told word)
        (Just items, Nothing, Nothing) -> pure (Concerned word (Concern items))
        (Nothing, Just bullets, Nothing) -> pure (Trimmed word bullets)
        (Nothing, Nothing, Just reason) -> rejected word reason
        _ ->
            fail
                "at most one of \"handback_concern\", \"handback_dropped\" and \"handback_error\""
  where
    rejected word reason = case word of
        FailedWord -> Rejected <$> named "handback error" Artifact.parseNonBlank reason
        ReadyWord -> besideToken word
        NeedsDecisionWord -> besideToken word
        AwaitWord -> besideToken word
        BlockedWord -> besideToken word
    besideToken word =
        fail
            ( "\"handback_error\" has no place beside the handback token "
                <> show (tokenWordName word)
            )

{- | An observation's payload: the main agent is the one with no @agent@
key, as a hook names no id for it.
-}
observationData :: Observation -> Series
observationData = \case
    AgentErrored agent kind detail ->
        agentData agent <> "error_type" .= errorKindText kind <> "detail" .= detail
    SessionEnded reason peak ->
        "reason" .= sessionEndReasonText reason
            <> foldMap ("context_peak_tokens" .=) peak
    WatchdogWaited wait -> watchdogWaitData wait
    WakeArmed after -> "after_seconds" .= after.quietSeconds
    WakeChecked decision quiet ->
        "decision" .= decisionText decision
            <> "reason" .= decisionReasonText decision
            <> "quiet_seconds" .= quiet.quietSeconds
    HandoverContext tokens -> "input_tokens" .= tokens.tokenCount
    ResumeContext tokens -> "input_tokens" .= tokens.tokenCount
    ItemLoaded item tokens -> "seq" .= item <> "tokens" .= tokens.tokenCount
    HandbackRefused agent (AgentRole role) refusedSpan refusal handback ->
        agentData agent
            <> "role" .= role
            <> foldMap (("span" .=) . (.spanSeq)) refusedSpan
            <> handbackRefusalData refusal
            <> "handback" .= handback
    HandbackRepaired (AgentRole role) finding repair ->
        "role" .= role <> findingIdData finding <> repairData repair
  where
    agentData = \case
        Main -> mempty
        AgentKey agent -> "agent" .= agent.agentIdText

{- | Why a hand-back was refused: its stable code as OpenTelemetry's
@error.type@, and the case's own fields.
-}
handbackRefusalData :: HandbackRefusal.Refusal -> Series
handbackRefusalData refusal =
    "error_type" .= refusalCaseText (refusalCase refusal) <> case refusal of
        HandbackRefusal.NoToken -> mempty
        HandbackRefusal.NoArea name -> "name" .= name
        HandbackRefusal.NoSimplified head' ->
            foldMap (("head_sha" .=) . Field.encode Field.sha) head'
        HandbackRefusal.NotAwaitable awaited ofRun ->
            "awaited" .= awaited <> foldMap (("run" .=) . runIdText) ofRun
        HandbackRefusal.Why why -> "detail" .= why

handbackRefusalOf :: Object -> Parser HandbackRefusal.Refusal
handbackRefusalOf obj =
    obj .: "error_type" >>= named "handback refusal" (parseByName refusalCaseText) >>= \case
        NoTokenCase -> pure HandbackRefusal.NoToken
        NoAreaCase -> HandbackRefusal.NoArea <$> obj .: "name"
        NoSimplifiedCase ->
            HandbackRefusal.NoSimplified
                <$> headShaIn obj
        NotAwaitableCase ->
            HandbackRefusal.NotAwaitable
                <$> obj .: "awaited"
                <*> (obj .:? "run" >>= traverse runIdOf)
        WhyCase -> HandbackRefusal.Why <$> obj .: "detail"

-- | What the kernel repaired to read a finding: its case under @repair@, and the case's own fields.
repairData :: Repair -> Series
repairData repair =
    "repair" .= repairCaseText (repairCase repair) <> case repair of
        PlaceReread place -> "place" .= place
        PlaceUnread place -> "place" .= place
        ExposureUnread word -> "word" .= word
        VerdictReread line -> "line" .= line

repairOf :: Object -> Parser Repair
repairOf obj =
    obj .: "repair" >>= named "repair" (parseByName repairCaseText) >>= \case
        PlaceRereadCase -> PlaceReread <$> obj .: "place"
        PlaceUnreadCase -> PlaceUnread <$> obj .: "place"
        ExposureUnreadCase -> ExposureUnread <$> obj .: "word"
        VerdictRereadCase -> VerdictReread <$> obj .: "line"

-- | A self-resume step's payload ('Processes.Handover.Data.Stored.SelfResume').
selfResumeData :: SelfResume -> Series
selfResumeData = \case
    HardStopCrossed tokens -> "tokens" .= tokens.tokenCount
    DrainStarted tokens -> "tokens" .= tokens.tokenCount
    SpawnRefused role why ->
        foldMap (\(AgentRole spawned) -> "role" .= spawned) role
            <> "reason" .= spawnRefusalText why
    DrainFinished -> mempty
    SuccessorLaunched launch ->
        "session_name" .= Artifact.nonBlankText launch.successor.name
            <> "tmux_session" .= Artifact.nonBlankText launch.successor.tmux
            <> "platform" .= Artifact.nonBlankText launch.successor.platform
            <> "restart" .= launch.restart
    RelayRefused why -> "reason" .= relayRefusalText why
    PredecessorEnded -> mempty
    Revived -> mempty

-- | A line of chief's inbox ('Processes.Chief.Data.Stored.Event').
chiefEventData :: Chief.ChiefEvent -> Series
chiefEventData = \case
    Chief.ItemsShown items -> pair "items" (list shownData (toList items))
    Chief.Acted act -> actData act

-- | An act: its name under @act@, its items under @items@, a deed's own data beside them.
actData :: Chief.Act -> Series
actData act =
    "act" .= Chief.actCaseText (Chief.actCase act)
        <> "items"
            .= map (\(Chief.ItemKey key) -> Field.encode Field.digest key) (Chief.actItems act)
        <> case act of
            Chief.Marked _ _ -> mempty
            Chief.Did deed _ -> deedData deed

deedData :: Chief.Deed -> Series
deedData = \case
    Chief.Answered given ->
        qidData given.qid
            <> "question" .= oneLineText given.question
            <> replyData given.reply
            <> "line" .= eventRefText given.line
            <> pair "by" (answerByEncoding given.by)
    Chief.Told to text -> receiverData to <> "text" .= verbatimText text
    Chief.Merged url sha -> "pr_url" .= urlText url <> "sha" .= Field.encode Field.sha sha
    Chief.Archived run session -> runSessionData run session
    Chief.Revived run session -> runSessionData run session
    Chief.IssueClosed url -> "issue_url" .= urlText url
  where
    runSessionData run session =
        "run" .= runIdText run <> "session_id" .= Field.encode Field.session session
    receiverData = \case
        Chief.LeadOf run address -> "run" .= runIdText run <> "address" .= address.addressText
        Chief.SentTo to -> "to" .= to.recipientText
    answerByEncoding =
        pairs . \case
            Chief.UsersWords -> tag "user"
            Chief.ChiefsProof -> tag "proof"
            Chief.PlanPermission plan ->
                tag "plan_permission"
                    <> "path" .= absPathText plan.path
                    <> "sha256" .= sha256Text plan.sha256

actOf :: Object -> Parser Chief.Act
actOf obj =
    obj .: "act" >>= named "act" (parseByName Chief.actCaseText) >>= \case
        Chief.SeenCase -> marked Chief.Seen
        Chief.TakenCase -> marked Chief.Taken
        Chief.RoundStartedCase -> marked Chief.RoundStarted
        Chief.AnsweredCase -> did (Chief.Answered <$> answerGiven)
        Chief.ToldCase -> did (Chief.Told <$> receiver <*> verbatimAt "text" obj)
        Chief.MergedCase ->
            did
                ( Chief.Merged
                    <$> url "pr_url"
                    <*> (obj .: "sha" >>= named "sha" (Field.decode Field.sha))
                )
        Chief.ArchivedCase -> did (Chief.Archived <$> run <*> session)
        Chief.RevivedCase -> did (Chief.Revived <$> run <*> session)
        Chief.IssueClosedCase -> did (Chief.IssueClosed <$> url "issue_url")
  where
    marked mark = Chief.Marked mark <$> (obj .: "items" >>= traverse itemKeyOf)
    did deed = Chief.Did <$> deed <*> (obj .: "items" >>= traverse itemKeyOf)
    run = obj .: "run" >>= runIdOf
    session = sessionAt obj
    url key = Url <$> obj .: key
    receiver =
        obj .:? "to"
            >>= maybe
                (Chief.LeadOf <$> run <*> (Chief.Address <$> obj .: "address"))
                (pure . Chief.SentTo . Chief.Recipient)
    answerGiven =
        Chief.AnswerGiven
            <$> qidOf obj
            <*> oneLineAt "question" obj
            <*> replyOf obj
            <*> (obj .: "line" >>= named "line, <run>:<seq>" parseEventRef)
            <*> (obj .: "by" >>= answerBy)
    answerBy = tagged "answer's giver" $ \by -> \case
        "user" -> pure Chief.UsersWords
        "proof" -> pure Chief.ChiefsProof
        "plan_permission" -> Chief.PlanPermission <$> planFileAt "path" "sha256" by
        other -> unknownCase "answer's giver" other

planFileAt :: Aeson.Key -> Aeson.Key -> Object -> Parser Chief.PlanFile
planFileAt path sha obj =
    Chief.PlanFile
        <$> (obj .: path >>= pathOf)
        <*> (obj .: sha >>= named "sha256" parseSha256)

itemKeyOf :: Text -> Parser Chief.ItemKey
itemKeyOf = fmap Chief.ItemKey . named "item key" (Field.decode Field.digest)

shownData :: Chief.Shown -> Encoding
shownData (Chief.Shown (Chief.ItemKey key) about run pr) =
    pairs $
        "key" .= Field.encode Field.digest key
            <> "about" .= about
            <> foldMap (("run" .=) . Field.encode Field.runId) run
            <> foldMap (("pr_url" .=) . urlText) pr

shownAt :: Object -> Parser (NonEmpty Chief.Shown)
shownAt obj = obj .: "items" >>= traverse shown
  where
    shown item =
        Chief.Shown
            <$> (item .: "key" >>= itemKeyOf)
            <*> item .: "about"
            <*> (item .:? "run" >>= traverse (named "run id" (Field.decode Field.runId)))
            <*> (fmap Url <$> item .:? "pr_url")

-- | A stop, and a child's hand-back that ended so: its reason, as spelled, and its detail.
stopData :: (reason -> Text) -> Stop reason -> Series
stopData spell stop = "reason" .= spell stop.reason <> "detail" .= stop.why

stopOf ::
    (Bounded reason, Enum reason) =>
    (reason -> Text) -> Object -> Parser (Stop reason)
stopOf spell obj =
    Stop
        <$> (obj .: "reason" >>= named "stop reason" (parseByName spell))
        <*> obj .: "detail"

childOf :: Object -> Parser RunId
childOf obj = obj .: "child" >>= runIdOf

epicOf :: Object -> Parser EpicName
epicOf obj = obj .: "epic" >>= named "epic name" Artifact.parseEpicName

taskOf :: Object -> Parser TaskId
taskOf obj = TaskId <$> obj .: "task"

-- | A task by its identity: its id under @task@, beside its breakdown's seq.
taskRefData :: TaskRef -> Series
taskRefData ref = "task" .= taskIdText ref.task <> "breakdown" .= ref.breakdown

taskRefOf :: Object -> Parser TaskRef
taskRefOf obj = TaskRef <$> taskOf obj <*> breakdownSeqOf obj

{- | Kept dependencies write no key, so a row from before the key reads as
kept; set ones write the list, @[]@ for none, never null (decision 2).
-}
depsData :: DepsEdit -> Series
depsData = \case
    DepsKept -> mempty
    DepsSet deps -> "deps" .= map taskIdText (Set.toList deps)

{- | The areas a slice's worker touched: none writes no @touches@ key, so a
row from before the key reads as none.
-}
touchedData :: Set Area -> Series
touchedData touches
    | Set.null touches = mempty
    | otherwise = "touches" .= map areaName (Set.toList touches)

touchedOf :: Object -> Parser (Set Area)
touchedOf obj =
    maybe Set.empty Set.fromList
        <$> (obj .:? "touches" >>= traverse (traverse (named "area" (parseByName areaName))))

{- | A slice, flat: its id under @slice@, as every slice event names it. A
build slice writes no @rows@ key, so a row from before the key reads as one.
-}
sliceData :: Slice -> Series
sliceData slice =
    "slice" .= sliceIdText slice.id
        <> "deps" .= map sliceIdText slice.deps
        <> "brief" .= Artifact.nonBlankText slice.brief
        <> case slice.job of
            Builds -> mempty
            Fixes problems -> pair "rows" (list problemEncoding (toList problems))

sliceOf :: Object -> Parser Slice
sliceOf obj =
    Slice
        <$> sliceIdAt obj
        <*> (obj .: "deps" >>= traverse sliceIdNamed)
        <*> nonBlankAt "brief" obj
        <*> (obj .:? "rows" >>= maybe (pure Builds) sliceJobOf)

sliceJobOf :: [Value] -> Parser SliceJob
sliceJobOf raw =
    traverse problemOf raw
        >>= maybe (fail "a fix slice fixes one problem at least") (pure . Fixes)
            . NonEmpty.nonEmpty

{- | A problem is the union by @kind@: a review row by its label, or a
requirement unmet, its verdict key under @key@. A failing check is written as
@failing@ but never read: a fix slice fixes what a review pick names.
-}
problemEncoding :: Problem -> Encoding
problemEncoding =
    pairs . \case
        Row (Label label) -> tag "row" <> "label" .= label
        Unmet key -> tag "unmet" <> pair "key" (pairs (Artifact.verdictKeyData key))
        Failing (Check check) -> tag "failing" <> "check" .= check

problemOf :: Value -> Parser Problem
problemOf = tagged "problem" $ \obj -> \case
    "row" -> Row . Label <$> obj .: "label"
    "unmet" -> Unmet <$> (obj .: "key" >>= withObject "verdict key" Artifact.verdictKeyOf)
    "failing" ->
        fail
            "a fix slice fixes review rows and unmet requirements, never a failing check"
    other -> unknownCase "problem" other

requirementIdData :: Requirement.RequirementId -> Series
requirementIdData rid = "requirement" .= Requirement.requirementIdText rid

requirementIdAt :: Object -> Parser Requirement.RequirementId
requirementIdAt obj =
    obj .: "requirement" >>= named "requirement id" Requirement.parseRequirementId

{- | A reviewer, flat: its id under @reviewer@, a blockers reviewer's depth,
a group's requirements. The id says which: a lane's is locked.
-}
reviewerData :: Reviewer -> Series
reviewerData reviewer =
    reviewerIdData (reviewerId reviewer) <> case reviewer of
        Locked (Blockers depth) -> "depth" .= depthText depth
        Locked Regressions -> mempty
        Locked HouseRules -> mempty
        Locked DataModel -> mempty
        Locked Scream -> mempty
        Locked Tests -> mempty
        Grouped _ requirements ->
            "requirements" .= Artifact.requirementGroupData requirements

reviewerOf :: Object -> Parser Reviewer
reviewerOf obj =
    reviewerIdAt obj >>= \case
        LaneId BlockersLane -> Locked . Blockers <$> (obj .: "depth" >>= depthNamed)
        LaneId RegressionsLane -> pure (Locked Regressions)
        LaneId HouseRulesLane -> pure (Locked HouseRules)
        LaneId DataModelLane -> pure (Locked DataModel)
        LaneId ScreamLane -> pure (Locked Scream)
        LaneId TestsLane -> pure (Locked Tests)
        GroupId n ->
            Grouped n <$> (obj .: "requirements" >>= Artifact.requirementGroupOf)
  where
    depthNamed :: Text -> Parser Depth
    depthNamed = named "reviewer depth" (parseByName depthText)

reviewerIdData :: ReviewerId -> Series
reviewerIdData reviewer = "reviewer" .= reviewerIdText reviewer

reviewerIdAt :: Object -> Parser ReviewerId
reviewerIdAt obj = obj .: "reviewer" >>= named "reviewer id" parseReviewerId

-- | A slot, flat: its reviewer's id, and its shard's unless the whole diff's.
slotData :: Slot -> Series
slotData slot = reviewerIdData slot.reviewer <> shardRefData slot.shard

slotAt :: Object -> Parser Slot
slotAt obj = Slot <$> reviewerIdAt obj <*> shardRefAt obj

findingIdData :: Review.FindingId -> Series
findingIdData fid = "finding" .= Review.findingIdText fid

findingIdAt :: Object -> Parser Review.FindingId
findingIdAt obj = obj .: "finding" >>= findingIdNamed

-- | A verifier group's findings, one at least, under @findings@.
findingIdsData :: NonEmpty Review.FindingId -> Series
findingIdsData findings = "findings" .= fmap Review.findingIdText findings

findingIdsAt :: Object -> Parser (NonEmpty Review.FindingId)
findingIdsAt obj = obj .: "findings" >>= traverse findingIdNamed

findingIdNamed :: Text -> Parser Review.FindingId
findingIdNamed = named "finding id, <round>.<reviewer>.<n>" Review.parseFindingId

concernIdNamed :: Text -> Parser Review.ConcernId
concernIdNamed = named "concern id, <round>.<reviewer>.c<n>" Review.parseConcernId

findingSeverityAt :: Object -> Parser Review.Severity
findingSeverityAt obj = obj .: "severity" >>= named "severity" (parseByName Review.severityName)

{- | A raised finding's Exposure under an optional @exposure@: 'Review.Unstated'
writes none, so a line from before the key reads as 'Review.Unstated'.
-}
exposureData :: Review.Stated -> Series
exposureData = \case
    Review.Stated exposure -> "exposure" .= Review.exposureName exposure
    Review.Unstated -> mempty

exposureAt :: Object -> Parser Review.Stated
exposureAt obj =
    maybe Review.Unstated Review.Stated
        <$> ( obj .:? "exposure"
                >>= traverse (named "exposure" (parseByName Review.exposureName))
            )

{- | A kept finding's category, flat: its case under @category@, beside it
the case's data: @confidence@, @cwe@ (optional), @requirement@ or @rule_path@.
-}
categoryData :: Review.Category -> Series
categoryData category =
    "category" .= Review.categoryCaseText (Review.categoryCase category)
        <> case category of
            Review.Bug confidence -> confidenceData confidence
            Review.Security confidence cwe ->
                confidenceData confidence <> foldMap (("cwe" .=) . Review.cweIdText) cwe
            Review.DataIntegrity confidence -> confidenceData confidence
            Review.Requirement rid -> requirementIdData rid
            Review.Performance -> mempty
            Review.Design -> mempty
            Review.Rule path -> "rule_path" .= Review.pathText path
            Review.Tests -> mempty
            Review.Other -> mempty
  where
    confidenceData confidence = "confidence" .= Review.confidenceText confidence

categoryAt :: Object -> Parser Review.Category
categoryAt obj =
    obj .: "category" >>= named "category" (parseByName Review.categoryCaseText) >>= \case
        Review.BugCase -> Review.Bug <$> confidenceAt
        Review.SecurityCase ->
            Review.Security
                <$> confidenceAt
                <*> (obj .:? "cwe" >>= traverse (named "CWE id, CWE-<n>" Review.parseCweId))
        Review.DataIntegrityCase -> Review.DataIntegrity <$> confidenceAt
        Review.RequirementCase -> Review.Requirement <$> requirementIdAt obj
        Review.PerformanceCase -> pure Review.Performance
        Review.DesignCase -> pure Review.Design
        Review.RuleCase -> Review.Rule <$> (obj .: "rule_path" >>= pathNamed)
        Review.TestsCase -> pure Review.Tests
        Review.OtherCase -> pure Review.Other
  where
    confidenceAt =
        obj .: "confidence" >>= named "confidence" (parseByName Review.confidenceText)

{- | A drop reason, flat: its case under @reason@, beside it a discard's
evidence, @duplicate_of@, @path@ and @line@, or @dispute@, and its
optional @note@.
-}
dropReasonData :: Review.DropReason -> Series
dropReasonData reason =
    "reason" .= Review.dropReasonCaseText (Review.dropReasonCase reason)
        <> case reason of
            Review.Discarded discard ->
                evidenceData discard.reason
                    <> foldMap (("note" .=) . Artifact.nonBlankText) discard.note
            Review.Fixed -> mempty
            Review.Refuted -> mempty
  where
    evidenceData = \case
        Review.Duplicate fid -> "duplicate_of" .= Review.findingIdText fid
        Review.FalsePositive path line ->
            "path" .= Review.pathText path <> "line" .= Review.lineNumber line
        Review.OutsideDiff -> mempty
        Review.Disputed why -> "dispute" .= Artifact.nonBlankText why

dropReasonAt :: Object -> Parser Review.DropReason
dropReasonAt obj =
    obj .: "reason" >>= named "drop reason" (parseByName Review.dropReasonCaseText) >>= \case
        Review.DuplicateCase ->
            discarded
                (Review.Duplicate <$> (obj .: "duplicate_of" >>= findingIdNamed))
        Review.FalsePositiveCase ->
            discarded
                ( Review.FalsePositive
                    <$> (obj .: "path" >>= pathNamed)
                    <*> lineKeyAt obj
                )
        Review.OutsideDiffCase -> discarded (pure Review.OutsideDiff)
        Review.DisputedCase ->
            discarded
                ( Review.Disputed
                    <$> (obj .: "dispute" >>= named "non-blank line" Artifact.parseNonBlank)
                )
        Review.FixedCase -> pure Review.Fixed
        Review.RefutedCase -> pure Review.Refuted
  where
    discarded reason =
        Review.Discarded
            <$> ( Review.Discard
                    <$> reason
                    <*> (obj .:? "note" >>= traverse (named "non-blank line" Artifact.parseNonBlank))
                )

{- | A verifier's verdict, flat: its case under @verification@, beside it a
proven one's @severity@, evidence, optional @reach@ and fix verdict; an
unproven one's @reason@; a disproven one's @reason@ and evidence.
-}
verificationData :: Verification.Verification -> Series
verificationData verification =
    "verification"
        .= Verification.verificationCaseText (Verification.verificationCase verification)
        <> case verification of
            Verification.Proven severity evidence reach fix ->
                "severity" .= Review.severityName severity
                    <> verdictEvidenceData evidence
                    <> foldMap reachData reach
                    <> fixVerdictData fix
            Verification.Unproven reason -> reasonData "reason" reason
            Verification.Disproven reason evidence ->
                reasonData "reason" reason <> verdictEvidenceData evidence
  where
    reachData (Verification.Reach locations) =
        pair "reach" (list (pairs . locationData) (toList locations))
    fixVerdictData fix =
        "fix" .= Verification.fixVerdictCaseText (Verification.fixVerdictCase fix) <> case fix of
            Verification.FixKept -> mempty
            Verification.FixImproved better -> "improved_fix" .= Artifact.nonBlankText better
            Verification.FixDropped reason -> reasonData "fix_reason" reason
    reasonData key (Verification.Reason reason) = key .= Artifact.nonBlankText reason

verificationAt :: Object -> Parser Verification.Verification
verificationAt obj =
    obj .: "verification"
        >>= named "verification" (parseByName Verification.verificationCaseText)
        >>= \case
            Verification.ProvenCase ->
                Verification.Proven
                    <$> findingSeverityAt obj
                    <*> verdictEvidenceAt obj
                    <*> (obj .:? "reach" >>= traverse reachOf)
                    <*> fixVerdictAt
            Verification.UnprovenCase -> Verification.Unproven <$> reasonAt "reason"
            Verification.DisprovenCase ->
                Verification.Disproven <$> reasonAt "reason" <*> verdictEvidenceAt obj
  where
    reachOf = fmap Verification.Reach . traverse (withObject "reach location" locationAt)
    fixVerdictAt =
        obj .: "fix" >>= named "fix verdict" (parseByName Verification.fixVerdictCaseText) >>= \case
            Verification.FixKeptCase -> pure Verification.FixKept
            Verification.FixImprovedCase -> Verification.FixImproved <$> nonBlankAt "improved_fix" obj
            Verification.FixDroppedCase -> Verification.FixDropped <$> reasonAt "fix_reason"
    reasonAt key = Verification.Reason <$> nonBlankAt key obj

-- | A verdict's evidence, flat: @path@, @line@ and @quote@.
verdictEvidenceData :: Verification.Evidence -> Series
verdictEvidenceData (Verification.Evidence path line (Verification.Quote quote)) =
    "path" .= Review.pathText path
        <> "line" .= Review.lineNumber line
        <> "quote" .= Artifact.nonBlankText quote

verdictEvidenceAt :: Object -> Parser Verification.Evidence
verdictEvidenceAt obj =
    Verification.Evidence
        <$> (obj .: "path" >>= pathNamed)
        <*> lineKeyAt obj
        <*> (Verification.Quote <$> nonBlankAt "quote" obj)

-- | A line from 1 under @line@.
lineKeyAt :: Object -> Parser Review.Line
lineKeyAt obj =
    obj .: "line"
        >>= maybe (fail "\"line\" is a line from 1") pure . Review.lineFrom

-- | The whole diff leaves the @shard@ key out: a review that plans no shards names none.
shardRefData :: ShardRef -> Series
shardRefData = \case
    WholeDiff -> mempty
    Planned shard -> "shard" .= shardIdText shard

shardRefAt :: Object -> Parser ShardRef
shardRefAt obj = maybe WholeDiff Planned <$> (obj .:? "shard" >>= traverse shardIdNamed)

{- | A finding an earlier round posted carries the @posted@ round and no
@shard@: a finding without the key, as every one logged before it was,
was raised this round. One raised this round names the reviewer's @span@
when its writer knew it: a log older than the key names none.
-}
raisedInData :: RaisedIn -> Series
raisedInData = \case
    ThisRound shard by -> shardRefData shard <> foldMap (("span" .=) . (.spanSeq)) by
    PostedIn posted -> "posted" .= Review.roundNumber posted

{- | A finding the lead raised from a concern names the concern as
@from_concern@, its place the concern's slot; any other as 'raisedInData'.
-}
raiseData :: Review.FindingId -> Raise -> Series
raiseData fid = \case
    At raisedIn -> raisedInData raisedIn
    FromConcern n -> "from_concern" .= Review.concernIdText (raisedConcern fid n)

{- | A @from_concern@ is refused unless of the finding's own round and
reviewer, or beside a @posted@ round or a @span@. A @shard@ beside it, as the kernel that
first wrote the key logged its concern's, is not read: the concern's slot
places the finding.
-}
raiseAt :: Review.FindingId -> Object -> Parser Raise
raiseAt fid obj =
    obj .:? "from_concern" >>= \case
        Nothing -> At <$> raisedInAt obj
        Just raw -> concernIdNamed raw >>= fromConcern
  where
    fromConcern cid
        | KeyMap.member "posted" obj =
            fail "a finding raised from a concern names no posted round"
        | KeyMap.member "span" obj =
            fail "a finding the lead raised from a concern names no span"
        | raisedConcern fid cid.n /= cid =
            fail "a finding raised from a concern is of the concern's round and reviewer"
        | otherwise = pure (FromConcern cid.n)

raisedInAt :: Object -> Parser RaisedIn
raisedInAt obj =
    obj .:? "posted" >>= \case
        Nothing -> ThisRound <$> shardRefAt obj <*> (obj .:? "span" >>= traverse spanIdOf)
        Just n
            | KeyMap.member "shard" obj ->
                fail "a finding posted by an earlier round names no shard"
            | KeyMap.member "span" obj ->
                fail "a finding posted by an earlier round names no span"
            | otherwise -> PostedIn <$> roundOf n

roundOf :: Natural -> Parser Review.Round
roundOf n =
    ijsonNatural n
        >>= maybe (fail "a posted round counts from 1") pure . Review.roundFrom

verifierGroupOf :: Natural -> Parser Verification.VerifierGroup
verifierGroupOf n
    | n > 0 = Verification.VerifierGroup <$> ijsonNatural n
    | otherwise = fail "a verifier group counts from 1"

shardIdNamed :: Text -> Parser ShardId
shardIdNamed = either (fail . Text.unpack) pure . parseShardId

pathNamed :: Text -> Parser Review.Path
pathNamed = named "path, no space or colon" Review.parsePath

-- | What a gathered source read, beside its kind.
sourceData :: Log.Source -> Series
sourceData = \case
    Log.DiffIndex diff ->
        foldMap (\(Branch base) -> "base" .= base) diff.base
            <> foldMap (("head_sha" .=) . Field.encode Field.sha) diff.headSha
            <> foldMap (("posted" .=) . Review.roundNumber) diff.lastPosted
            <> pair "files" (list diffFileEncoding diff.files)
            <> foldMap linesData diff.lines
    Log.Body _ body -> "body" .= body
    -- The rendered text stays the body, so an older kernel still reads the line.
    {- The app bots' comments under a key of their own: an older
    kernel, which knows no bot author, reads the rest.
    -}
    Log.Conversation c ->
        "body" .= Conversation.render c
            <> pair "conversation" (conversationEncoding c)
            <> case c.bots of
                [] -> mempty
                bots -> pair "bots" (list (pairs . botData) bots)
    -- An optional key: an older kernel reads the body alone.
    Log.Description author association body ->
        "body" .= body <> pair "author" (pairs (bylineData author association))

sourceOf :: Object -> Parser Log.Source
sourceOf obj =
    obj .: "source" >>= named "source" (parseByName sourceKindText) >>= \case
        DiffIndexKind -> Log.DiffIndex <$> diffOf obj
        BodyOf kind -> bodyOf kind obj

diffOf :: Object -> Parser Log.Diff
diffOf obj =
    Log.Diff . fmap Branch
        <$> obj .:? "base"
        <*> headShaIn obj
        <*> (obj .:? "posted" >>= traverse roundOf)
        <*> (obj .: "files" >>= traverse diffFileOf)
        <*> linesOf obj

-- | A body of this kind: only the earlier threads hold a conversation, and only the PR's own body an author.
bodyOf :: Log.BodyKind -> Object -> Parser Log.Source
bodyOf kind obj =
    (,) <$> obj .:? "conversation" <*> obj .:? "author" >>= \case
        (Nothing, Nothing) -> Log.Body kind <$> obj .: "body"
        (Just threads, Nothing) -> case kind of
            Log.EarlierThreads -> Log.Conversation <$> conversationWithBots threads
            Log.PrBody -> noConversation
            Log.Risk -> noConversation
            Log.RepoRules -> noConversation
            Log.CodeContext -> noConversation
            Log.LinkedIssue -> noConversation
            Log.SimilarPrs -> noConversation
            Log.AdrIndex -> noConversation
        (Nothing, Just author) -> case kind of
            Log.PrBody -> do
                (by, association) <- withObject "author" bylineOf author
                Log.Description by association <$> obj .: "body"
            Log.EarlierThreads -> noAuthor
            Log.Risk -> noAuthor
            Log.RepoRules -> noAuthor
            Log.CodeContext -> noAuthor
            Log.LinkedIssue -> noAuthor
            Log.SimilarPrs -> noAuthor
            Log.AdrIndex -> noAuthor
        (Just _, Just _) -> noAuthor
  where
    conversationWithBots threads = do
        conversation <- conversationOf threads
        bots <- obj .:? "bots" >>= maybe (pure []) (traverse (withObject "bot" botOf))
        pure conversation {Conversation.bots}
    noConversation = fail "only earlier_threads holds a conversation"
    noAuthor = fail "only pr_body names its author"

{- | A file of the diff. Its @status@ is the union's discriminator, as
@git diff --name-status@ names it: a rename or copy adds its @from@ path.
Its test marks are optional keys, each left out at its default, as an older
log has none.
-}
diffFileEncoding :: DiffFile -> Encoding
diffFileEncoding file =
    pairs $
        "path" .= Review.pathText file.path
            <> "status" .= changeCaseText (changeCase file.change)
            <> case file.change of
                Renamed from -> "from" .= Review.pathText from
                Copied from -> "from" .= Review.pathText from
                Added -> mempty
                Modified -> mempty
                Deleted -> mempty
                TypeChanged -> mempty
            <> foldMap (("filtered" .=) . filterName) file.filtered
            <> testMarksData file.marks
            <> pair "hunks" (list hunkEncoding file.hunks)

diffFileOf :: Value -> Parser DiffFile
diffFileOf = withObject "diff file" $ \obj ->
    DiffFile
        <$> (obj .: "path" >>= pathNamed)
        <*> ( obj .: "status" >>= named "file status" (parseByName changeCaseText) >>= \case
                AddedCase -> pure Added
                ModifiedCase -> pure Modified
                DeletedCase -> pure Deleted
                RenamedCase -> Renamed <$> (obj .: "from" >>= pathNamed)
                CopiedCase -> Copied <$> (obj .: "from" >>= pathNamed)
                TypeChangedCase -> pure TypeChanged
            )
        <*> (obj .:? "filtered" >>= traverse (named "filter" (parseByName filterName)))
        <*> testMarksOf obj
        <*> (obj .: "hunks" >>= traverse hunkOf)

{- | A file's @review-test@ attribute as @test_attr@, @set@ or @unset@, and
its Rust test spans as @test_spans@, new-side @start@ to @end@ lines.
-}
testMarksData :: TestMarks -> Series
testMarksData marks =
    foldMap ("test_attr" .=) (testAttrName marks.testAttr)
        <> case marks.testSpans of
            [] -> mempty
            spans -> pair "test_spans" (list testSpanEncoding spans)

testMarksOf :: Object -> Parser TestMarks
testMarksOf obj =
    TestMarks
        <$> ( obj .:? "test_attr"
                >>= maybe (pure Noise.Unspecified) (named "test attribute" testAttrNamed)
            )
        <*> (obj .:? "test_spans" >>= maybe (pure []) (traverse testSpanOf))
  where
    testAttrNamed raw =
        find ((== Just raw) . testAttrName) [minBound .. maxBound]

-- | Unspecified, the default, is never written.
testAttrName :: Noise.AttrState -> Maybe Text
testAttrName = \case
    Noise.Set -> Just "set"
    Noise.Unset -> Just "unset"
    Noise.Unspecified -> Nothing

testSpanEncoding :: Review.Lines -> Encoding
testSpanEncoding span' =
    pairs
        ( "start" .= Review.lineNumber (Review.linesStart span')
            <> "end" .= Review.lineNumber (Review.linesEnd span')
        )

testSpanOf :: Value -> Parser Review.Lines
testSpanOf = withObject "test span" $ \obj -> do
    start <- obj .: "start" >>= lineOf
    end <- obj .: "end" >>= lineOf
    if end < start
        then fail "a test span ends at its start or past it"
        else pure (Review.spanning start end)
  where
    lineOf n =
        ijsonNatural n >>= maybe (fail "a line counts from 1") pure . Review.lineFrom

hunkEncoding :: Hunk -> Encoding
hunkEncoding hunk = pairs ("start" .= hunk.start <> "count" .= hunk.count)

hunkOf :: Value -> Parser Hunk
hunkOf = withObject "hunk" $ \obj ->
    Hunk <$> (obj .: "start" >>= ijsonNatural) <*> (obj .: "count" >>= ijsonNatural)

sliceIdAt :: Object -> Parser SliceId
sliceIdAt obj = obj .: "slice" >>= sliceIdNamed

sliceIdNamed :: Text -> Parser SliceId
sliceIdNamed = either (fail . Text.unpack) pure . parseSliceId

breakdownSeqOf :: Object -> Parser Natural
breakdownSeqOf obj = obj .: "breakdown" >>= ijsonNatural

-- | A stopgap's key, and its task when it is a task's, as a child's task is written.
stopgapAtData :: StopgapAt -> Series
stopgapAtData at = "key" .= stopgapKeyText at.key <> foldMap taskRefData at.scope

stopgapAtOf :: Object -> Parser StopgapAt
stopgapAtOf obj =
    flip StopgapAt
        <$> (obj .: "key" >>= named "stopgap key" parseStopgapKey)
        <*> childTaskRefOf obj

-- | Lines added and removed, as OpenTelemetry's @vcs.line_change.type@ names them.
linesData :: Lines -> Series
linesData counted = "lines_added" .= counted.added <> "lines_removed" .= counted.removed

-- | @lines_added@ and @lines_removed@ both, or neither where no count is known.
linesOf :: Object -> Parser (Maybe Lines)
linesOf obj =
    (,) <$> obj .:? "lines_added" <*> obj .:? "lines_removed"
        >>= bothOrNeither "lines added" "lines removed"
        >>= traverse
            (\(added, removed) -> Lines <$> ijsonNatural added <*> ijsonNatural removed)

-- | A diff's @files@ and its lines ('linesData').
lineCountsData :: LineCounts -> Series
lineCountsData counted = "files" .= counted.files <> linesData counted.lines

-- | @files@ and both line counts, or none of them where no count is known.
lineCountsIn :: Object -> Parser (Maybe LineCounts)
lineCountsIn obj =
    (,) <$> obj .:? "files" <*> linesOf obj
        >>= bothOrNeither "files" "lines added and removed"
        >>= traverse (\(files, counted) -> (`LineCounts` counted) <$> ijsonNatural files)

{- | Where a span's subagent works: @worktree@ and @base_revision@ both, or
neither for one in no repository.
-}
checkoutData :: Checkout -> Series
checkoutData = \case
    NoRepo -> mempty
    InRepo worktree base ->
        "worktree" .= absPathText worktree
            <> "base_revision" .= Field.encode Field.sha base

{- | How a span began: a spawn writes no key, a continuation @continues@,
the span it continues, as an OpenTelemetry span Link points at a causally
related span. A new optional key, so no version bump (ADR 0023). That is
safe only because the hook logs every continuation's 'SpanBound' right after
it: an older kernel, which would read the key away and take the
continuation for a new worker, reads @span_bound@ as unknown and refuses
to append to or resume the log.
-}
originData :: SpanOrigin -> Series
originData = \case
    Fresh -> mempty
    Continues continued -> "continues" .= continued.spanSeq

checkoutOf :: Object -> Parser Checkout
checkoutOf obj =
    (,) <$> obj .:? "worktree" <*> obj .:? "base_revision"
        >>= bothOrNeither "worktree" "base_revision"
        >>= \case
            Just (worktree, base) ->
                InRepo
                    <$> pathOf worktree
                    <*> named "base revision" (Field.decode Field.sha) base
            Nothing -> pure NoRepo

{- | Two keys that come together: both, or neither. One alone is refused,
the refusal naming the one missing.
-}
bothOrNeither :: String -> String -> (Maybe a, Maybe b) -> Parser (Maybe (a, b))
bothOrNeither oneKey otherKey = \case
    (Just one, Just other) -> pure (Just (one, other))
    (Nothing, Nothing) -> pure Nothing
    (Just _, Nothing) -> fail (oneKey <> " with no " <> otherKey)
    (Nothing, Just _) -> fail (otherKey <> " with no " <> oneKey)

-- | A child's task, copied from its @spawned@: @task@ and @breakdown@ both, or neither for an untasked child.
childTaskRefOf :: Object -> Parser (Maybe TaskRef)
childTaskRefOf obj =
    (,) <$> obj .:? "task" <*> obj .:? "breakdown"
        >>= bothOrNeither "task" "breakdown"
        >>= traverse (\(task, n) -> TaskRef (TaskId task) <$> ijsonNatural n)

-- | The event is the union: @kind: tasked@ names the child's task, @untasked@ none.
spawnedData :: Child -> Series
spawnedData child = case child.task of
    Tasked ref -> tag "tasked" <> common <> taskRefData ref
    Untasked -> tag "untasked" <> common
  where
    common = "child" .= runIdText child.run <> "worktree" .= child.worktree

spawnedOf :: Object -> Parser Child
spawnedOf obj =
    Child
        <$> childOf obj
        <*> ( obj .: "kind" >>= \case
                "tasked" -> Tasked <$> taskRefOf obj
                "untasked" -> pure Untasked
                other -> unknownCase "spawned kind" other
            )
        <*> obj .: "worktree"

-- | The event is the union, by what ended the child's agent: each kind its own key.
goneData :: AgentGone -> Series
goneData = \case
    HandoverBy reason -> tag "handed_over" <> "handover" .= handoverReasonText reason
    Released why -> tag "released" <> "why" .= oneLineText why

goneOf :: Object -> Parser AgentGone
goneOf obj =
    obj .: "kind" >>= \case
        "handed_over" ->
            HandoverBy
                <$> (obj .: "handover" >>= named "handover reason" (parseByName handoverReasonText))
        "released" -> Released <$> oneLineAt "why" obj
        other -> unknownCase "gone kind" other

-- | The event is the union, by how the child's hand-back ended its work.
saidData :: Said -> Series
saidData = \case
    Finished summary weight -> tag "finished" <> "summary" .= oneLineText summary <> weightData weight
    AsksUp qid -> tag "asks_up" <> "qid" .= qidText qid
    Awaits on summary -> tag "awaits" <> "on" .= waitingText on <> "summary" .= oneLineText summary
    Ended stop -> tag "ended" <> stopData reasonText stop

{- | Only an 'Important' weight writes its key: a payload without one, as
every one before weights came, is 'Routine'.
-}
weightData :: Weight -> Series
weightData = \case
    Routine -> mempty
    Important -> "important" .= True

weightOf :: Object -> Parser Weight
weightOf obj =
    obj .:? "important" <&> \case
        Just True -> Important
        Just False -> Routine
        Nothing -> Routine

{- | A shard's scope, an optional boolean key: absent on a 'Whole' shard,
so it writes what an older kernel wrote, and every older shard reads
'Whole'. A third scope would need a key of its own.
-}
shardScopeData :: Log.ShardScope -> Series
shardScopeData = \case
    Log.Whole -> mempty
    Log.TestsOnly -> "tests" .= True

shardScopeOf :: Object -> Parser Log.ShardScope
shardScopeOf obj =
    obj .:? "tests" <&> \case
        Just True -> Log.TestsOnly
        Just False -> Log.Whole
        Nothing -> Log.Whole

saidOf :: Object -> Parser Said
saidOf obj =
    obj .: "kind" >>= \case
        "finished" -> Finished <$> oneLineAt "summary" obj <*> weightOf obj
        "asks_up" -> AsksUp <$> qidOf obj
        "awaits" ->
            Awaits
                <$> (obj .: "on" >>= named "awaited" (parseByName waitingText))
                <*> oneLineAt "summary" obj
        "ended" -> Ended <$> stopOf reasonText obj
        other -> unknownCase "hand-back kind" other

taskStateEncoding :: TaskState -> Encoding
taskStateEncoding moved =
    pairs . (tag (taskStateKind moved) <>) $ case moved of
        InCi url -> prUrl url
        InReview url -> prUrl url
        Merged url -> prUrl url
        Kept url -> prUrl url
        Round url -> prUrl url
        Parked why pr -> "reason" .= why <> foldMap prUrl pr
        Delivered url -> prUrl url
  where
    prUrl url = "pr_url" .= urlText url

taskStateOf :: Value -> Parser TaskState
taskStateOf = tagged "task state" $ \obj -> \case
    "in_ci" -> InCi <$> prUrlOf obj
    "in_review" -> InReview <$> prUrlOf obj
    "merged" -> Merged <$> prUrlOf obj
    "kept" -> Kept <$> prUrlOf obj
    "round" -> Round <$> prUrlOf obj
    "parked" -> Parked <$> obj .: "reason" <*> (fmap Url <$> obj .:? "pr_url")
    "delivered" -> Delivered <$> prUrlOf obj
    other -> unknownCase "task state" other
  where
    prUrlOf obj = Url <$> obj .: "pr_url"

startOf :: Object -> Parser Start
startOf obj = do
    flow <- obj .: "flow" >>= named "flow" (parseByName flowText) >>= runFlowOf obj
    Start flow
        <$> obj .: "notes_dir"
        <*> (obj .: "principal" >>= principalOf)
        <*> ( Set.fromList
                <$> (obj .: "interface" >>= traverse (named "operation" (parseByName opText)))
            )
        <*> (obj .: "worktree" >>= pathOf)
        <*> repoOf obj
        <*> (obj .:? "deadline" >>= traverse (named "time" (Field.decode Field.time)))

{- | What a review run reviews: its PR's url, or the base its diff is from.
Flat keys beside @flow@ admit exactly the valid runs, so the wire needs no
nesting.
-}
reviewsData :: RunFlow -> Series
reviewsData = \case
    Leads _ -> mempty
    Reviews _ (ReviewsPr (Url url)) -> "review_pr" .= url
    Reviews _ (ReviewsFrom (Branch base)) -> "review_base" .= base

{- | A review run's one target; any other run has none. Which review flow
it is comes from @flow@ itself, so an old @"review"@ start reads as one.
-}
runFlowOf :: Object -> FlowName -> Parser RunFlow
runFlowOf obj name = do
    pr <- obj .:? "review_pr"
    base <- obj .:? "review_base"
    case (flowKind name, pr, base) of
        (Left reviewed, Just url, Nothing) -> pure (Reviews reviewed (ReviewsPr (Url url)))
        (Left reviewed, Nothing, Just ref) -> pure (Reviews reviewed (ReviewsFrom (Branch ref)))
        (Left _, _, _) -> fail "a review run reviews one PR or one base"
        (Right led, Nothing, Nothing) -> pure (Leads led)
        (Right _, _, _) -> fail "only a review run reviews a PR or a base"

-- | An absolute, normalised path, as 'absPath' takes it.
pathOf :: Text -> Parser AbsPath
pathOf = named "absolute normalised path" (absPath . Text.unpack)

-- | A run's GitHub repo, @OWNER/REPO@: left out when it has none.
repoData :: Maybe Repo -> Series
repoData = foldMap (("repo" .=) . repoText)

repoOf :: Object -> Parser (Maybe Repo)
repoOf obj = obj .:? "repo" >>= traverse (named "repo" parseRepo)

{- | An artifact's kind and its @location@, the union by @kind@: a file's
path and digest (the OCI descriptor's), or a URL. The kind is read as one
of its location's, so a kind that fits none is refused.
-}
artifactData :: Artifact -> Series
artifactData = \case
    File file ->
        "artifact_kind" .= fileKindText file.kind
            <> pair
                "location"
                ( pairs
                    ( tag "file"
                        <> "path" .= absPathText file.ref.path
                        <> "sha256" .= sha256Text file.ref.sha256
                        <> "size_bytes" .= file.ref.size.bytes
                    )
                )
    Registry.Url kind uri ->
        "artifact_kind" .= urlKindText kind
            <> pair "location" (pairs (tag "url" <> "url" .= uriText uri))

artifactOf :: Object -> Parser Artifact
artifactOf obj = do
    kind <- obj .: "artifact_kind"
    obj .: "location"
        >>= tagged
            "location"
            ( \location -> \case
                "file" ->
                    fmap File $
                        FileArtifact
                            <$> named "file artifact kind" (parseByName fileKindText) kind
                            <*> ( FileRef
                                    <$> (location .: "path" >>= pathOf)
                                    <*> (location .: "sha256" >>= named "sha256" parseSha256)
                                    <*> (Size <$> (location .: "size_bytes" >>= ijsonNatural))
                                )
                "url" ->
                    Registry.Url
                        <$> named "url artifact kind" (parseByName urlKindText) kind
                        <*> (location .: "url" >>= named "absolute URI" parseUri)
                other -> unknownCase "location" other
            )

{- | A gap's payload. Its keys are required and v1 changed in place, as
@refused@'s @code@ did: no store holds the older bare @text@. The one
exception is @source@, added later as an optional key: a gap logged
before it is 'Harness'.
-}
gapOf :: Object -> Parser Gap
gapOf obj =
    Gap
        <$> (obj .:? "source" >>= maybe (pure Gap.Harness) gapSourceOf)
        <*> (obj .: "gap_kind" >>= named "gap kind" (parseByName gapKindText))
        <*> (obj .: "severity" >>= named "severity" (parseByName severityText))
        <*> (GapArea <$> oneLineAt "area" obj)
        <*> (obj .: "text" >>= named "gap text, one line" parseGapText)
        <*> (AgentRole <$> obj .: "reporter")
        <*> (obj .: "evidence" >>= traverse evidenceOf)

gapSourceOf :: Text -> Parser GapSource
gapSourceOf = named "gap source" (parseByName gapSourceText)

-- | Evidence is the union by @kind@: a line of a run, @<run>:<seq>@, or a URL.
evidenceEncoding :: Evidence -> Encoding
evidenceEncoding =
    pairs . \case
        OfEvent ref -> tag "event" <> "event" .= eventRefText ref
        OfUrl uri -> tag "url" <> "url" .= uriText uri

evidenceOf :: Value -> Parser Evidence
evidenceOf = tagged "evidence" $ \obj -> \case
    "event" -> OfEvent <$> (obj .: "event" >>= named "event, <run>:<seq>" parseEventRef)
    "url" -> OfUrl <$> (obj .: "url" >>= named "absolute URI" parseUri)
    other -> unknownCase "evidence" other

-- | Who started the run, and for a parent run how it links the child and settles its plan.
principalEncoding :: Principal -> Encoding
principalEncoding =
    pairs . \case
        ByUser shape -> tag "user" <> shapeData shape
        ByRole parent shape plan ->
            tag "parent_run"
                <> "run" .= runIdText parent.run
                <> pair "link" (linkEncoding parent.link)
                <> shapeData shape
                <> planData plan
        ByCaller shape -> tag "caller" <> shapeData shape

principalOf :: Value -> Parser Principal
principalOf = tagged "principal" $ \obj -> \case
    "user" -> ByUser <$> shapeOf obj
    "parent_run" ->
        ByRole
            <$> (Parent <$> (obj .: "run" >>= runIdOf) <*> (obj .: "link" >>= linkOf))
            <*> shapeOf obj
            <*> planOf obj
    "caller" -> ByCaller <$> shapeOf obj
    other -> unknownCase "principal" other

-- | A fan-out's child names its task, or says it has none; a direct child is direct.
linkEncoding :: Link -> Encoding
linkEncoding =
    pairs . \case
        InFan (Tasked task) -> tag "task" <> "task" .= taskIdText task
        InFan Untasked -> tag "untasked"
        Direct -> tag "direct"

linkOf :: Value -> Parser Link
linkOf = tagged "link" $ \obj -> \case
    "task" -> InFan . Tasked <$> taskOf obj
    "untasked" -> pure (InFan Untasked)
    "direct" -> pure Direct
    other -> unknownCase "link" other

askingOf :: Object -> Parser Asking
askingOf obj = do
    qid <- qidOf obj
    kind <-
        obj .: "question_kind" >>= named "question kind" (parseByName questionKindName)
    question <- oneLineAt "question" obj
    step <- StateName <$> obj .: "step"
    from <- obj .: "from" >>= askerOf
    pure Asking {question = Question qid kind question, step, from}

{- | An event's labels, an optional key: none is left out, so a log written
before labels reads as none, and an event with none writes as it did then.
-}
labelsData :: Set RunLabel -> Series
labelsData labels
    | Set.null labels = mempty
    | otherwise = "labels" .= map runLabelText (Set.toList labels)

labelsOf :: Object -> Parser (Set RunLabel)
labelsOf obj =
    Set.fromList . fromMaybe []
        <$> (obj .:? "labels" >>= traverse (traverse (named "label" parseRunLabel)))

tierData :: Tier -> Series
tierData tier = "tier" .= tierText tier

{- | A note's or an artifact's tier, written always: a log written before
tiers has no key, and its items read as 'Useful' (#651).
-}
tierOf :: Object -> Parser Tier
tierOf obj = fromMaybe Useful <$> (obj .:? "tier" >>= traverse tierNamed)

tierNamed :: Text -> Parser Tier
tierNamed = named "tier" (parseByName tierText)

qidData :: QId -> Series
qidData qid = "qid" .= qidText qid

qidOf :: Object -> Parser QId
qidOf obj = obj .: "qid" >>= named "question id" parseQId

-- | A retag to any other kind is refused: no event lowers a 'Security' question.
security :: Text -> Parser ()
security raw
    | raw == questionKindName Security = pure ()
    | otherwise =
        fail ("a question is only ever re-tagged as security, not " <> show raw)

askerEncoding :: Asker -> Encoding
askerEncoding =
    pairs . \case
        Itself -> tag "self"
        Subagent (AgentRole role) -> tag "subagent" <> "role" .= role
        ChildRun run -> tag "child_run" <> "run" .= runIdText run

askerOf :: Value -> Parser Asker
askerOf = tagged "asker" $ \obj -> \case
    "self" -> pure Itself
    "subagent" -> Subagent . AgentRole <$> obj .: "role"
    "child_run" -> ChildRun <$> (obj .: "run" >>= runIdOf)
    other -> unknownCase "asker" other

-- | Who a question goes to, or who answered it.
partyEncoding :: Above -> Encoding
partyEncoding =
    pairs . \case
        TheUser -> tag "user"
        ParentRun run -> tag "parent_run" <> "run" .= runIdText run
        TheCaller -> tag "caller"

partyOf :: Value -> Parser Above
partyOf = tagged "party" $ \obj -> \case
    "user" -> pure TheUser
    "parent_run" -> ParentRun <$> (obj .: "run" >>= runIdOf)
    "caller" -> pure TheCaller
    other -> unknownCase "party" other

{- | Who decided an answer, an optional key: one given in the run's own
session leaves it out, so a log written before the key reads as that. An
older kernel ignores the key and folds the answer the same.
-}
deciderData :: Decider -> Series
deciderData = \case
    InAgentSession -> mempty
    UserSaid said ->
        pair "decided_by" . pairs $ tag "user_said" <> "words" .= verbatimText said
    ByProof (Proof {chief, foundIn, quote = Verification.Quote quote, opinion}) ->
        pair "decided_by" . pairs $
            tag "proven"
                <> "run" .= runIdText chief
                <> pair "source" (proofSourceEncoding foundIn)
                <> "quote" .= Artifact.nonBlankText quote
                <> foldMap ("opinion" .=) opinion

deciderOf :: Object -> Parser Decider
deciderOf obj = obj .:? "decided_by" >>= maybe (pure InAgentSession) relayed
  where
    relayed = tagged "decider" $ \by -> \case
        "user_said" -> UserSaid <$> verbatimAt "words" by
        "proven" ->
            fmap ByProof $
                Proof
                    <$> (by .: "run" >>= runIdOf)
                    <*> (by .: "source" >>= proofSourceOf)
                    <*> (Verification.Quote <$> nonBlankAt "quote" by)
                    <*> (by .:? "opinion" >>= traverse ijsonNatural)
        other -> unknownCase "decider" other

{- | Where a quote stands. @plan_sha256@ and @plan_path@ are optional keys, both
or neither: only a plan's confirm has them, and an older kernel ignores them.
-}
proofSourceEncoding :: ProofSource -> Encoding
proofSourceEncoding =
    pairs . \case
        InstructedLine n -> instructed n
        PermittedPlan n plan ->
            instructed n
                <> "plan_path" .= absPathText plan.path
                <> "plan_sha256" .= sha256Text plan.sha256
        RepoFile repo revision path at ->
            tag "repo_file"
                <> "repo" .= repoText repo
                <> "revision" .= Field.encode Field.sha revision
                <> "path" .= Review.pathText path
                <> "line" .= Review.lineNumber at
  where
    instructed n = tag "instructed" <> "seq" .= n

proofSourceOf :: Value -> Parser ProofSource
proofSourceOf = tagged "proof source" $ \obj -> \case
    "instructed" -> do
        sha <- obj .:? "plan_sha256" :: Parser (Maybe Text)
        maybe InstructedLine (flip PermittedPlan)
            <$> traverse (const (planFileAt "plan_path" "plan_sha256" obj)) sha
            <*> (obj .: "seq" >>= ijsonNatural)
    "repo_file" ->
        RepoFile
            <$> (obj .: "repo" >>= named "repo" parseRepo)
            <*> (obj .: "revision" >>= named "revision" (Field.decode Field.sha))
            <*> (obj .: "path" >>= pathNamed)
            <*> lineKeyAt obj
    other -> unknownCase "proof source" other

instructionOf :: Object -> Parser Instruction
instructionOf obj = do
    kind <-
        obj .: "instruction_kind"
            >>= named "instruction kind" (parseByName instructionKindText)
    text <- verbatimAt "text" obj
    about <- obj .:? "about" >>= traverse aboutOf
    when (isJust about && kind /= RuleInstruction) $
        fail
            (Text.unpack (instructionKindText kind) <> ": only a rule is about a question")
    pure (Instruction kind text about)

{- | The question an instruction is about, with the reply it gives, spelled
as an @answered@ line spells both. An older kernel ignores the key: its fold
keeps the instruction like any other.
-}
aboutEncoding :: About -> Encoding
aboutEncoding about = pairs (qidData about.question <> replyData about.reply)

aboutOf :: Value -> Parser About
aboutOf = withObject "about" $ \obj -> About <$> qidOf obj <*> replyOf obj

verbatimAt :: Aeson.Key -> Object -> Parser Verbatim
verbatimAt key obj = obj .: key >>= named "verbatim words" parseVerbatim

-- | @"reply": "chose"@ or @"other"@, beside the @answer@ text.
replyData :: Reply -> Series
replyData = \case
    Chose answer -> "reply" .= ("chose" :: Text) <> "answer" .= answer
    Other answer -> "reply" .= ("other" :: Text) <> "answer" .= answer

replyOf :: Object -> Parser Reply
replyOf obj =
    obj .: "reply" >>= \case
        "chose" -> Chose <$> obj .: "answer"
        "other" -> Other <$> obj .: "answer"
        other -> fail ("reply \"chose\" or \"other\", not " <> show (other :: Text))

-- | A ruling with no basis is @{kind: none}@, never null.
basisEncoding :: Maybe Basis -> Encoding
basisEncoding =
    pairs . \case
        Nothing -> tag "none"
        Just (AnsweredBy event) -> tag "event" <> "event" .= eventIdText event
        Just (Obvious why) -> tag "obvious" <> "reason" .= oneLineText why

basisOf :: Value -> Parser (Maybe Basis)
basisOf = tagged "basis" $ \obj -> \case
    "none" -> pure Nothing
    "event" -> Just . AnsweredBy <$> (obj .: "event" >>= named "event id" parseEventId)
    "obvious" -> Just . Obvious <$> oneLineAt "reason" obj
    other -> unknownCase "basis" other

oneLineAt :: Aeson.Key -> Object -> Parser OneLine
oneLineAt key obj = obj .: key >>= oneLineOf

oneLineOf :: Text -> Parser OneLine
oneLineOf raw = maybe (fail (show raw <> " holds a line break")) pure (parseOneLine raw)

runIdOf :: Text -> Parser RunId
runIdOf raw =
    maybe
        (fail ("run id " <> show raw <> " is empty, h, or holds a colon or a line break"))
        pure
        (parseRunId raw)

opText :: Op -> Text
opText = \case
    AskUser -> "ask_user"
    Await -> "await"
    Notify -> "notify"
    Hooks -> "hooks"
    Background -> "background"
    Spawner -> "spawner"
    Continuer -> "continuer"

{- | The PR's conversation, optional beside the gathered @body@ of
@earlier_threads@. Each comment's author and association are stored, so the
decoder runs 'Conversation.trusted' again: no text it would leave out reads
back.
-}
conversationEncoding :: Conversation.Conversation -> Encoding
conversationEncoding c =
    pairs $
        pair "entries" (list entryEncoding c.entries)
            <> pair "threads" (list threadEncoding c.threads)
            <> "bullets_not_read" .= c.bulletsNotRead
            <> "comments_not_read" .= c.commentsNotRead
            <> "reviews_not_read" .= c.reviewsNotRead
            <> "threads_not_read" .= c.threadsNotRead
            <> "untrusted" .= c.untrusted
  where
    entryEncoding e = pairs ("kind" .= entryKindText e.kind <> commentData e.comment)
    threadEncoding t =
        pairs $
            ( case t.file of
                Conversation.AtPath path -> "path" .= Review.pathText path
                Conversation.AtOddPath raw -> "odd_path" .= raw
            )
                <> ( case t.anchor of
                        Conversation.OnLine n -> "line" .= n
                        Conversation.OnFile -> mempty
                   )
                <> "resolved" .= t.resolved
                <> "outdated" .= t.outdated
                <> pair "comments" (list (pairs . commentData) t.comments)
                <> "not_read" .= t.notRead
                <> "untrusted" .= t.untrusted

commentData :: Conversation.Trusted Conversation.Comment -> Series
commentData t =
    bylineData c.author c.association
        <> "created_at" .= Field.encode Field.time c.createdAt
        <> "body" .= c.body
        <> visibilityData c.visibility
  where
    c = Conversation.trustedValue t

-- | An app bot's comment: its login, time, body and whether it is hidden.
botData :: Conversation.BotComment -> Series
botData b =
    "login" .= b.login
        <> "created_at" .= Field.encode Field.time b.createdAt
        <> "body" .= b.body
        <> visibilityData b.visibility

-- | 'botData''s inverse.
botOf :: Object -> Parser Conversation.BotComment
botOf o =
    Conversation.BotComment
        <$> o .: "login"
        <*> (o .: "created_at" >>= named "time" (Field.decode Field.time))
        <*> o .: "body"
        <*> visibilityOf o

visibilityData :: Conversation.Visibility -> Series
visibilityData = \case
    Conversation.Shown -> mempty
    Conversation.Hidden reason ->
        "hidden" .= True
            <> foldMap (\(Conversation.Reason r) -> "hidden_reason" .= r) reason

-- | 'visibilityData''s inverse.
visibilityOf :: Object -> Parser Conversation.Visibility
visibilityOf o =
    o .:? "hidden" >>= \case
        Nothing -> pure Conversation.Shown
        Just True -> Conversation.Hidden . fmap Conversation.Reason <$> o .:? "hidden_reason"
        Just False -> fail "\"hidden\" is true or left out"

-- | Who wrote a text: ours (@viewer@) or by a @login@, and their tie to the repository.
bylineData :: Conversation.Author -> Conversation.Association -> Series
bylineData author association =
    ( case author of
        Conversation.Viewer -> "viewer" .= True
        Conversation.Login login -> "login" .= login
    )
        <> "association" .= Conversation.associationText association

-- | 'bylineData''s inverse.
bylineOf :: Object -> Parser (Conversation.Author, Conversation.Association)
bylineOf o = do
    viewer <- o .:? "viewer"
    login <- o .:? "login"
    author <- case (viewer, login) of
        (Just True, Nothing) -> pure Conversation.Viewer
        (Nothing, Just name) -> pure (Conversation.Login name)
        _ -> fail "a text is ours (\"viewer\") or by a \"login\""
    association <- Conversation.associationOf <$> o .: "association"
    pure (author, association)

entryKindText :: Conversation.EntryKind -> Text
entryKindText = \case
    Conversation.PrComment -> "comment"
    Conversation.ReviewBody -> "review"

conversationOf :: Value -> Parser Conversation.Conversation
conversationOf = withObject "conversation" $ \obj ->
    Conversation.Conversation
        <$> (obj .: "entries" >>= traverse entryOf)
        <*> (obj .: "threads" >>= traverse threadOf)
        -- Stored beside the conversation: the caller reads them.
        <*> pure []
        <*> obj .: "bullets_not_read"
        <*> (obj .: "comments_not_read" >>= ijsonNatural)
        <*> (obj .: "reviews_not_read" >>= ijsonNatural)
        <*> (obj .: "threads_not_read" >>= ijsonNatural)
        <*> (obj .: "untrusted" >>= ijsonNatural)
  where
    entryOf = withObject "entry" $ \o ->
        Conversation.Entry
            <$> (o .: "kind" >>= named "entry kind" (parseByName entryKindText))
            <*> trustedOf o
    -- The owner is rebuilt from the comments, never stored: they cannot disagree.
    threadOf = withObject "thread" $ \o -> do
        comments <- o .: "comments" >>= traverse (withObject "comment" trustedOf)
        Conversation.ReviewThread
            <$> ( o .:? "path" >>= \case
                    Just path -> Conversation.AtPath <$> pathNamed path
                    Nothing -> Conversation.AtOddPath <$> o .: "odd_path"
                )
            <*> ( maybe Conversation.OnFile Conversation.OnLine
                    <$> (o .:? "line" >>= traverse ijsonNatural)
                )
            <*> o .: "resolved"
            <*> o .: "outdated"
            <*> pure (threadOwner (map Conversation.trustedValue comments))
            <*> pure comments
            <*> (o .: "not_read" >>= ijsonNatural)
            <*> (o .: "untrusted" >>= ijsonNatural)
    trustedOf o = do
        (author, association) <- bylineOf o
        createdAt <- o .: "created_at" >>= named "time" (Field.decode Field.time)
        body <- o .: "body"
        visibility <- visibilityOf o
        maybe
            (fail "a comment the gather would not trust")
            pure
            ( Conversation.trusted
                id
                Conversation.Comment {author, association, createdAt, body, visibility}
            )
