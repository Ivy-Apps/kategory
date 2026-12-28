{- | An envelope as an @events@ row and back, the @runs@ row its first
event makes, and the payload's JSON: one I-JSON object (RFC 7493) per event,
its keys by type. Every union is an object tagged by its @kind@ key (RFC
8927's discriminator); an enum is lowercase snake_case; an optional key is
left out, never null. The columns are "Shared.Stored.Field"'s.
-}
module Run.Codec (
    eventRow,
    runRow,
    Decoded (..),
    RetiredEvent (..),
    UnknownEvent (..),
    decodeRow,
    dumpLine,
    eventNames,
    outcomeParsers,
) where

import Control.Monad (when)
import Data.Aeson (
    Object,
    Value,
    eitherDecodeStrictText,
    withObject,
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
import Data.Aeson.Types (Parser, Series, parseEither)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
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
    toldData,
    toldOf,
    waitingText,
    weightData,
    weightOf,
 )
import Engine.Run.Stored.Child (Child (..), Said (..), Stop (..))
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
    parseHarness,
 )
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
import Facts.Gaps.Api (gapEventData, gapEventReaders)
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
import Facts.Review.Api (
    findingIdAt,
    findingIdData,
    render,
    repairData,
    repairOf,
    reviewEventData,
    reviewEventReaders,
    threadOwner,
 )
import Facts.Review.Data.Stored.Finding qualified as Review
import Facts.Workgraph.Api (WorkgraphEvent (..))
import Facts.Workgraph.Data.Stored.Codec (sliceEndingText, taskStateKind)
import Facts.Workgraph.Data.Stored.EpicMove (EpicMove (..))
import Facts.Workgraph.Data.Stored.Slice (
    Slice (..),
    SliceJob (..),
    SliceMove (..),
 )
import Facts.Workgraph.Data.Stored.TaskState (DepsEdit (..), TaskState (..))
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
    Artifact (File),
    FileArtifact (..),
    FileRef (..),
    Size (..),
    absPathText,
    fileKindText,
    parseSha256,
    parseUri,
    sha256Text,
    uriText,
    urlKindText,
 )
import Shared.Stored.Artifact qualified as Registry (Artifact (Url))
import Shared.Stored.Codec (
    bothOrNeither,
    breakdownSeqOf,
    childOf,
    childTaskRefOf,
    headShaAt,
    headShaIn,
    ijsonNatural,
    labelsData,
    labelsOf,
    lineKeyAt,
    linesData,
    linesOf,
    nonBlankAt,
    oneLineAt,
    pathNamed,
    pathOf,
    planFileAt,
    qidData,
    qidOf,
    replyData,
    replyOf,
    repoData,
    repoOf,
    requirementIdAt,
    requirementIdData,
    reviewsData,
    runFlowOf,
    runIdOf,
    sessionAt,
    spanIdOf,
    taskOf,
    taskRefData,
    taskRefOf,
    tierData,
    tierNamed,
    tierOf,
    verbatimAt,
 )
import Shared.Stored.Field qualified as Field
import Shared.Stored.FilePath qualified as Review (lineNumber)
import Shared.Stored.FlowName (flowText)
import Shared.Stored.Fuel (Area, parseByName)
import Shared.Stored.IJson (ijsonOf, ijsonValue)
import Shared.Stored.Id (
    AgentId (..),
    Digest,
    Key (..),
    SliceId,
    SpanId (..),
    eventIdText,
    eventRefText,
    parseEventId,
    parseEventRef,
    parseSliceId,
    runIdText,
    sliceIdText,
 )
import Shared.Stored.LineCounts (LineCounts (..))
import Shared.Stored.PlanFile qualified as Chief (PlanFile (..))
import Shared.Stored.Problem (Problem (..))
import Shared.Stored.QId (qidText)
import Shared.Stored.Quote qualified as Verification (Quote (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    Check (..),
    EpicName,
    Label (..),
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
import Shared.Stored.Text (oneLineText, parseVerbatim, verbatimText)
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
    OfEngine event -> engineEventData event
    OfFeedback event -> feedbackEventData event
    OfGap event -> gapEventData event
    OfNote event -> noteEventData event
    OfQuestion event -> questionEventData event
    OfRequirement event -> requirementEventData event
    OfReview event -> reviewEventData render event
    OfWorkgraph event -> workgraphEventData event
    Took _ outcome -> outcomeData outcome
    HandedOver handover -> handoverData handover
    Observed observation -> observationData observation
    SelfResumed step -> selfResumeData step
    Chief event -> chiefEventData event

eventOf :: Text -> Object -> Parser Event
eventOf kind obj = case Map.lookup kind readerByType of
    Just reader -> reader obj
    Nothing -> case Map.lookup step outcomeParsers of
        Just parser -> Took scope <$> parser obj
        Nothing -> fail ("unknown event type " <> show kind)
  where
    (scope, step) = unqualify kind

{- | Every kernel event type, each to be named once: a repeat stands here
twice, where 'readerByType' keeps the last in silence. Outcomes are
'outcomeParsers'.
-}
eventNames :: [Text]
eventNames = map fst eventReaders

readerByType :: Map Text (Object -> Parser Event)
readerByType = Map.fromList eventReaders

eventReaders :: [(Text, Object -> Parser Event)]
eventReaders =
    concat
        [ owned OfEngine engineEventReaders
        , owned OfFeedback feedbackEventReaders
        , owned OfGap gapEventReaders
        , owned OfNote noteEventReaders
        , owned OfQuestion questionEventReaders
        , owned OfRequirement requirementEventReaders
        , owned OfReview (reviewEventReaders threadOwner)
        , owned OfWorkgraph workgraphEventReaders
        , owned HandedOver handoverReaders
        , owned Observed observationReaders
        , owned SelfResumed selfResumeReaders
        , owned Chief chiefEventReaders
        ]

-- | An owner's readers, each reading the joined event.
owned ::
    (event -> Event) ->
    [(Text, Object -> Parser event)] ->
    [(Text, Object -> Parser Event)]
owned wrap readers = [(name, fmap wrap . reader) | (name, reader) <- readers]

{- | Keyed by the event names the layers give each outcome, so a renamed
outcome changes the wire with it. A step inside a scope logs its outcome
under the qualified name, @security/review.rows@.
-}
outcomeParsers :: Map Text (Object -> Parser AnyOutcome)
outcomeParsers = Map.fromList (map (first eventText) (outcomeDecoders <> drawnDecoders))

engineEventData :: EngineEvent -> Series
engineEventData = \case
    Started start ->
        "flow" .= flowText (runFlowName start.flow)
            <> "notes_dir" .= start.notes
            <> "worktree" .= absPathText start.worktree
            <> repoData start.repo
            <> foldMap (("deadline" .=) . Field.encode Field.time) start.deadline
            <> reviewsData start.flow
            <> pair "principal" (principalEncoding start.principal)
            <> "interface" .= map opText (Set.toList start.interface)
    Extended why -> "reason" .= why
    Stopped stop -> stopData causeText stop
    Reopened why -> "reason" .= why
    Overridden (StateName to) why -> "to" .= to <> "reason" .= why
    Refused note ->
        "code" .= note.code.codeText <> "message" .= note.message <> "fix" .= note.fix
    Restarted -> mempty
    WorkerHandedBack (AgentRole role) line -> "role" .= role <> "line" .= oneLineText line
    AgentEnded agent -> "agent" .= agent.agentIdText
    Voided n why -> "seq" .= n <> "reason" .= why
    WorktreeMoved worktree repo -> "worktree" .= absPathText worktree <> repoData repo
    SessionStarted session ->
        "harness" .= (\(Harness name) -> name) session.harness
            <> foldMap (("transcript_path" .=) . absPathText) session.transcript
            <> foldMap (("launch_dir" .=) . absPathText) session.launchDir
            <> "source" .= triggerText session.trigger
            <> modelData session.model
            <> case session.trigger of
                ByInit agent -> foldMap (("agent" .=) . (.agentIdText)) agent
                ByHarness _ -> mempty
    -- The family only when it is not the role itself, as a line without it reads.
    SpanStarted start ->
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
    SpanEnded ended ending response head' ->
        "span" .= ended.spanSeq
            <> endingData ending
            <> responseData response
            <> foldMap (("head_revision" .=) . Field.encode Field.sha) head'
    SpanBound bound agent -> "span" .= bound.spanSeq <> "agent" .= agent.agentIdText
    Launched launch ->
        "repo" .= repoText launch.repo
            <> "worktree" .= absPathText launch.worktree
            <> "branch" .= Artifact.branchText launch.branch
            <> "title" .= Artifact.nonBlankText launch.title
            <> "session_id" .= Field.encode Field.session launch.session

engineEventReaders :: [(Text, Object -> Parser EngineEvent)]
engineEventReaders =
    [ ("started", fmap Started . startOf)
    , ("extend", \obj -> Extended <$> obj .: "reason")
    , ("stop", fmap Stopped . stopOf causeText)
    , ("reopened", \obj -> Reopened <$> obj .: "reason")
    ,
        ( "overridden"
        , \obj ->
            Overridden . StateName
                <$> obj .: "to"
                <*> obj .: "reason"
        )
    , {- The required @code@ changes v1 in place, against the rule that a new
      required key bumps the version: no store with the older shape shipped
      (kernel-v2.db is the epic's only), so no reader meets a row without it.
      -}

        ( "refused"
        , \obj ->
            Refused
                <$> (Note . RefusalCode <$> obj .: "code" <*> obj .: "message" <*> obj .: "fix")
        )
    , ("restarted", \_ -> pure Restarted)
    ,
        ( "worker_handed_back"
        , \obj ->
            WorkerHandedBack . AgentRole
                <$> obj .: "role"
                <*> oneLineAt "line" obj
        )
    , ("agent_ended", \obj -> AgentEnded . AgentId <$> obj .: "agent")
    ,
        ( "voided"
        , \obj ->
            Voided
                <$> (obj .: "seq" >>= ijsonNatural)
                <*> obj .: "reason"
        )
    ,
        ( "worktree_moved"
        , \obj ->
            WorktreeMoved
                <$> (obj .: "worktree" >>= pathOf)
                <*> repoOf obj
        )
    ,
        ( "session_started"
        , \obj ->
            SessionStarted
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
    , -- A line without a family, as every line before families, is its role's own.

        ( "span_started"
        , \obj -> do
            role <- AgentRole <$> obj .: "agent_role"
            family <- maybe role AgentRole <$> obj .:? "agent_family"
            SpanStarted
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
            SpanEnded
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
            SpanBound
                <$> (obj .: "span" >>= spanIdOf)
                <*> (AgentId <$> obj .: "agent")
        )
    ,
        ( "launched"
        , \obj ->
            Launched
                <$> ( AgentLaunch
                        <$> (obj .: "repo" >>= named "repo" parseRepo)
                        <*> (obj .: "worktree" >>= pathOf)
                        <*> (Branch <$> obj .: "branch")
                        <*> nonBlankAt "title" obj
                        <*> sessionAt obj
                    )
        )
    ]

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

opText :: Op -> Text
opText = \case
    AskUser -> "ask_user"
    Await -> "await"
    Notify -> "notify"
    Hooks -> "hooks"
    Background -> "background"
    Spawner -> "spawner"
    Continuer -> "continuer"

workgraphEventData :: WorkgraphEvent -> Series
workgraphEventData = \case
    Spawned child -> spawnedData child
    Spawning ref -> taskRefData ref
    Resumed child ref -> "child" .= runIdText child <> foldMap taskRefData ref
    Gone child cause -> "child" .= runIdText child <> goneData cause
    HandedBack child ref said -> "child" .= runIdText child <> foldMap taskRefData ref <> saidData said
    TaskMoved ref moved -> taskRefData ref <> pair "state" (taskStateEncoding moved)
    Held ref url -> taskRefData ref <> urlData url
    ActedOn ref url -> taskRefData ref <> urlData url
    TaskAdded n task -> "breakdown" .= n <> pair "task" (taskEncoding task)
    TaskChanged n task -> "breakdown" .= n <> pair "task" (taskEncoding task)
    TaskDropped ref -> taskRefData ref
    EpicMoved epic move ->
        "epic" .= Artifact.epicNameText epic <> case move of
            Opens repo branch -> "repo" .= repoText repo <> "branch" .= Artifact.branchText branch
            Readies pr -> "pr_url" .= urlText pr
            Merges -> mempty
    TaskHead ref sha -> taskRefData ref <> "head_sha" .= Field.encode Field.sha sha
    TaskBaseChanged ref base reason deps ->
        taskRefData ref
            <> Artifact.baseData base
            <> "reason" .= Artifact.nonBlankText reason
            <> depsData deps
    SliceAdded slice -> sliceData slice
    SliceChanged slice -> sliceData slice
    SliceDropped slice -> "slice" .= sliceIdText slice
    SliceMoved slice move ->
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

workgraphEventReaders :: [(Text, Object -> Parser WorkgraphEvent)]
workgraphEventReaders =
    [ {- The required @breakdown@ beside a task, through @task_added@, changes v1
      in place, as @refused@'s @code@ does: no store with the older shape shipped.
      -}
      ("spawned", fmap Spawned . spawnedOf)
    , ("spawning", fmap Spawning . taskRefOf)
    ,
        ( "resumed"
        , \obj -> Resumed <$> childOf obj <*> childTaskRefOf obj
        )
    ,
        ( "gone"
        , \obj -> Gone <$> childOf obj <*> goneOf obj
        )
    ,
        ( "handed_back"
        , \obj ->
            HandedBack
                <$> childOf obj
                <*> childTaskRefOf obj
                <*> saidOf obj
        )
    ,
        ( "task"
        , \obj ->
            TaskMoved
                <$> taskRefOf obj
                <*> (obj .: "state" >>= taskStateOf)
        )
    ,
        ( "held"
        , \obj -> Held <$> taskRefOf obj <*> urlOf obj
        )
    ,
        ( "acted"
        , \obj -> ActedOn <$> taskRefOf obj <*> urlOf obj
        )
    ,
        ( "task_added"
        , \obj ->
            TaskAdded
                <$> breakdownSeqOf obj
                <*> (obj .: "task" >>= Artifact.taskOf)
        )
    ,
        ( "task_changed"
        , \obj ->
            TaskChanged
                <$> breakdownSeqOf obj
                <*> (obj .: "task" >>= Artifact.taskOf)
        )
    , ("task_dropped", fmap TaskDropped . taskRefOf)
    ,
        ( "epic_opened"
        , \obj ->
            EpicMoved
                <$> epicOf obj
                <*> ( Opens
                        <$> (obj .: "repo" >>= named "repo" parseRepo)
                        <*> (Branch <$> obj .: "branch")
                    )
        )
    ,
        ( "epic_ready"
        , \obj ->
            EpicMoved
                <$> epicOf obj
                <*> (Readies . Url <$> obj .: "pr_url")
        )
    ,
        ( "epic_merged"
        , \obj -> EpicMoved <$> epicOf obj <*> pure Merges
        )
    ,
        ( "task_head"
        , \obj ->
            TaskHead
                <$> taskRefOf obj
                <*> headShaAt obj
        )
    ,
        ( "task_base_changed"
        , \obj ->
            TaskBaseChanged
                <$> taskRefOf obj
                <*> (obj .: "base" >>= Artifact.baseOf)
                <*> (obj .: "reason" >>= named "reason" Artifact.parseNonBlank)
                <*> (maybe DepsKept (DepsSet . Set.fromList . map TaskId) <$> obj .:? "deps")
        )
    , ("slice_added", fmap SliceAdded . sliceOf)
    , ("slice_changed", fmap SliceChanged . sliceOf)
    , ("slice_dropped", fmap SliceDropped . sliceIdAt)
    ,
        ( "slice_spawned"
        , \obj ->
            SliceMoved
                <$> sliceIdAt obj
                <*> (WorkerSent <$> (obj .: "version" >>= ijsonNatural))
        )
    ,
        ( "slice_stopped"
        , \obj ->
            SliceMoved <$> sliceIdAt obj <*> pure WorkerStopped
        )
    ,
        ( "slice_handed_back"
        , \obj ->
            SliceMoved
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
            SliceMoved
                <$> sliceIdAt obj
                <*> ( SliceMerged
                        <$> headShaAt obj
                        <*> lineCountsIn obj
                    )
        )
    ,
        ( "slice_worktree"
        , \obj ->
            SliceMoved
                <$> sliceIdAt obj
                <*> (WorktreeCut <$> (obj .: "worktree" >>= pathOf))
        )
    ]

epicOf :: Object -> Parser EpicName
epicOf obj = obj .: "epic" >>= named "epic name" Artifact.parseEpicName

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

sliceIdAt :: Object -> Parser SliceId
sliceIdAt obj = obj .: "slice" >>= sliceIdNamed

sliceIdNamed :: Text -> Parser SliceId
sliceIdNamed = either (fail . Text.unpack) pure . parseSliceId

-- | A diff's @files@ and its lines ('linesData').
lineCountsData :: LineCounts -> Series
lineCountsData counted = "files" .= counted.files <> linesData counted.lines

-- | @files@ and both line counts, or none of them where no count is known.
lineCountsIn :: Object -> Parser (Maybe LineCounts)
lineCountsIn obj =
    (,) <$> obj .:? "files" <*> linesOf obj
        >>= bothOrNeither "files" "lines added and removed"
        >>= traverse (\(files, counted) -> (`LineCounts` counted) <$> ijsonNatural files)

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

questionEventData :: QuestionEvent -> Series
questionEventData = \case
    Asked Asking {question, step = StateName step, from} labels ->
        qidData question.qid
            <> "question_kind" .= questionKindName question.kind
            <> "question" .= oneLineText question.text
            <> "step" .= step
            <> pair "from" (askerEncoding from)
            <> labelsData labels
    -- #360 writes the kind, though it is only ever Security.
    RetaggedSecurity qid -> qidData qid <> "question_kind" .= questionKindName Security
    RuledOn qid proposal ->
        qidData qid
            <> "answer" .= oneLineText proposal.answer
            <> "reason" .= oneLineText proposal.why
            <> "cost" .= oneLineText proposal.cost
            <> pair "basis" (basisEncoding proposal.basis)
            <> weightData proposal.weight
    Forwarded qid to -> qidData qid <> pair "to" (partyEncoding to)
    Answered qid reply by decider ->
        qidData qid
            <> replyData reply
            <> pair "by" (partyEncoding by)
            <> deciderData decider
    QuestionParked qid why -> qidData qid <> "reason" .= oneLineText why
    UserNeeded need ->
        "text" .= Artifact.nonBlankText need.text
            <> pair "blocks" (list (pairs . taskRefData) (Set.toList need.blocks))
            <> foldMap (("url" .=) . uriText) need.url
    UserNeededDone n note -> "need" .= n <> foldMap (("note" .=) . Artifact.nonBlankText) note

questionEventReaders :: [(Text, Object -> Parser QuestionEvent)]
questionEventReaders =
    [
        ( "asked"
        , \obj -> Asked <$> askingOf obj <*> labelsOf obj
        )
    ,
        ( "retagged"
        , \obj ->
            RetaggedSecurity
                <$> qidOf obj
                <* (obj .: "question_kind" >>= security)
        )
    ,
        ( "ruled"
        , \obj ->
            RuledOn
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
            Forwarded <$> qidOf obj <*> (obj .: "to" >>= partyOf)
        )
    ,
        ( "answered"
        , \obj ->
            Answered
                <$> qidOf obj
                <*> replyOf obj
                <*> (obj .: "by" >>= partyOf)
                <*> deciderOf obj
        )
    ,
        ( "parked"
        , \obj ->
            QuestionParked
                <$> qidOf obj
                <*> oneLineAt "reason" obj
        )
    ,
        ( "user_needed"
        , \obj ->
            UserNeeded
                <$> ( Need
                        <$> nonBlankAt "text" obj
                        <*> (Set.fromList <$> (obj .: "blocks" >>= traverse (withObject "block" taskRefOf)))
                        <*> (obj .:? "url" >>= traverse (named "absolute URI" parseUri))
                    )
        )
    ,
        ( "user_needed_done"
        , \obj ->
            UserNeededDone
                <$> (obj .: "need" >>= ijsonNatural)
                <*> (obj .:? "note" >>= traverse (named "note" Artifact.parseNonBlank))
        )
    ]

askingOf :: Object -> Parser Asking
askingOf obj = do
    qid <- qidOf obj
    kind <-
        obj .: "question_kind" >>= named "question kind" (parseByName questionKindName)
    question <- oneLineAt "question" obj
    step <- StateName <$> obj .: "step"
    from <- obj .: "from" >>= askerOf
    pure Asking {question = Question qid kind question, step, from}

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

requirementEventData :: RequirementEvent -> Series
requirementEventData = \case
    RequirementAdded rid requirement ->
        requirementIdData rid
            <> "source" .= Requirement.sourceText requirement.source
            <> "text" .= Artifact.nonBlankText requirement.text
    RequirementChanged rid text ->
        requirementIdData rid <> "text" .= Artifact.nonBlankText text
    RequirementDropped rid -> requirementIdData rid

requirementEventReaders :: [(Text, Object -> Parser RequirementEvent)]
requirementEventReaders =
    [
        ( "requirement_added"
        , \obj ->
            RequirementAdded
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
            RequirementChanged
                <$> requirementIdAt obj
                <*> nonBlankAt "text" obj
        )
    ,
        ( "requirement_dropped"
        , fmap RequirementDropped . requirementIdAt
        )
    ]

noteEventData :: NoteEvent -> Series
noteEventData = \case
    ArtifactLogged artifact from by labels tier ->
        artifactData artifact
            <> foldMap ("derived_from" .=) from
            <> foldMap (("span" .=) . (.spanSeq)) by
            <> labelsData labels
            <> tierData tier
    Noted topic text labels tier ->
        "topic" .= topic <> "text" .= text <> labelsData labels <> tierData tier
    -- The target is its line's seq in this run, as a void names its line.
    Retiered n tier -> "target" .= n <> tierData tier
    Instructed instruction replaces ->
        "instruction_kind" .= instructionKindText instruction.kind
            <> "text" .= verbatimText instruction.text
            <> foldMap (pair "about" . aboutEncoding) instruction.about
            <> foldMap ("replaces" .=) replaces
    StopgapSet at value reason ->
        stopgapAtData at
            <> "value" .= ijsonValue value
            <> "reason" .= Artifact.nonBlankText reason
    StopgapUnset at reason -> stopgapAtData at <> "reason" .= Artifact.nonBlankText reason

noteEventReaders :: [(Text, Object -> Parser NoteEvent)]
noteEventReaders =
    [
        ( "artifact"
        , \obj ->
            ArtifactLogged
                <$> artifactOf obj
                <*> (obj .:? "derived_from" >>= traverse ijsonNatural)
                <*> (obj .:? "span" >>= traverse spanIdOf)
                <*> labelsOf obj
                <*> tierOf obj
        )
    ,
        ( "note"
        , \obj ->
            Noted
                <$> obj .: "topic"
                <*> obj .: "text"
                <*> labelsOf obj
                <*> tierOf obj
        )
    ,
        ( "retiered"
        , \obj ->
            Retiered
                <$> (obj .: "target" >>= ijsonNatural)
                <*> (obj .: "tier" >>= tierNamed)
        )
    ,
        ( "instructed"
        , \obj ->
            Instructed
                <$> instructionOf obj
                <*> (obj .:? "replaces" >>= traverse ijsonNatural)
        )
    ,
        ( "stopgap_set"
        , \obj ->
            StopgapSet
                <$> stopgapAtOf obj
                <*> (obj .: "value" >>= either (fail . show) pure . ijsonOf)
                <*> nonBlankAt "reason" obj
        )
    ,
        ( "stopgap_unset"
        , \obj ->
            StopgapUnset
                <$> stopgapAtOf obj
                <*> nonBlankAt "reason" obj
        )
    ]

-- | A stopgap's key, and its task when it is a task's, as a child's task is written.
stopgapAtData :: StopgapAt -> Series
stopgapAtData at = "key" .= stopgapKeyText at.key <> foldMap taskRefData at.scope

stopgapAtOf :: Object -> Parser StopgapAt
stopgapAtOf obj =
    flip StopgapAt
        <$> (obj .: "key" >>= named "stopgap key" parseStopgapKey)
        <*> childTaskRefOf obj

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

feedbackEventData :: FeedbackEvent -> Series
feedbackEventData = \case
    FedBack sentiment text ->
        "sentiment" .= sentimentText sentiment <> "text" .= Artifact.nonBlankText text

feedbackEventReaders :: [(Text, Object -> Parser FeedbackEvent)]
feedbackEventReaders =
    [ {- The @feedback@ shape changes v1 in place, as @refused@'s @code@ does:
      no store with the older shape shipped.
      -}

        ( "feedback"
        , \obj ->
            FedBack
                <$> (obj .: "sentiment" >>= named "sentiment" (parseByName sentimentText))
                <*> nonBlankAt "text" obj
        )
    ]

-- | A line of chief's inbox ('Processes.Chief.Data.Stored.Event').
chiefEventData :: Chief.ChiefEvent -> Series
chiefEventData = \case
    Chief.ItemsShown items -> pair "items" (list shownData (toList items))
    Chief.Acted act -> actData act

chiefEventReaders :: [(Text, Object -> Parser Chief.ChiefEvent)]
chiefEventReaders =
    [ ("items_shown", fmap Chief.ItemsShown . shownAt)
    , ("chief_acted", fmap Chief.Acted . actOf)
    ]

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

observationReaders :: [(Text, Object -> Parser Observation)]
observationReaders =
    [
        ( "agent_error"
        , \obj ->
            AgentErrored . maybe Main (AgentKey . AgentId)
                <$> obj .:? "agent"
                <*> (obj .: "error_type" >>= named "error type" (parseByName errorKindText))
                <*> obj .: "detail"
        )
    ,
        ( "session_ended"
        , \obj ->
            SessionEnded
                <$> ( obj .: "reason"
                        >>= named "session end reason" (parseByName sessionEndReasonText)
                    )
                <*> (obj .:? "context_peak_tokens" >>= traverse ijsonNatural)
        )
    , ("watchdog_wait", fmap WatchdogWaited . watchdogWaitOf)
    ,
        ( "wake_armed"
        , \obj -> WakeArmed . Quiet <$> (obj .: "after_seconds" >>= ijsonNatural)
        )
    ,
        ( "wake_checked"
        , \obj ->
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
    , ("handover_context", fmap HandoverContext . inputTokensAt)
    , ("resume_context", fmap ResumeContext . inputTokensAt)
    ,
        ( "item_loaded"
        , \obj ->
            ItemLoaded
                <$> (obj .: "seq" >>= ijsonNatural)
                <*> tokensAt obj
        )
    ,
        ( "handback_refused"
        , \obj ->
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
            HandbackRepaired . AgentRole
                <$> obj .: "role"
                <*> findingIdAt obj
                <*> repairOf obj
        )
    ]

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

handoverData :: Handover -> Series
handoverData handover =
    "reason" .= handoverReasonText handover.reason
        <> "summary" .= verbatimText handover.summary
        <> "next_steps" .= fmap verbatimText handover.next

handoverReaders :: [(Text, Object -> Parser Handover)]
handoverReaders =
    [
        ( "handover"
        , \obj ->
            Handover
                <$> (obj .: "reason" >>= named "handover reason" (parseByName handoverReasonText))
                <*> verbatimAt "summary" obj
                <*> (obj .: "next_steps" >>= traverse (named "verbatim words" parseVerbatim))
        )
    ]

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

selfResumeReaders :: [(Text, Object -> Parser SelfResume)]
selfResumeReaders =
    [ ("hard_stop_crossed", fmap HardStopCrossed . tokensAt)
    , ("drain_started", fmap DrainStarted . tokensAt)
    ,
        ( "spawn_refused"
        , \obj ->
            SpawnRefused . fmap AgentRole
                <$> obj .:? "role"
                <*> (obj .: "reason" >>= named "spawn refusal" (parseByName spawnRefusalText))
        )
    , ("drain_finished", \_ -> pure DrainFinished)
    ,
        ( "successor_launched"
        , \obj ->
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
            RelayRefused
                <$> (obj .: "reason" >>= named "relay refusal" (parseByName relayRefusalText))
        )
    , ("predecessor_ended", \_ -> pure PredecessorEnded)
    , ("revived", \_ -> pure Revived)
    ]

tokensAt :: Object -> Parser Tokens
tokensAt obj = Tokens <$> (obj .: "tokens" >>= ijsonNatural)

inputTokensAt :: Object -> Parser Tokens
inputTokensAt obj = Tokens <$> (obj .: "input_tokens" >>= ijsonNatural)
