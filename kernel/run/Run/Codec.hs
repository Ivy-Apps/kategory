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

import Data.Aeson ((.:), (.:?), (.=), Object, Value, eitherDecodeStrictText, withObject)
import Data.Aeson.Encoding (Encoding, encodingToLazyByteString, list, pair, pairs, unsafeToEncoding)
import Data.Aeson.Types (Parser, Series, parseEither)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Lazy qualified as Lazy
import Data.Text.Lazy.Encoding qualified as Lazy
import Engine.Graph.Flow (AgentRole (..), unqualify)
import Engine.Graph.Step (StateName (..), eventText)
import Engine.Run.Codec (engineEventData, engineEventReaders, handoverReasonText, weightData, weightOf)
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Engine.Run.Stored.Principal (Parent (..), Principal (..))
import Engine.Store.EventRow (EventRow (..))
import Engine.Store.RunRow (RunRow (..))
import Engine.Store.Upcast (Upcasts (..), shipped, typeOf, upcastFrom, versionOf)
import Facts.Feedback.Api (feedbackEventData, feedbackEventReaders)
import Facts.Gaps.Api (gapEventData, gapEventReaders)
import Facts.Notes.Api (noteEventData, noteEventReaders)
import Facts.Questions.Api (questionEventData, questionEventReaders)
import Facts.Requirements.Api (requirementEventData, requirementEventReaders)
import Facts.Review.Api (findingIdAt, findingIdData, render, repairData, repairOf, reviewEventData, reviewEventReaders, threadOwner)
import Facts.Workgraph.Api (workgraphEventData, workgraphEventReaders)
import Processes.Chief.Data.Stored.Event qualified as Chief
import Processes.Handbacks.Data.Stored.Refusal (RefusalCase (..), refusalCase, refusalCaseText)
import Processes.Handbacks.Data.Stored.Refusal qualified as HandbackRefusal
import Processes.Handover.Data.Stored.Handover (Handover (..))
import Processes.Handover.Data.Stored.SelfResume (Launch (..), SelfResume (..), Successor (..), Tokens (..), relayRefusalText, spawnRefusalText)
import Processes.Hooks.Data.Stored.Codec (watchdogWaitData, watchdogWaitOf)
import Processes.Hooks.Data.Stored.Observation (Observation (..), Quiet (..), WakeDecision (..), decisionReasonText, decisionText, errorKindText, sessionEndReasonText, sleepReasonText, wakeReasonText)
import Run.Catalog (AnyOutcome, outcomeData, outcomeDecoders)
import Run.Event (Envelope (..), Event (..), Source (..), eventType)
import Run.Role (drawnDecoders)
import Shared.Stored.Artifact (absPathText, sha256Text)
import Shared.Stored.Codec (childTaskRefOf, headShaIn, ijsonNatural, nonBlankAt, oneLineAt, pathOf, planFileAt, qidData, qidOf, replyData, replyOf, runIdOf, sessionAt, spanIdOf, taskRefData, taskRefOf, verbatimAt)
import Shared.Stored.Field qualified as Field
import Shared.Stored.FlowName (flowText)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.Id (AgentId (..), Digest, Key (..), SpanId (..), eventRefText, parseEventRef, runIdText)
import Shared.Stored.PlanFile qualified as Chief (PlanFile (..))
import Shared.Stored.StepArtifact (Url (..), named, parseRepo, repoText, runFlowName, tag, tagged, unknownCase, urlText)
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Text (oneLineText, parseVerbatim, verbatimText)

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
