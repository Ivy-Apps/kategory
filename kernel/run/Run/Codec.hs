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
    decoderOf,
    eventNames,
    outcomeParsers,
) where

import Control.Applicative ((<|>))
import Data.Aeson (
    Object,
    eitherDecodeStrictText,
    (.=),
 )
import Data.Aeson.Encoding (
    encodingToLazyByteString,
    pair,
    pairs,
    unsafeToEncoding,
 )
import Data.Aeson.Types (Parser, Series, parseEither)
import Data.Bifunctor (first)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Lazy qualified as Lazy
import Data.Text.Lazy.Encoding qualified as Lazy
import Engine.Graph.Flow (unqualify)
import Engine.Graph.Step (eventText)
import Engine.Run.Codec (engineEventData, engineEventReaders)
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Engine.Run.Stored.Principal (parentRun)
import Engine.Store.EventRow (EventRow (..))
import Engine.Store.RunRow (RunRow (..))
import Engine.Store.Upcast (
    Cause (..),
    Upcasts (..),
    shipped,
    typeOf,
    upcastFrom,
    versionOf,
 )
import Facts.Feedback.Api (feedbackEventData, feedbackEventReaders)
import Facts.Gaps.Api (gapEventData, gapEventReaders)
import Facts.Notes.Api (noteEventData, noteEventReaders)
import Facts.Planning.Api (planningEventData, planningEventReaders)
import Facts.Questions.Api (questionEventData, questionEventReaders)
import Facts.Requirements.Api (requirementEventData, requirementEventReaders)
import Facts.Review.Api (
    render,
    reviewEventData,
    reviewEventReaders,
    threadOwner,
 )
import Facts.Roadmap.Api (roadmapEventData, roadmapEventDecoders)
import Facts.Workgraph.Api (workgraphEventData, workgraphEventReaders)
import Processes.Chief.Data.Stored.Codec (chiefEventData, chiefEventReaders)
import Processes.Handover.Data.Stored.Codec (
    handoutData,
    handoutReaders,
    handoverData,
    handoverReaders,
    selfResumeData,
    selfResumeReaders,
 )
import Processes.Hooks.Data.Stored.Codec (observationData, observationReaders)
import Run.Catalog (AnyOutcome, outcomeData, outcomeDecoders)
import Run.Event (Envelope (..), Event (..), Source (..), eventType)
import Run.Role (drawnDecoders)
import Shared.Stored.Field qualified as Field
import Shared.Stored.FlowName (flowText)
import Shared.Stored.Id (Digest)
import Shared.Stored.StepArtifact (runFlowName)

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
                , parentRunId = Field.encode Field.runId <$> parentRun start.principal
                , flow = flowText (runFlowName start.flow)
                , notesDir = Text.pack start.notes
                , createdAt = Field.encode Field.time e.ts
                }
    Envelope {} -> Nothing

{- | What a row reads as. Total: every row is one of these, so dump, reports
and SQL read any row, while an append refuses a run holding an 'Unknown'.
-}
data Decoded
    = Known Envelope
    | -- | A type that left the domain: the fold skips it.
      Retired RetiredEvent
    | {- | A row this kernel cannot read: an unknown type, another payload
      version, a dropped one, or a column or payload that does not fit.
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
    { eventType :: Text
    , schemaVersion :: Int64
    , payload :: Text
    , cause :: Cause
    }
    deriving stock (Eq, Show)

{- | The row read through these upcasts: its type renamed by the alias table
first, then retired, read, or unknown with its cause. The payload comes
before the other columns, so a bad column never hides a drop.
-}
decodeRow :: Upcasts -> EventRow -> Decoded
decodeRow upcasts row
    | Set.member kind upcasts.retired =
        maybe (unknown NotReadable) Retired $ do
            digest <- hookDigest
            pure RetiredEvent {eventType = kind, payload = row.payload, digest}
    | otherwise = either unknown Known $ do
        event <- decodePayload upcasts kind row.schemaVersion row.payload
        maybe (Left NotReadable) Right (envelopeOf event)
  where
    kind = typeOf upcasts row.eventType
    envelopeOf event = do
        run <- Field.decode Field.runId row.runId
        n <- Field.natural row.seq
        ts <- Field.decode Field.time row.time
        session <- traverse (Field.decode Field.session) row.sessionId
        sha <- traverse (Field.decode Field.sha) row.headSha
        source <- maybe Cli Hook <$> hookDigest
        pure Envelope {source, seq = n, ts, run, head = sha, session, event}
    -- Nothing when the column holds text that is no digest.
    hookDigest = traverse (Field.decode Field.digest) row.hookDigest
    unknown cause =
        Unknown
            UnknownEvent
                { eventType = row.eventType
                , schemaVersion = row.schemaVersion
                , payload = row.payload
                , cause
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
decodePayload :: Upcasts -> Text -> Int64 -> Text -> Either Cause Event
decodePayload upcasts kind version raw = do
    stored <- readable (eitherDecodeStrictText raw)
    today <- upcastFrom upcasts kind version stored
    readable (parseEither (eventOf kind) today)
  where
    readable = first (const NotReadable)

eventData :: Event -> Series
eventData = \case
    OfEngine event -> engineEventData event
    OfFeedback event -> feedbackEventData event
    OfGap event -> gapEventData event
    OfNote event -> noteEventData event
    OfPlanning event -> planningEventData event
    OfQuestion event -> questionEventData event
    OfRequirement event -> requirementEventData event
    OfReview event -> reviewEventData render event
    OfWorkgraph event -> workgraphEventData event
    Took _ outcome -> outcomeData outcome
    HandedOver handover -> handoverData handover
    Observed observation -> observationData observation
    SelfResumed step -> selfResumeData step
    HandedOut handout -> handoutData handout
    Chief event -> chiefEventData event
    Roadmap event -> roadmapEventData event

eventOf :: Text -> Object -> Parser Event
eventOf kind obj =
    maybe (fail ("unknown event type " <> show kind)) ($ obj) (decoderOf kind)

{- | The payload decoder of an event type by its name today, a step's with its
scopes, such as @round/draft.done@; none for a type this kernel does not know.
-}
decoderOf :: Text -> Maybe (Object -> Parser Event)
decoderOf kind =
    Map.lookup kind readerByType <|> (inScope <$> Map.lookup step outcomeParsers)
  where
    inScope parser = fmap (Took scope) . parser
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
        , owned OfPlanning planningEventReaders
        , owned OfQuestion questionEventReaders
        , owned OfRequirement requirementEventReaders
        , owned OfReview (reviewEventReaders threadOwner)
        , owned OfWorkgraph workgraphEventReaders
        , owned HandedOver handoverReaders
        , owned Observed observationReaders
        , owned SelfResumed selfResumeReaders
        , owned HandedOut handoutReaders
        , owned Chief chiefEventReaders
        , owned Roadmap roadmapEventDecoders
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
