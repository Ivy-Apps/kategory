-- | What @state listener@ writes back for each answer: OTLP/HTTP's JSON (opentelemetry.io/docs/specs/otlp).
module Processes.Hooks.View.Listener (
    Reply (..),
    Status (..),
    reply,
) where

import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.CaseInsensitive (CI)
import Data.Text (Text)
import Facts.Usage.Api (envelopeErrorText)
import Numeric.Natural (Natural)
import Processes.Hooks.Logic.Listener (
    Answer (..),
    BodyRefusal (..),
    HeadRefusal (..),
    Refusal (..),
    inflatedCap,
    wireCap,
 )
import Shared.Stored.Words (tshow)

-- | An HTTP response: every body is OTLP's JSON.
data Reply = Reply
    { status :: Status
    , headers :: [(CI ByteString, ByteString)]
    , body :: LBS.ByteString
    }
    deriving stock (Eq, Show)

-- | The statuses 'reply' answers with, by their code.
data Status
    = Status200
    | Status400
    | Status403
    | Status404
    | Status405
    | Status413
    | Status415
    | Status503
    deriving stock (Eq, Show)

reply :: Answer -> Reply
reply = \case
    Stored 0 -> json Status200 [] (object [])
    Stored dropped -> json Status200 [] (partialSuccess dropped)
    Refused (HeadRefused refusal) -> headRefused refusal
    Refused (BodyRefused refusal) -> bodyRefused refusal
    Refused StoreUnavailable -> refused Status503 [] "the run store cannot take the batch now: retry"

-- | OTLP's answer to a batch stored without this many of its records.
partialSuccess :: Natural -> Value
partialSuccess dropped =
    object
        [ "partialSuccess"
            .= object
                [ -- An int64 is a string in OTLP JSON.
                  "rejectedLogRecords" .= tshow dropped
                , "errorMessage"
                    .= (tshow dropped <> " model request log records were malformed and dropped")
                ]
        ]

headRefused :: HeadRefusal -> Reply
headRefused = \case
    NotFound -> refused Status404 [] "no such path: the OTLP logs export is POST /v1/logs"
    NotPost -> refused Status405 [("Allow", "POST")] "only POST is served"
    FromBrowser ->
        refused
            Status403
            []
            "a request with an Origin header is refused: no web page may post here"
    ForeignHost ->
        refused
            Status403
            []
            "the Host header must name this loopback port, as 127.0.0.1:<port> or localhost:<port>"
    NoSingleHost -> refused Status400 [] "one Host header is required"
    NotJson -> refused Status415 [] "only application/json is served (OTLP/HTTP JSON)"
    UnknownEncoding ->
        refused
            Status415
            [("Accept-Encoding", "gzip")]
            "Content-Encoding must be gzip or identity"

bodyRefused :: BodyRefusal -> Reply
bodyRefused = \case
    TooLarge ->
        refused
            Status413
            []
            ( "the body is over "
                <> mebibytes wireCap
                <> ", or over "
                <> mebibytes inflatedCap
                <> " inflated"
            )
    CorruptGzip -> refused Status400 [] "the gzip body does not inflate"
    BadEnvelope why -> refused Status400 [] (envelopeErrorText why)
  where
    mebibytes bytes = tshow (bytes `div` (1024 * 1024)) <> " MiB"

refused :: Status -> [(CI ByteString, ByteString)] -> Text -> Reply
refused status extra message = json status extra (object ["message" .= message])

json :: Status -> [(CI ByteString, ByteString)] -> Value -> Reply
json status extra = Reply status (("Content-Type", "application/json") : extra) . encode
