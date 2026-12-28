{- | What @state listener@ answers each request, decided purely: the OTLP/HTTP
JSON logs export Claude Code sends (opentelemetry.io/docs/specs/otlp), and
the browser defense a loopback port needs, since a web page may post to it.
"Processes.Hooks.Effects.Listener" serves it.
-}
module Processes.Hooks.Workflows.Listener (
    Port,
    portNumber,
    portText,
    defaultPort,
    parsePort,
    portRangeText,
    Head (..),
    Encoding (..),
    Verdict (..),
    decide,
    Refusal (..),
    HeadRefusal (..),
    BodyRefusal (..),
    wireCap,
    batch,
    Answer (..),
    Reply (..),
    reply,
) where

import Codec.Compression.Zlib.Internal (
    decompressST,
    defaultDecompressParams,
    foldDecompressStreamWithInput,
    gzipFormat,
 )
import Data.Aeson (Value, encode, object, (.=))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Char (toLower)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word16)
import Facts.Usage.Data.Stored.Usage (
    EnvelopeError,
    OtlpUsage,
    decodeOtlpLogs,
    envelopeErrorText,
 )
import Network.HTTP.Types (
    Header,
    HeaderName,
    Method,
    ResponseHeaders,
    Status,
    methodPost,
    status200,
    status400,
    status403,
    status404,
    status405,
    status413,
    status415,
    status503,
 )
import Network.HTTP.Types.Header (
    hAcceptEncoding,
    hAllow,
    hContentEncoding,
    hContentType,
    hHost,
    hOrigin,
 )
import Numeric.Natural (Natural)
import Shared.Stored.Words (tshow)
import Text.Read (readMaybe)

-- | A TCP port the listener binds, from 1: 0 asks the OS for any.
newtype Port = Port Word16
    deriving stock (Eq, Show)

portNumber :: Port -> Int
portNumber (Port n) = fromIntegral n

portText :: Port -> Text
portText = tshow . portNumber

-- | OTLP/HTTP's default port, which the exporter's endpoint names.
defaultPort :: Port
defaultPort = Port 4318

-- | A port from its decimal text, in 'portRangeText'.
parsePort :: Text -> Maybe Port
parsePort raw = case readMaybe (Text.unpack raw) :: Maybe Integer of
    Just n | n >= bound lowestPort, n <= bound highestPort -> Just (Port (fromIntegral n))
    _ -> Nothing
  where
    bound = toInteger . portNumber

-- | The ports 'parsePort' takes, as the help and its refusal name them.
portRangeText :: Text
portRangeText = portText lowestPort <> " to " <> portText highestPort

lowestPort, highestPort :: Port
lowestPort = Port 1
highestPort = Port maxBound

-- | What the decision reads of a request: all of it but the body.
data Head = Head {method :: Method, path :: [Text], headers :: [Header]}

-- | How the body is encoded on the wire.
data Encoding = Identity | Gzip
    deriving stock (Eq, Show)

-- | Whether the body is read at all.
data Verdict = Accept Encoding | Refuse HeadRefusal
    deriving stock (Eq, Show)

-- | Why a request is answered with no row stored, by the phase that refused it.
data Refusal
    = HeadRefused HeadRefusal
    | BodyRefused BodyRefusal
    | -- | The store could not take the batch now: OTLP's retryable answer.
      StoreUnavailable
    deriving stock (Eq, Show)

-- | Why a request's head is refused before its body is read.
data HeadRefusal
    = -- | No such path: the logs export is @/v1/logs@.
      NotFound
    | NotPost
    | -- | An @Origin@ header: only a browser sends one, and none may post here.
      FromBrowser
    | -- | A @Host@ that names no loopback name of this port: DNS rebinding.
      ForeignHost
    | NoSingleHost
    | NotJson
    | UnknownEncoding
    deriving stock (Eq, Show)

-- | Why a body read within its head's verdict holds no batch.
data BodyRefusal
    = -- | Over 'wireCap' on the wire or 'inflatedCap' inflated.
      TooLarge
    | CorruptGzip
    | BadEnvelope EnvelopeError
    deriving stock (Eq, Show)

{- | The verdict on a request to the listener on this port: the browser
checks first, then the body's type and encoding.
-}
decide :: Port -> Head -> Verdict
decide port request = either Refuse Accept $ do
    refuseUnless (request.path == ["v1", "logs"]) NotFound
    refuseUnless (request.method == methodPost) NotPost
    refuseUnless (null (valuesOf hOrigin)) FromBrowser
    host <- single NoSingleHost (valuesOf hHost)
    refuseUnless (lowered host `elem` loopbackHosts) ForeignHost
    contentType <- single NotJson (valuesOf hContentType)
    -- JSON only: OTLP says a server SHOULD take protobuf too, but Claude Code sends JSON as configured.
    refuseUnless (mediaType contentType == "application/json") NotJson
    case map lowered (valuesOf hContentEncoding) of
        [] -> Right Identity
        ["identity"] -> Right Identity
        ["gzip"] -> Right Gzip
        ["x-gzip"] -> Right Gzip
        _ -> Left UnknownEncoding
  where
    valuesOf :: HeaderName -> [ByteString]
    valuesOf name = [value | (key, value) <- request.headers, key == name]
    loopbackHosts =
        [ name <> ":" <> encodeUtf8 (portText port)
        | name <- ["127.0.0.1", "localhost"]
        ]
    mediaType = lowered . BS8.takeWhile (/= ';')
    lowered = BS8.map toLower . BS8.strip

refuseUnless :: Bool -> HeadRefusal -> Either HeadRefusal ()
refuseUnless holds refusal = if holds then Right () else Left refusal

single :: HeadRefusal -> [a] -> Either HeadRefusal a
single refusal = \case
    [one] -> Right one
    _ -> Left refusal

-- | The most bytes a body may have on the wire: 16 MiB.
wireCap :: Int64
wireCap = 16 * 1024 * 1024

{- | The most bytes a gzip body may inflate to: 64 MiB, OTLP's recommended
limit. Inflating stops there, so a small body that inflates without end
(CWE-409) costs no more.
-}
inflatedCap :: Int64
inflatedCap = 64 * 1024 * 1024

-- | A body read within 'wireCap', in this encoding, as the requests it holds.
batch :: Encoding -> LBS.ByteString -> Either BodyRefusal OtlpUsage
batch encoding body = do
    logs <- case encoding of
        Identity -> Right body
        Gzip -> inflated body
    first BadEnvelope (decodeOtlpLogs logs)

-- | A gzip body inflated, up to 'inflatedCap'.
inflated :: LBS.ByteString -> Either BodyRefusal LBS.ByteString
inflated =
    within 0 []
        . foldDecompressStreamWithInput
            More
            (const Done)
            (const Corrupt)
            (decompressST gzipFormat defaultDecompressParams)
  where
    within ::
        Int64 -> [ByteString] -> Inflating -> Either BodyRefusal LBS.ByteString
    within size chunks = \case
        Done -> Right (LBS.fromChunks (reverse chunks))
        Corrupt -> Left CorruptGzip
        More chunk rest
            | size' > inflatedCap -> Left TooLarge
            | otherwise -> within size' (chunk : chunks) rest
          where
            size' = size + fromIntegral (BS.length chunk)

-- | The inflated stream, read lazily so a bomb stops at the cap.
data Inflating = More ByteString Inflating | Done | Corrupt

-- | What the listener answers: a refusal, or the batch stored, with how many records it dropped.
data Answer = Refused Refusal | Stored Natural
    deriving stock (Eq, Show)

-- | An HTTP response: every body is OTLP's JSON.
data Reply = Reply {status :: Status, headers :: ResponseHeaders, body :: LBS.ByteString}
    deriving stock (Eq, Show)

reply :: Answer -> Reply
reply = \case
    Stored 0 -> json status200 [] (object [])
    Stored dropped -> json status200 [] (partialSuccess dropped)
    Refused (HeadRefused refusal) -> headRefused refusal
    Refused (BodyRefused refusal) -> bodyRefused refusal
    Refused StoreUnavailable -> refused status503 [] "the run store cannot take the batch now: retry"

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
    NotFound -> refused status404 [] "no such path: the OTLP logs export is POST /v1/logs"
    NotPost -> refused status405 [(hAllow, "POST")] "only POST is served"
    FromBrowser ->
        refused
            status403
            []
            "a request with an Origin header is refused: no web page may post here"
    ForeignHost ->
        refused
            status403
            []
            "the Host header must name this loopback port, as 127.0.0.1:<port> or localhost:<port>"
    NoSingleHost -> refused status400 [] "one Host header is required"
    NotJson -> refused status415 [] "only application/json is served (OTLP/HTTP JSON)"
    UnknownEncoding ->
        refused
            status415
            [(hAcceptEncoding, "gzip")]
            "Content-Encoding must be gzip or identity"

bodyRefused :: BodyRefusal -> Reply
bodyRefused = \case
    TooLarge ->
        refused
            status413
            []
            ( "the body is over "
                <> mebibytes wireCap
                <> ", or over "
                <> mebibytes inflatedCap
                <> " inflated"
            )
    CorruptGzip -> refused status400 [] "the gzip body does not inflate"
    BadEnvelope why -> refused status400 [] (envelopeErrorText why)
  where
    mebibytes bytes = tshow (bytes `div` (1024 * 1024)) <> " MiB"

refused :: Status -> ResponseHeaders -> Text -> Reply
refused status extra message = json status extra (object ["message" .= message])

json :: Status -> ResponseHeaders -> Value -> Reply
json status extra = Reply status ((hContentType, "application/json") : extra) . encode
