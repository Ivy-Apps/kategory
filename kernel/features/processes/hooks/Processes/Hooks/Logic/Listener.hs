{- | What @state listener@ answers each request, decided purely: the OTLP/HTTP
JSON logs export Claude Code sends (opentelemetry.io/docs/specs/otlp), and
the browser defense a loopback port needs, since a web page may post to it.
"Processes.Hooks.View.Listener" writes the answer, "Processes.Hooks.Effects.Listener" serves it.
-}
module Processes.Hooks.Logic.Listener (
    Head (..),
    Encoding (..),
    Verdict (..),
    decide,
    Refusal (..),
    HeadRefusal (..),
    BodyRefusal (..),
    wireCap,
    inflatedCap,
    batch,
    Answer (..),
) where

import Codec.Compression.Zlib.Internal (
    decompressST,
    defaultDecompressParams,
    foldDecompressStreamWithInput,
    gzipFormat,
 )
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.CaseInsensitive (CI)
import Data.Char (toLower)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Facts.Usage.Api (EnvelopeError, OtlpUsage, decodeOtlpLogs)
import Numeric.Natural (Natural)
import Processes.Hooks.Data.Derived.Port (Port, portText)

-- | What the decision reads of a request: all of it but the body.
data Head = Head
    {method :: ByteString, path :: [Text], headers :: [(CI ByteString, ByteString)]}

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
    refuseUnless (request.method == "POST") NotPost
    refuseUnless (null (valuesOf "Origin")) FromBrowser
    host <- single NoSingleHost (valuesOf "Host")
    refuseUnless (lowered host `elem` loopbackHosts) ForeignHost
    contentType <- single NotJson (valuesOf "Content-Type")
    -- JSON only: OTLP says a server SHOULD take protobuf too, but Claude Code sends JSON as configured.
    refuseUnless (mediaType contentType == "application/json") NotJson
    case map lowered (valuesOf "Content-Encoding") of
        [] -> Right Identity
        ["identity"] -> Right Identity
        ["gzip"] -> Right Gzip
        ["x-gzip"] -> Right Gzip
        _ -> Left UnknownEncoding
  where
    valuesOf :: CI ByteString -> [ByteString]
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
