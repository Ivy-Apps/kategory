module Processes.Hooks.Workflows.ListenerSpec (spec) where

import Codec.Compression.GZip qualified as GZip
import Data.Aeson (Value, decode)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Value (Object, String))
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (for_)
import Facts.Usage.Data.Stored.Usage (OtlpUsage (..))
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Network.HTTP.Types (Header, Status (statusCode))
import Processes.Hooks.Workflows.Listener
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "parsePort" $ do
        it "reads a port from 1 to 65535" $
            map portNumber <$> traverse parsePort ["1", "4318", "65535"]
                `shouldBe` Just [1, 4318, 65535]
        it "refuses 0, past 65535 and a non-number" $
            for_ ["0", "65536", "-1", "x", ""] $
                \raw -> parsePort raw `shouldBe` Nothing
        it "names the range it reads" $
            portRangeText `shouldBe` "1 to 65535"

    describe "decide" $ do
        it "accepts a POST of JSON to /v1/logs naming this loopback port" $
            decide port exporting `shouldBe` Accept Identity
        it "accepts localhost in any case and a media type's parameters" $
            decide
                port
                ( with
                    [host "LocalHost:4318", ("Content-Type", "application/json; charset=utf-8")]
                )
                `shouldBe` Accept Identity
        it "reads gzip and x-gzip in any case, and identity" $
            for_ [("GZIP", Gzip), ("x-gzip", Gzip), ("identity", Identity)] $ \(name, encoding) ->
                decide port (with [("Content-Encoding", name)]) `shouldBe` Accept encoding
        it "refuses another encoding" $
            for_ ["br", "gzip, gzip"] $ \name ->
                decide port (with [("Content-Encoding", name)])
                    `shouldBe` Refuse UnknownEncoding
        it "refuses another path" $
            decide port exporting {path = ["v1", "traces"]} `shouldBe` Refuse NotFound
        it "refuses another method" $
            decide port exporting {method = "GET"} `shouldBe` Refuse NotPost
        it "refuses any request with an Origin, as only a browser sends one" $
            decide port (with [("Origin", "http://127.0.0.1:4318")])
                `shouldBe` Refuse FromBrowser
        it "refuses a Host that names another name or port (DNS rebinding)" $
            for_ ["evil.example:4318", "127.0.0.1:4319", "127.0.0.1"] $ \name ->
                decide port (with [host name]) `shouldBe` Refuse ForeignHost
        it "refuses no Host and two" $ do
            decide port (headed [json]) `shouldBe` Refuse NoSingleHost
            decide port (headed [json, host local, host local])
                `shouldBe` Refuse NoSingleHost
        it "refuses a body that is not JSON" $ do
            decide port (with [("Content-Type", "text/plain")]) `shouldBe` Refuse NotJson
            decide port (headed [host local]) `shouldBe` Refuse NotJson

    describe "batch" $ do
        it "inflates gzip to what the plain body decodes to" $ hedgehog $ do
            body <-
                forAll (Gen.element [empty, envelopeError, "{\"resourceLogs\":[]}", "nonsense"])
            batch Gzip (GZip.compress body) === batch Identity body
        it "reads an empty export as no rows" $
            batch Identity empty `shouldBe` Right OtlpUsage {rows = [], rejected = 0}
        it "refuses a body that is not OTLP as its envelope error" $
            batch Identity envelopeError `shouldSatisfy` \case
                Left (BadEnvelope _) -> True
                _ -> False
        it "refuses gzip that does not inflate" $
            batch Gzip "not gzip" `shouldBe` Left CorruptGzip
        it "stops a body inflating past 64 MiB (CWE-409)" $
            batch Gzip (GZip.compress (LBS.replicate (64 * 1024 * 1024 + 1) 32))
                `shouldBe` Left TooLarge
        it "inflates a body of exactly 64 MiB" $
            batch Gzip (GZip.compress (LBS.replicate (64 * 1024 * 1024) 32))
                `shouldBe` batch Identity (LBS.replicate (64 * 1024 * 1024) 32)

    describe "reply" $ do
        it "answers a stored batch 200 with OTLP's empty response" $
            (statusOf (Stored 0), (reply (Stored 0)).body) `shouldBe` (200, "{}")
        it "counts dropped records as OTLP's partial success, its int64 a string" $ do
            statusOf (Stored 2) `shouldBe` 200
            ( decode (reply (Stored 2)).body
                    >>= field "partialSuccess"
                    >>= field "rejectedLogRecords"
                )
                `shouldBe` Just (String "2")
        it "answers each refusal its status, with an OTLP Status message" $
            for_ refusals $ \(refusal, status) -> do
                statusOf (Refused refusal) `shouldBe` status
                (decode (reply (Refused refusal)).body >>= field "message") `shouldSatisfy` \case
                    Just (String _) -> True
                    _ -> False
        it "names the method served on a 405 and the encoding on a 415" $ do
            lookup "Allow" (reply (Refused (HeadRefused NotPost))).headers
                `shouldBe` Just "POST"
            lookup "Accept-Encoding" (reply (Refused (HeadRefused UnknownEncoding))).headers
                `shouldBe` Just "gzip"
  where
    port = defaultPort
    local = "127.0.0.1:4318"
    exporting = headed exported
    exported = [host local, json]
    headed = Head "POST" ["v1", "logs"]
    with :: [Header] -> Head
    with extra = headed (extra <> [h | h@(name, _) <- exported, name `notElem` map fst extra])
    host = ("Host",)
    json = ("Content-Type", "application/json")
    empty = "{}"
    envelopeError = "{\"resourceLogs\":{}}"
    statusOf = statusCode . (.status) . reply
    field :: KeyMap.Key -> Value -> Maybe Value
    field key = \case
        Object o -> KeyMap.lookup key o
        _ -> Nothing
    refusals =
        [ (HeadRefused NotFound, 404)
        , (HeadRefused NotPost, 405)
        , (HeadRefused FromBrowser, 403)
        , (HeadRefused ForeignHost, 403)
        , (HeadRefused NoSingleHost, 400)
        , (HeadRefused NotJson, 415)
        , (HeadRefused UnknownEncoding, 415)
        , (BodyRefused TooLarge, 413)
        , (BodyRefused CorruptGzip, 400)
        , (StoreUnavailable, 503)
        ]
