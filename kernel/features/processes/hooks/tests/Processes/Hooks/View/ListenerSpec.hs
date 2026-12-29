module Processes.Hooks.View.ListenerSpec (spec) where

import Data.Aeson (Value, decode)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Value (Object, String))
import Data.Foldable (for_)
import Processes.Hooks.Logic.Listener (
    Answer (..),
    BodyRefusal (..),
    HeadRefusal (..),
    Refusal (..),
 )
import Processes.Hooks.View.Listener
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec =
    describe "reply" $ do
        it "answers a stored batch 200 with OTLP's empty response" $
            (statusOf (Stored 0), (reply (Stored 0)).body) `shouldBe` (Status200, "{}")
        it "counts dropped records as OTLP's partial success, its int64 a string" $ do
            statusOf (Stored 2) `shouldBe` Status200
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
    statusOf = (.status) . reply
    field :: KeyMap.Key -> Value -> Maybe Value
    field key = \case
        Object o -> KeyMap.lookup key o
        _ -> Nothing
    refusals =
        [ (HeadRefused NotFound, Status404)
        , (HeadRefused NotPost, Status405)
        , (HeadRefused FromBrowser, Status403)
        , (HeadRefused ForeignHost, Status403)
        , (HeadRefused NoSingleHost, Status400)
        , (HeadRefused NotJson, Status415)
        , (HeadRefused UnknownEncoding, Status415)
        , (BodyRefused TooLarge, Status413)
        , (BodyRefused CorruptGzip, Status400)
        , (StoreUnavailable, Status503)
        ]
