module Shared.Stored.IdSpec (spec) where

import Data.ByteString qualified as ByteString
import Data.Text qualified as Text
import Hedgehog (assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Id (newSessionId)
import Shared.Stored.Id (SessionId (..), parseRunId, runIdText)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Run.Event" $ do
    it "refuses run id h, whose CLI ids would spell hook ids" $
        parseRunId "h" `shouldBe` Nothing

    it "refuses a run id holding a colon, as h:1 would spell a hook id" $
        parseRunId "h:1" `shouldBe` Nothing

    it "refuses an empty run id" $
        parseRunId "" `shouldBe` Nothing

    it "takes a short random run id as written" $
        runIdText <$> parseRunId "r7f2" `shouldBe` Just "r7f2"

    describe "newSessionId" $ do
        it "sets the version and variant bits over the bytes, and keeps the rest" $
            map
                (newSessionId . ByteString.pack)
                [replicate 16 0x00, replicate 16 0xff, [0x00, 0x11 .. 0xff]]
                `shouldBe` map
                    SessionId
                    [ "00000000-0000-4000-8000-000000000000"
                    , "ffffffff-ffff-4fff-bfff-ffffffffffff"
                    , "00112233-4455-4677-8899-aabbccddeeff"
                    ]

        it "is a lowercase version 4 UUID for any bytes (RFC 9562 5.4)" . hedgehog $ do
            SessionId uuid <- newSessionId <$> forAll (Gen.bytes (Range.singleton 16))
            let groups = Text.splitOn "-" uuid
            map Text.length groups === [8, 4, 4, 4, 12]
            assert (all (Text.all (`elem` ("0123456789abcdef" :: String))) groups)
            Text.index uuid 14 === '4'
            assert (Text.index uuid 19 `elem` ("89ab" :: String))
