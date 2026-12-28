module Run.EventSpec (spec) where

import Data.ByteString qualified as ByteString
import Data.Text qualified as Text
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Engine.Run.Deadline (epochDeadline)
import Engine.Run.Stored.Event (childDeadline)
import Hedgehog (Gen, assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Id (SessionId (..), newSessionId, parseRunId, runIdText)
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

    describe "epochDeadline" $ do
        it "reads whole seconds since the Unix epoch" $
            epochDeadline "1796904000" `shouldBe` Just noon

        it "reads no deadline from text that is not digits alone" $
            map epochDeadline ["", "-5", " 5", "5 ", "1.5", "+5", "12abc", "2026-12-10"]
                `shouldBe` replicate 8 Nothing

    describe "childDeadline" $ do
        it
            "gives a child three quarters of the time from the run's start to its deadline"
            $ childDeadline noon (hoursAfter 4) `shouldBe` hoursAfter 3

        it "lies between the run's start and its deadline" . hedgehog $ do
            deadline <- forAll (genAfter noon)

            let child = childDeadline noon deadline
            assert (noon <= child && child <= deadline)

        it "is never earlier for a later deadline" . hedgehog $ do
            deadline <- forAll (genAfter (hoursAfter (-2)))
            later <- forAll (genAfter deadline)

            assert (childDeadline noon deadline <= childDeadline noon later)
  where
    noon = UTCTime (fromGregorian 2026 12 10) 43200
    hoursAfter hours = addUTCTime (hours * 3600) noon

-- | A time up to a day after this one, at whole milliseconds as a log keeps it.
genAfter :: UTCTime -> Gen UTCTime
genAfter at =
    (\ms -> addUTCTime (fromInteger ms / 1000) at)
        <$> Gen.integral (Range.linear 0 (86400 * 1000))
