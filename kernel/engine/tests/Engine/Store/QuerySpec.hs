-- | A report's @--since@ and @--until@: an RFC 3339 date-time or a date, as the store's UTC text; a usage range's bounds.
module Engine.Store.QuerySpec (spec) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (
    UTCTime (..),
    addDays,
    addUTCTime,
    fromGregorian,
    nominalDay,
    showGregorian,
 )
import Engine.Store.Query (
    Bounds (..),
    Period (..),
    Range (..),
    boundsAt,
    parseSince,
    parseUntil,
 )
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Field qualified as Field
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "boundsAt" $ do
        let at = stored . parseSince
            encoded bounds =
                ( Field.encode Field.time <$> bounds.since
                , Field.encode Field.time <$> bounds.until
                )
            now = fromMaybe (error "a time") (parseSince "2026-12-16T12:00:00Z")
        it "keeps --since and --until as given, whatever the time" $
            map
                (encoded . boundsAt now)
                [ Between Nothing Nothing
                , Between (parseSince "2026-12-01T00:00:00Z") Nothing
                , Between Nothing (parseUntil "2026-12-02T00:00:00Z")
                , Between (parseSince "2026-12-01T00:00:00Z") (parseUntil "2026-12-02T00:00:00Z")
                ]
                `shouldBe` [ (Nothing, Nothing)
                           , (at "2026-12-01T00:00:00Z", Nothing)
                           , (Nothing, at "2026-12-02T00:00:00Z")
                           , (at "2026-12-01T00:00:00Z", at "2026-12-02T00:00:00Z")
                           ]
        it "starts a --window its period before now, with no end" $
            map (encoded . boundsAt now . Trailing) [FiveHours, Week]
                `shouldBe` [ (at "2026-12-16T07:00:00Z", Nothing)
                           , (at "2026-12-09T12:00:00Z", Nothing)
                           ]
    describe "parseSince and parseUntil" $ do
        it "take Z, an offset and any fraction, as UTC" $
            map
                bothEnds
                [ "2026-11-27T09:00:00Z"
                , "2026-11-27T11:00:00.5+02:00"
                , "2026-11-27T09:00:00.123456Z"
                ]
                `shouldBe` map
                    (\time -> (Just time, Just time))
                    [ "2026-11-27T09:00:00.000Z"
                    , "2026-11-27T09:00:00.500Z"
                    , "2026-11-27T09:00:00.124Z"
                    ]

        it
            "round a fraction past the millisecond up, so an earlier stored time stays before it"
            $ bothEnds "2026-11-27T23:59:59.9995Z"
                `shouldBe` (Just "2026-11-28T00:00:00.000Z", Just "2026-11-28T00:00:00.000Z")

        it "take a date as its UTC day's start, and as the next day's" $
            map bothEnds ["2026-11-27", "2026-12-31", "2028-02-28"]
                `shouldBe` [ (Just "2026-11-27T00:00:00.000Z", Just "2026-11-28T00:00:00.000Z")
                           , (Just "2026-12-31T00:00:00.000Z", Just "2027-01-01T00:00:00.000Z")
                           , (Just "2028-02-28T00:00:00.000Z", Just "2028-02-29T00:00:00.000Z")
                           ]

        it "refuse what is neither a date nor a date-time" $
            map
                bothEnds
                ["yesterday", "2026-11-27T09:00:00", "2026-02-30", "2026-11", "2026-11-27Z"]
                `shouldBe` replicate 5 (Nothing, Nothing)

        it "hold exactly the times of a UTC day, given its date at both ends" . hedgehog $ do
            day <-
                (`addDays` fromGregorian 2000 1 1)
                    <$> forAll (Gen.integral (Range.linear 0 40000))
            -- The day's first and last instant, and the instant beyond each.
            offset <-
                forAll . Gen.choice $
                    [ Gen.element [-instant, 0, nominalDay - instant, nominalDay]
                    , (* instant) . fromInteger
                        <$> Gen.integral (Range.constant (negate picosADay) (2 * picosADay))
                    ]
            let time = addUTCTime offset (UTCTime day 0)
                date = Text.pack (showGregorian day)
            cover 5 "the day's first instant" (offset == 0)
            cover 5 "the day's last instant" (offset == nominalDay - instant)
            cover 5 "the instant before the day" (offset == -instant)
            cover 5 "the next day's first instant" (offset == nominalDay)
            cover 10 "in the day" (utctDay time == day)
            cover 10 "before the day" (utctDay time < day)
            cover 10 "after the day" (utctDay time > day)
            ((time >=) <$> parseSince date, (time <) <$> parseUntil date)
                === (Just (utctDay time >= day), Just (utctDay time <= day))
  where
    instant = 1e-12
    picosADay = 86400 * 10 ^ (12 :: Int)

-- | What the text is as a @--since@ and as an @--until@, as the store writes each.
bothEnds :: Text -> (Maybe Text, Maybe Text)
bothEnds raw = (stored (parseSince raw), stored (parseUntil raw))

stored :: Maybe UTCTime -> Maybe Text
stored = fmap (Field.encode Field.time)
