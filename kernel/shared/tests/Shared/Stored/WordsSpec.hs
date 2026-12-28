module Shared.Stored.WordsSpec (spec) where

import Control.Monad (guard, replicateM)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read (hexadecimal)
import Data.Time (
    UTCTime (..),
    defaultTimeLocale,
    fromGregorian,
    parseTimeM,
    picosecondsToDiffTime,
 )
import Data.Word (Word8)
import Hedgehog (Gen, cover, forAll, tripping, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Words (hexText, parseTimeText, timeText)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec =
    describe "Shared.Stored.Words" $ do
        describe "hexText" $ do
            it "prints every byte as two lowercase digits, a small one zero padded" $
                hexText [minBound .. maxBound]
                    `shouldBe` Text.pack (concat (replicateM 2 (['0' .. '9'] <> ['a' .. 'f'])))

            it "prints two digits a byte, which read back as the bytes" . hedgehog $ do
                bytes <- forAll (Gen.list (Range.linear 0 40) (Gen.word8 Range.constantBounded))
                tripping bytes hexText bytesOfHex

        describe "parseTimeText" $ do
            it "reads the first and last instant of the profile, and a leap day" $
                map parseTimeText inProfile
                    `shouldBe` [ Just (UTCTime (fromGregorian 1000 1 1) 0)
                               , Just (UTCTime (fromGregorian 9999 12 31) 86399.999)
                               , Just (UTCTime (fromGregorian 2000 2 29) 45296.007)
                               ]

            it "refuses every other text" $
                filter (isJust . parseTimeText) outOfProfile `shouldBe` []

            it "reads back every time of the profile" . hedgehog $ do
                time <- forAll genProfileTime
                tripping time timeText parseTimeText

            it "reads what the time library reads, of the texts timeText writes" . hedgehog $ do
                raw <- forAll genNearTimeText
                let expected = libraryReads raw
                cover 20 "read" (isJust expected)
                cover 20 "refused" (isNothing expected)
                parseTimeText raw === expected

-- | The bytes of a text of two hex digits each, else 'Nothing'.
bytesOfHex :: Text -> Maybe [Word8]
bytesOfHex = traverse byteOf . Text.chunksOf 2
  where
    byteOf pair = case hexadecimal pair of
        Right (byte, "") | Text.length pair == 2 -> Just byte
        _ -> Nothing

inProfile :: [Text]
inProfile =
    [ "1000-01-01T00:00:00.000Z"
    , "9999-12-31T23:59:59.999Z"
    , "2000-02-29T12:34:56.007Z"
    ]

-- | RFC 3339 s5.6 and s5.7 allow some of these; the store's profile none.
outOfProfile :: [Text]
outOfProfile =
    [ ""
    , -- Out of range.
      "2026-11-13T24:00:00.000Z"
    , "2026-11-13T12:60:00.000Z"
    , "2026-11-13T23:59:60.000Z"
    , "2026-11-13T12:34:60.000Z"
    , "2026-00-13T00:00:00.000Z"
    , "2026-13-13T00:00:00.000Z"
    , "2026-11-00T00:00:00.000Z"
    , "2026-11-31T00:00:00.000Z"
    , -- February 29 of a common year, and of a century that is not a leap year.
      "2026-02-29T00:00:00.000Z"
    , "1900-02-29T00:00:00.000Z"
    , -- 'timeText' pads no year.
      "0999-12-31T00:00:00.000Z"
    , -- An offset, also one that keeps the 24 characters.
      "2026-11-13T00:00:00.000+00:00"
    , "2026-11-13T00:00:00+0000"
    , "2026-11-13T00:00:00.000"
    , -- Lowercase, and a space for the T.
      "2026-11-13t00:00:00.000Z"
    , "2026-11-13T00:00:00.000z"
    , "2026-11-13 00:00:00.000Z"
    , -- Other fractions, blanks around, and digits outside ASCII.
      "2026-11-13T00:00:00Z"
    , "2026-11-13T00:00:00.00Z"
    , "2026-11-13T00:00:00.0000Z"
    , " 2026-11-13T00:00:00.000Z"
    , "2026-11-13T00:00:00.000Z\n"
    , "2026-11-13T00:00:00.00\x0661Z"
    ]

{- | The oracle: the @time@ library's reading of a text that 'timeText' writes.
It also reads, and writes back, the leap second the profile has no place for.
-}
libraryReads :: Text -> Maybe UTCTime
libraryReads raw = do
    time <-
        parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" (Text.unpack raw)
    time <$ guard (timeText time == raw && time.utctDayTime < 86400)

genProfileTime :: Gen UTCTime
genProfileTime =
    UTCTime
        <$> Gen.enum (fromGregorian 1000 1 1) (fromGregorian 9999 12 31)
        <*> ( picosecondsToDiffTime . (* 1_000_000_000)
                <$> Gen.integral (Range.linear 0 (86400 * 1000 - 1))
            )

{- | A profile text, one with fields up to a little past their ranges, or
either with one character swapped.
-}
genNearTimeText :: Gen Text
genNearTimeText =
    Gen.frequency
        [ (4, timeText <$> genProfileTime)
        , (4, genFields)
        , (2, swapOne =<< Gen.choice [timeText <$> genProfileTime, genFields])
        ]
  where
    genFields =
        mconcat
            <$> sequenceA
                [ Gen.choice [digits 4 0 9999, Gen.element ["1900", "2000", "2023", "2024"]]
                , pure "-"
                , Gen.choice [digits 2 0 13, pure "02"]
                , pure "-"
                , Gen.choice [digits 2 0 32, digits 2 28 31]
                , pure "T"
                , digits 2 0 24
                , pure ":"
                , digits 2 0 60
                , pure ":"
                , digits 2 0 60
                , pure "."
                , digits 3 0 999
                , pure "Z"
                ]
    digits :: Int -> Int -> Int -> Gen Text
    digits width from to =
        Text.justifyRight width '0' . Text.pack . show
            <$> Gen.int (Range.constant from to)
    swapOne raw = do
        at <- Gen.int (Range.constant 0 (Text.length raw - 1))
        c <-
            Gen.choice [Gen.element ("0123456789-+:.,TtZz \x0661" :: String), Gen.unicode]
        pure (Text.take at raw <> Text.singleton c <> Text.drop (at + 1) raw)
