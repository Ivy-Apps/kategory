module State.Category.CompactSpec (spec) where

import Data.Char (isDigit)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, annotateShow, assert, evalMaybe, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Category.Compact (compact, percent)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Category.Compact" $ do
    describe "compact" $ do
        it "prints each count as Intl.NumberFormat('en', {notation: 'compact'}) does" $
            map (compact . fst) intlTable `shouldBe` map snd intlTable

        it "prints any count as a number read back within 5%, exactly below 1000"
            . hedgehog
            $ do
                n <- forAll genCount
                shown <- evalMaybe (readCompact (compact n))
                annotateShow shown
                let error' = absDiff (shown.tenths * shown.unit) (10 * n)
                assert $ if n < 1000 then error' == 0 else 20 * error' <= 10 * n

        it "never prints 1000 of a unit below T" . hedgehog $ do
            shown <- evalMaybe . readCompact . compact =<< forAll genCount
            assert (shown.unit == 1 || shown.unit == trillion || shown.tenths < 10_000)

        it "prints at most 3 digits below 999.5 trillion" . hedgehog $ do
            n <- forAll genCount
            let out = compact n
            if 2 * n < 1_999 * trillion
                then assert (Text.length (Text.filter isDigit out) <= 3)
                else Text.takeEnd 1 out === "T"

    describe "percent" $ do
        it "rounds the share to a whole percent, half up" $
            [percent part 1000 | part <- [0, 4, 5, 125, 994, 995, 999, 1000]]
                `shouldBe` map Just [0, 0, 1, 13, 99, 100, 100, 100]

        it "gives no share of nothing, nor of a part past its whole" $
            [percent 0 0, percent 1 0, percent 5 4] `shouldBe` [Nothing, Nothing, Nothing]

        it "lands within half a percent of the share" . hedgehog $ do
            whole <- forAll (Gen.integral (Range.exponential 1 10_000_000_000))
            part <- forAll (Gen.integral (Range.linear 0 whole))
            p <- evalMaybe (percent part whole)
            assert (2 * absDiff (100 * part) (p * whole) <= whole)

-- | Frozen from node 24.22.3 (ICU 78.3, CLDR 48.0).
intlTable :: [(Natural, Text)]
intlTable =
    [ (0, "0")
    , (7, "7")
    , (999, "999")
    , (1_000, "1K")
    , (1_049, "1K")
    , (1_050, "1.1K")
    , (1_234, "1.2K")
    , (1_500, "1.5K")
    , (1_949, "1.9K")
    , (1_950, "2K")
    , (9_500, "9.5K")
    , (9_949, "9.9K")
    , (9_950, "10K")
    , (9_999, "10K")
    , (10_500, "11K")
    , (12_345, "12K")
    , (15_500, "16K")
    , (99_949, "100K")
    , (99_950, "100K")
    , (123_456, "123K")
    , (464_000, "464K")
    , (995_000, "995K")
    , (999_499, "999K")
    , (999_500, "1M")
    , (999_949, "1M")
    , (999_999, "1M")
    , (1_000_000, "1M")
    , (1_049_999, "1M")
    , (1_050_000, "1.1M")
    , (3_149_999, "3.1M")
    , (3_150_000, "3.2M")
    , (12_345_678, "12M")
    , (99_500_000, "100M")
    , (999_499_999, "999M")
    , (999_950_000, "1B")
    , (999_999_999, "1B")
    , (250_000_000_000, "250B")
    , (trillion, "1T")
    , (999_500_000_000_000, "1000T")
    , (1_000 * trillion, "1000T")
    , (10_000 * trillion, "10,000T")
    , (1_000_000 * trillion, "1,000,000T")
    , (1_000_000_000 * trillion, "1,000,000,000T")
    ]

trillion :: Natural
trillion = 1_000_000_000_000

-- | Mostly counts within 1% of a power of ten, where units and rounding turn.
genCount :: Gen Natural
genCount =
    Gen.frequency
        [ (1, Gen.integral (Range.exponential 0 (10 ^ (21 :: Int))))
        , (3, nearPowerOfTen)
        ]
  where
    nearPowerOfTen = do
        power <- (10 ^) <$> Gen.int (Range.linear 1 18)
        offset <-
            Gen.integral (Range.linearFrom 0 (negate (power `div` 100)) (power `div` 100))
        pure (fromInteger (power + offset))

-- | A printed count read back: the value is @tenths * unit / 10@.
data Shown = Shown {tenths :: Natural, unit :: Natural}
    deriving stock (Show)

{- | Reads digits, grouping commas, an optional nonzero tenth and an optional
unit; Nothing for anything else.
-}
readCompact :: Text -> Maybe Shown
readCompact out = do
    let (body, unit) = fromMaybe (out, 1) (unitSuffixed out)
        (whole, fraction) = Text.breakOn "." body
        digits = Text.filter (/= ',') whole
    wholeValue <- readDigits digits
    tenth <- case Text.unpack fraction of
        "" -> Just 0
        ['.', d] | d /= '0' -> readDigits (Text.singleton d)
        _ -> Nothing
    pure Shown {tenths = 10 * wholeValue + tenth, unit}
  where
    unitSuffixed text = do
        (rest, suffix) <- Text.unsnoc text
        (rest,) <$> lookup suffix unitSizes
    unitSizes = zip "KMBT" (iterate (* 1000) 1000)

readDigits :: Text -> Maybe Natural
readDigits t
    | not (Text.null t) && Text.all isDigit t = Just . read . Text.unpack $ t
    | otherwise = Nothing

absDiff :: Natural -> Natural -> Natural
absDiff a b = max a b - min a b
