{- | Numbers for people to read at a glance: a count in CLDR en short compact
form (@464K@) and a whole percent.

The target is ECMA-402 Intl, halfExpand:
@new Intl.NumberFormat('en', {notation: 'compact'})@. Ties round half up, not
to even as ICU's own default does, so 1050 is @1.1K@ and 10500 is @11K@.
-}
module State.Category.Compact (
    compact,
    percent,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)

{- | A count in CLDR en short compact form: below 1000 as is, then K, M, B
and T. Under 10 of its unit it keeps one decimal, a trailing @.0@ dropped;
from 10 it is whole. The unit is picked after rounding, so 999999 is @1M@,
never @1000K@. T is the last unit: 1e15 is @1000T@, and from @10,000T@ the
whole part takes grouping commas (CLDR en "min2").
-}
compact :: Natural -> Text
compact n
    | n < 1000 = grouped n
    | otherwise = inFirstFitting units
  where
    -- Moving up while the rounded value reaches 1000 of a unit both skips
    -- the units too small for n and re-picks the unit after rounding.
    inFirstFitting (unit :| larger) = case larger of
        next : rest | tenths unit >= 10000 -> inFirstFitting (next :| rest)
        _ -> showTenths (tenths unit) <> unit.suffix
    tenths unit
        | n >= 10 * unit.size = 10 * roundHalfUp n unit.size
        | otherwise = roundHalfUp (10 * n) unit.size

{- | @percent part whole@: the share of @part@ in @whole@ as a whole percent,
half up (CLDR en @#,##0%@), so 0.4% is 0 and 99.6% is 100. Nothing when
there is no share to give: @whole@ is 0 or @part@ exceeds it.
-}
percent :: Natural -> Natural -> Maybe Natural
percent part whole
    | whole == 0 || part > whole = Nothing
    | otherwise = Just (roundHalfUp (100 * part) whole)

data Unit = Unit {size :: Natural, suffix :: Text}

units :: NonEmpty Unit
units =
    Unit 1_000 "K"
        :| [Unit 1_000_000 "M", Unit 1_000_000_000 "B", Unit 1_000_000_000_000 "T"]

-- | A count of tenths, a trailing @.0@ dropped.
showTenths :: Natural -> Text
showTenths t = case t `divMod` 10 of
    (whole, 0) -> grouped whole
    (whole, tenth) -> grouped whole <> "." <> tshow tenth

-- | Grouping commas from five digits on, as CLDR en "min2": 9999, 10,000.
grouped :: Natural -> Text
grouped n
    | n < 10_000 = tshow n
    | otherwise =
        Text.intercalate ","
            . reverse
            . map Text.reverse
            . Text.chunksOf 3
            . Text.reverse
            $ tshow n

-- | @a / b@ rounded half up; b is never 0.
roundHalfUp :: Natural -> Natural -> Natural
roundHalfUp a b = (2 * a + b) `div` (2 * b)

tshow :: Natural -> Text
tshow = Text.pack . show
