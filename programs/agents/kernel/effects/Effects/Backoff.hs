{- | Exponential backoff with full jitter (AWS, "Exponential Backoff and
Jitter"): before retry @n@ wait a random share of @min cap (base * 2^n)@.
The randomness is passed in, so the wait is a pure function of its inputs.
-}
module Effects.Backoff (
    Backoff (..),
    Fraction,
    fraction,
    delay,
) where

import Data.Bits (shiftR)
import Data.Ratio ((%))
import Data.Time (NominalDiffTime)
import Data.Word (Word64)
import Numeric.Natural (Natural)

data Backoff = Backoff
    { base :: NominalDiffTime
    -- ^ the most the first retry waits
    , cap :: NominalDiffTime
    -- ^ the most any retry waits
    }
    deriving stock (Eq, Show)

-- | A number in [0, 1).
newtype Fraction = Fraction Rational
    deriving stock (Eq, Ord, Show)

{- | The top 53 bits of a random word over 2^53, the standard recipe for a
uniform double in [0, 1). Exact, so even 'maxBound' stays below 1.
-}
fraction :: Word64 -> Fraction
fraction w = Fraction (toInteger (w `shiftR` 11) % (2 ^ (53 :: Int)))

{- | The wait before retry @attempt@ (0 for the first), floored to the
picosecond, so it never passes its ceiling. A retry count stays small, so
@2^attempt@ costs nothing.
-}
delay :: Backoff -> Natural -> Fraction -> NominalDiffTime
delay b attempt (Fraction f) = fromRational (f * toRational most)
  where
    most = min b.cap (b.base * 2 ^ attempt)
