-- | Generators for "State.Category.Fuel", shared by the suites that build Fuel values.
module State.Category.FuelGen (genSkipWhen, genSkips) where

import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Category.Fuel (PerFuel (..), SkipWhen (..))

-- | Any skip rule, one per Fuel level.
genSkips :: Gen (PerFuel SkipWhen)
genSkips = PerFuel <$> genSkipWhen <*> genSkipWhen <*> genSkipWhen

-- | Any skip rule: never, at or below a line count, or always.
genSkipWhen :: Gen SkipWhen
genSkipWhen =
    Gen.choice
        [ pure Never
        , AtOrBelow <$> Gen.integral (Range.linear 0 500)
        , pure Always
        ]
