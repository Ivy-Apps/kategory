{- | Column values more than one projection writes, from domain values: a
run's id and a time. Only the projections' rows functions import it: it
names domain types, which the store must not reach.
-}
module Engine.Store.Column (runIdValue, timeValue) where

import Data.Time (UTCTime)
import Engine.Store.Table (Value (..))
import Shared.Stored.Field qualified as Field
import Shared.Stored.Id (RunId, runIdText)

runIdValue :: RunId -> Value
runIdValue = SqlText . runIdText

-- | A time as the store spells it ("Shared.Stored.Field"'s @time@ column).
timeValue :: UTCTime -> Value
timeValue = SqlText . Field.encode Field.time
