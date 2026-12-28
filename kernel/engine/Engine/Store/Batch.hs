-- | What one locked decision writes.
module Engine.Store.Batch (
    Batch (..),
    Write (..),
) where

import Data.List.NonEmpty (NonEmpty)
import Engine.Store.Blob (BlobRow (..))
import Engine.Store.EventRow (EventRow (..))
import Engine.Store.RunRow (RunRow)

{- | What a decision appends: events to a started run, or a run's start, its
@runs@ row with its first events. A @runs@ row without its event 1 is no
write.
-}
data Write = Append (NonEmpty EventRow) | Start RunRow (NonEmpty EventRow)
    deriving stock (Eq, Show)

{- | A write and the blobs its events' file artifacts snapshot, in one
transaction: a blob rides only with events, never alone.
-}
data Batch = Batch {write :: Write, blobs :: [BlobRow]}
    deriving stock (Eq, Show)
