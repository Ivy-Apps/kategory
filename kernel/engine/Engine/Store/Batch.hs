-- | What one locked decision writes.
module Engine.Store.Batch (
    Batch (..),
    Write (..),
    misnumbered,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (listToMaybe)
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

{- | Why these rows cannot follow a log of this many: seqs run densely from
1, so a duplicate or a gap is a writer's bug. The unique key alone refuses
only the duplicate.
-}
misnumbered :: Int -> NonEmpty EventRow -> Maybe String
misnumbered count new =
    told
        <$> listToMaybe
            [ (row.seq, next)
            | (row, next) <- zip (toList new) [fromIntegral count + 1 ..]
            , row.seq /= next
            ]
  where
    told (got, next) =
        "seq "
            <> show got
            <> " where "
            <> show next
            <> " is next: a log's seqs run densely from 1"
