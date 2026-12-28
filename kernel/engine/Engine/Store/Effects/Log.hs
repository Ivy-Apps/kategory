{- | The run store as rows: every run's log, read and appended by its id, and
nothing of what a row means. It names no event: "App.Store.Log" maps the rows.
-}
module Engine.Store.Effects.Log (
    Log (..),
    Beside (..),
    RunStatus (..),
    Worktree (..),
    StartedKey (..),
    Reader (..),
    giveUp,
    Position (..),
) where

import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Effect)
import Engine.Store.Batch (Batch)
import Engine.Store.Blob (BlobRow)
import Engine.Store.EventRow (EventRow)
import Engine.Store.Refused (Refused)
import Engine.Store.Search (Doc, Word)
import Engine.Store.Table (Insert, Value)
import Engine.Store.Tsv (Result)
import Prelude hiding (Word)

data Log :: Effect where
    Exists :: Text -> Log m Bool
    Rows :: Text -> Log m [EventRow]
    -- | One decision over a run's rows, under the write lock.
    Locked :: Text -> ([EventRow] -> (Maybe Batch, a)) -> Log m a
    LockedAt ::
        Beside ->
        Text ->
        ([(Text, [EventRow])] -> [EventRow] -> (Maybe Batch, a)) ->
        Log m a
    ReadBlob :: Text -> Log m (Maybe BlobRow)
    -- | Rows of an append-only table a feature keeps beside the log.
    Keep :: NonEmpty Insert -> Log m ()
    Open :: Log m ()
    Children :: Text -> Log m [Text]
    Roots :: Log m [Text]
    LastPosition :: Log m (Maybe Position)
    RootsMovedSince :: Position -> Log m [Text]
    RootsAt :: RunStatus -> Log m [Text]
    InNotes :: Text -> Log m [Text]
    PlacedAt :: RunStatus -> Worktree -> Log m [Text]
    LastAt :: Worktree -> Log m (Maybe Text)
    PlaceOf :: Text -> Log m (Maybe Worktree)
    -- | The run started last whose @started@ row holds this value under this key.
    LastStartedWith :: StartedKey -> Text -> Log m (Maybe Text)
    OfSession :: Text -> Log m [Text]
    -- | Read-only statements on one connection, after the open made the projections current.
    Reading :: (forall n. (Monad n) => Reader n -> n a) -> Log m a
    -- | The runs with a text that holds any of these words, best first, a tie in the texts' order.
    Ranked :: NonEmpty Word -> [Doc] -> Log m [Text]

type instance DispatchOf Log = Dynamic

-- | The other runs a locked decision reads, under its lock.
data Beside
    = -- | Each run of this status placed at this worktree.
      InWorktree RunStatus Worktree
    | -- | Each run holding an event of this type, then the runs these name.
      Holding Text ([(Text, [EventRow])] -> [Text])

-- | A run's status, as its @run_states@ row spells it.
newtype RunStatus = RunStatus Text
    deriving stock (Eq)

-- | The path of the worktree a run is placed at, as its @run_states@ row holds it.
newtype Worktree = Worktree Text
    deriving stock (Eq)

-- | A top-level key of a @started@ row's JSON.
newtype StartedKey = StartedKey Text

-- | What a report reads with: a statement, or giving up, as the store broke a promise.
data Reader n = Reader
    { select :: Text -> [Value] -> n (Either Refused Result)
    , broken :: forall x. String -> n x
    }

-- | An event's place in the append order over all runs.
newtype Position = Position Int64
    deriving stock (Eq, Ord, Show)

-- | 'broken', which no dot selects: its type is rank 2.
giveUp :: Reader n -> String -> n x
giveUp Reader {broken} = broken
