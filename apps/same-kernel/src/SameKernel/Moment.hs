-- | Which runs a comparison looks at, and at which point of their log.
module SameKernel.Moment (
    RunId (..),
    SessionId (..),
    Position (..),
    Event (..),
    Moment (..),
    moments,
    momentName,
    momentEvent,
    lastPosition,
) where

import Data.Containers.ListUtils (nubOrdOn)
import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text

newtype RunId = RunId Text
    deriving stock (Eq, Ord, Show)

newtype SessionId = SessionId Text
    deriving stock (Eq, Show)

-- | An event's place in the log of all runs.
newtype Position = Position Int
    deriving stock (Eq, Ord, Show)

-- | What the choice needs of a logged event. Its payload stays in the store.
data Event = Event
    { run :: RunId
    , seq :: Int
    -- ^ Its place in its own run, from 1.
    , position :: Position
    , kind :: Text
    , session :: Maybe SessionId
    }
    deriving stock (Eq, Show)

data Moment
    = -- | The run's rank by age, from 1 for the newest, and its last event.
      WholeRun Int Event
    | -- | The run as it stood when this event was not yet written.
      JustBefore Event
    deriving stock (Eq, Show)

{- | The 10 newest runs, then the newest event of each kind that has a command.
A run is as new as its last event.
-}
moments :: (Text -> Bool) -> [Event] -> [Moment]
moments hasCommand events =
    zipWith WholeRun [1 ..] newestRuns <> map JustBefore newestOfKind
  where
    newestFirst = sortOn (Down . (.position)) events
    newestRuns = take 10 . nubOrdOn (.run) $ newestFirst
    newestOfKind = nubOrdOn (.kind) . filter repeatable $ newestFirst
    -- `state init` writes the first two events at once: no run stands between.
    repeatable event = event.seq > 2 && hasCommand event.kind

-- | Safe to print: it holds no run id.
momentName :: Moment -> Text
momentName = \case
    WholeRun rank _ -> "newest run " <> Text.show rank
    JustBefore event -> "before " <> event.kind

momentEvent :: Moment -> Event
momentEvent = \case
    WholeRun _ event -> event
    JustBefore event -> event

-- | The last position the log holds at that moment.
lastPosition :: Moment -> Position
lastPosition = \case
    WholeRun _ event -> event.position
    JustBefore Event {position = Position written} -> Position (written - 1)
