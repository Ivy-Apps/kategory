{- | Which starts of the roadmap's items are over, from what is known of the
session of each. Everyone who asks reads it here, so no two disagree on whether
an agent is still at work.

To fill the input, give each session of the roadmap's starts ('allStarts') its
'StartSession': find the run it opened itself, not one it took over, with
@Run.Caller.ownRun@. Only where there is none, ask whether the session is alive.
-}
module Processes.RoadmapCommands.Logic.Ended (
    StartSession (..),
    endedStarts,
    runEnds,
    withNoRun,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Time (UTCTime)
import Facts.Roadmap.Api (Ended (..))
import Shared.Stored.Id (SessionId)

-- | What is known of the session of one start.
data StartSession
    = -- | The run it opened is over, since this last event of its log.
      OwnRunOver UTCTime
    | {- | The run it opened goes on, even where the session itself is gone. Also
      where a log does not read (@OwnRunUnread@): nothing proves its run over.
      -}
      OwnRunGoesOn
    | -- | It opened no run, and it is proven that no process of it is left.
      NoRunAndDead
    | {- | It opened no run, and nothing proves it dead: it runs, or nobody could
      tell, as where no session program is set.
      -}
      NoRunMaybeAlive
    deriving stock (Eq, Show)

{- | How each start ended, as the roadmap's standings take it. A session with
no entry is at work.
-}
endedStarts :: Map SessionId StartSession -> Map SessionId Ended
endedStarts = Map.mapMaybe $ \case
    OwnRunOver _ -> Just RunOver
    OwnRunGoesOn -> Nothing
    NoRunAndDead -> Just NeverRan
    NoRunMaybeAlive -> Nothing

-- | When the run that each start opened was over.
runEnds :: Map SessionId StartSession -> Map SessionId UTCTime
runEnds = Map.mapMaybe $ \case
    OwnRunOver at -> Just at
    OwnRunGoesOn -> Nothing
    NoRunAndDead -> Nothing
    NoRunMaybeAlive -> Nothing

{- | The sessions that opened no run, proven dead or not. One of them with no
entry in 'endedStarts' may have died unseen: ask whether it is alive.
-}
withNoRun :: Map SessionId StartSession -> Set SessionId
withNoRun = Map.keysSet . Map.filter openedNone
  where
    openedNone = \case
        OwnRunOver _ -> False
        OwnRunGoesOn -> False
        NoRunAndDead -> True
        NoRunMaybeAlive -> True
