-- | Which session leads a run: the binds its log holds.
module Run.Claim (
    Claim (..),
    latestClaim,
    claims,
    linesAfter,
) where

import Data.Foldable qualified as Foldable
import Data.Maybe (listToMaybe)
import Data.Time (UTCTime)
import Engine.Run.Stored.Event (EngineEvent (SessionStarted), Session (..))
import Numeric.Natural (Natural)
import Run.Event (Envelope (..), Event (OfEngine))
import Shared.Stored.Id (AgentId, SessionId)
import Shared.Stored.Trigger (Trigger (..))

{- | A bind of a session to the run ('Processes.Hooks.Logic.Session.initSession'):
the session, the seq and time that logged it, and the subagent that made it,
none when the session's lead did. A session that only started in the run's
worktree, unbound, claims nothing.
-}
data Claim = Claim
    { session :: SessionId
    , seq :: Natural
    , ts :: UTCTime
    , agent :: Maybe AgentId
    }
    deriving stock (Eq, Show)

-- | The run's latest bind: the session that leads the run now, if any did bind.
latestClaim :: (Foldable t) => t Envelope -> Maybe Claim
latestClaim = listToMaybe . reverse . claims

-- | The run's binds, oldest first.
claims :: (Foldable t) => t Envelope -> [Claim]
claims logged =
    [ Claim {session, seq = envelope.seq, ts = envelope.ts, agent}
    | envelope <- Foldable.toList logged
    , OfEngine (SessionStarted Session {trigger = ByInit agent}) <- [envelope.event]
    , Just session <- [envelope.session]
    ]

-- | The lines logged after this bind, in their order.
linesAfter :: (Foldable t) => Claim -> t Envelope -> [Envelope]
linesAfter claim = filter ((> claim.seq) . (.seq)) . Foldable.toList
