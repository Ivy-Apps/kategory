{- | Which run a harness session speaks for, decided from the runs the store
says it started or bound (@App.Effects.Log.ofSession@): the fleet run it leads as
chief ('chiefRun'), and the run a launched session started for itself
('ownRun').

A subagent shares its lead's session, so neither tells one from its lead: the
route hook denies its call. What the log shows of one, its bind of a run, is
refused here.
-}
module Run.Caller (
    Candidate,
    otherFlow,
    replayed,
    unreadable,
    NotChief (..),
    Over (..),
    chiefRun,
    OwnRun (..),
    ownRun,
) where

import Control.Monad (guard)
import Data.Either (partitionEithers)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Engine.Run.Stored.Child (Stop, StopCause)
import Engine.Run.Stored.Event (EngineEvent (Started), Start (..))
import Engine.Run.Stored.Principal (Principal (..))
import Run.Claim (Claim (..), latestClaim)
import Run.Event (Envelope (..), Event (OfEngine))
import Run.Lifecycle (Standing (..))
import Run.State (RunState (..), standingOf)
import Shared.List (lastMaybe)
import Shared.Stored.FlowName (LedFlow (Fleet))
import Shared.Stored.Id (AgentId, RunId, SessionId)
import Shared.Stored.StepArtifact (RunFlow (..))

{- | A run the caller's session started or bound: of another flow
('otherFlow'), a fleet run as its log tells it ('replayed'), or one no log
tells, and why ('unreadable').
-}
data Candidate unread
    = OtherFlow RunId RunFlow
    | FleetRun Held
    | Unreadable unread
    deriving stock (Eq, Show)

-- | What a fleet run's log says of who may act for it.
data Held = Held
    { run :: RunId
    , principal :: Principal
    , standing :: Standing
    , claim :: Maybe Claim
    }
    deriving stock (Eq, Show)

-- | A run whose start names another flow. None for a fleet run, whose whole log decides ('replayed').
otherFlow :: RunId -> RunFlow -> Maybe (Candidate unread)
otherFlow run flow = OtherFlow run flow <$ guard (flow /= Leads Fleet)

-- | A run by its log and the state that log replays to.
replayed :: (Foldable t) => RunState -> t Envelope -> Candidate unread
replayed state logged =
    fromMaybe
        ( FleetRun
            Held
                { run = state.run
                , principal = state.start.principal
                , standing = standingOf state
                , claim = latestClaim logged
                }
        )
        (otherFlow state.run state.start.flow)

{- | A run whose log, or whose first event, does not read or replay: it may be
the fleet run the session leads.
-}
unreadable :: unread -> Candidate unread
unreadable = Unreadable

-- | Why the caller's session is not known to be chief.
data NotChief unread
    = -- | The caller names no session.
      NoSession
    | -- | The session started or bound no fleet run, only these, oldest first.
      NoFleetRun SessionId [(RunId, RunFlow)]
    | -- | No run it can read passes, and this one it cannot read: it may be chief.
      CannotTell unread
    | -- | A parent run or a caller started the run, not the user.
      NotUsers RunId
    | RunOver RunId Over
    | -- | The session started the run, and no session bound it.
      Unbound RunId
    | -- | This other session bound the run last.
      LedBySession RunId SessionId
    | -- | A subagent of the caller's own session bound the run last.
      LedBySubagent RunId AgentId
    deriving stock (Eq, Show)

-- | How a run is over: a stopped one can be reopened, a finished one never.
data Over = Halted (Stop StopCause) | Finished
    deriving stock (Eq, Show)

{- | The fleet run the caller's session leads as chief: a live run of the
user's whose newest bind is that session's own, no subagent's. Of several,
the one bound last.

With none, an unreadable run comes before any reason, as it may be the one.
Then the reason is the user's run bound last: a run that is not the user's
never makes a chief, so it is told only when no other fleet run is there.
-}
chiefRun ::
    Maybe SessionId -> [Candidate unread] -> Either (NotChief unread) RunId
chiefRun caller candidates = case caller of
    Nothing -> Left NoSession
    Just session -> case (lastMaybe leading, unread, lastMaybe refused) of
        (Just run, _, _) -> Right run
        (Nothing, why : _, _) -> Left (CannotTell why)
        (Nothing, [], Just why) -> Left why
        (Nothing, [], Nothing) ->
            Left (NoFleetRun session [(run, flow) | OtherFlow run flow <- candidates])
      where
        (refused, leading) = partitionEithers (map (ledBy session) fleets)
  where
    fleets =
        sortOn
            (\fleet -> (isUsers fleet.principal, (.ts) <$> fleet.claim))
            [fleet | FleetRun fleet <- candidates]
    unread = [why | Unreadable why <- candidates]

-- | The run, if this session leads it as chief.
ledBy :: SessionId -> Held -> Either (NotChief unread) RunId
ledBy session fleet
    | not (isUsers fleet.principal) = Left (NotUsers fleet.run)
    | otherwise = case (fleet.standing, fleet.claim) of
        (RunStopped stop, _) -> Left (RunOver fleet.run (Halted stop))
        (RunFinished, _) -> Left (RunOver fleet.run Finished)
        (RunActive, Nothing) -> Left (Unbound fleet.run)
        (RunActive, Just claim)
            | claim.session /= session -> Left (LedBySession fleet.run claim.session)
            | otherwise ->
                maybe (Right fleet.run) (Left . LedBySubagent fleet.run) claim.agent

-- | What a launched session's runs tell of the one it started for itself.
data OwnRun
    = OwnRun RunId
    | -- | Every run it started or bound reads, and none is its own.
      NoOwnRun
    | -- | A run that does not read comes before any that is its own: it may be the one.
      OwnRunUnread
    deriving stock (Eq, Show)

{- | The run a launched session started for itself, from the first event of
each run it started or bound, oldest first: the first one the user started in
that session. A run it only bound, a child run and a later run are never it.
-}
ownRun :: SessionId -> [Either unread Envelope] -> OwnRun
ownRun session = \case
    Right Envelope {run, session = by, event = OfEngine (Started start)} : later
        | by == Just session, isUsers start.principal -> OwnRun run
        | otherwise -> ownRun session later
    -- No run's first event is another: read as one that does not read.
    Right _ : _ -> OwnRunUnread
    Left _ : _ -> OwnRunUnread
    [] -> NoOwnRun

isUsers :: Principal -> Bool
isUsers = \case
    ByUser _ -> True
    ByRole {} -> False
    ByCaller _ -> False
