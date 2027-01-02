-- | What a command ends, in which order, and with which signal.
module Processes.Factory.Logic.End (ends, isSpared, isLost, leavesLost, Asked, Step (..), step) where

import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Numeric.Natural (Natural)
import Processes.Factory.Data.Derived.Found
import Processes.Factory.Data.Derived.Request
import Processes.Factory.Data.Derived.Served (Repository, Served (..))
import Processes.Relay.Api (Signal (..))

{- | One stage after the other: chief first, so it starts nothing new, then the
agents, then the servers. A program whose folder is gone belongs to nothing we
know, so it is left.
-}
ends ::
    Repository ->
    Caller ->
    Request ->
    [Found (Maybe Served)] ->
    [[Found (Maybe Served)]]
ends chief caller request found = filter (not . null) [chiefs, agents, servers]
  where
    (serving, agents) = partition (isServing . (.kind)) (filter ended found)
    (chiefs, servers) = partition (any ((== chief) . (.repository)) . (.place)) serving
    ended program =
        paneOf program.kind /= Just caller.pane
            && not (isSpared caller.repositories program)
            && any (asked program.kind) program.place
    asked kind served = case request of
        Stop scope -> isStopped scope kind && inScope scope (Just served)
        Restart scope -> isServing kind && inScope scope (Just served)
    isStopped scope = \case
        Server _ _ -> True
        Waiting _ _ -> True
        Relayed _ _ -> True
        Detached _ -> scope == Everything

{- | The user may reach this machine through what runs in the caller's
repositories, but never through an agent in tmux.
-}
isSpared :: Set Repository -> Found (Maybe Served) -> Bool
isSpared repositories program =
    isJust (paneOf program.kind)
        && any ((`Set.member` repositories) . (.repository)) program.place

-- | A server whose folder is gone: 'ends' always leaves it.
isLost :: Found (Maybe Served) -> Bool
isLost program = isServing program.kind && isNothing program.place

{- | Whether a command for this scope fails for a lost server. One for named
folders does not: nothing tells that the server is of theirs.
-}
leavesLost :: Scope -> [Found (Maybe Served)] -> Bool
leavesLost scope = any (\program -> isLost program && inScope scope program.place)

-- | The last signal each program got, and the second it got it.
type Asked = Map Target (Signal, Natural)

data Step place
    = -- | Send these, then look again.
      Send [(Signal, Target)] Asked
    | -- | What still runs after both signals.
      Done [Found place]
    deriving stock (Eq, Show)

{- | One look at what is left of 'ends', now. SIGINT lets an agent clean up, and
SIGTERM follows when it took longer than the limit. One that a handover opened
since the last look gets its own SIGINT.
-}
step :: Natural -> Natural -> Asked -> [[Found place]] -> Step place
step limit now asked stages = case filter (not . all givenUp) stages of
    [] -> Done (concat stages)
    stage : _ ->
        let due = mapMaybe (next . targetOf . (.kind)) stage
         in Send
                due
                (Map.fromList [(target, (signal, now)) | (signal, target) <- due] <> asked)
  where
    over since = now >= since + limit
    next target = case Map.lookup target asked of
        Nothing -> Just (Interrupt, target)
        Just (Interrupt, since)
            | over since -> Just (Terminate, target)
            | otherwise -> Nothing
        Just (Terminate, _) -> Nothing
    givenUp program = case Map.lookup (targetOf program.kind) asked of
        Just (Terminate, since) -> over since
        Just (Interrupt, _) -> False
        Nothing -> False
