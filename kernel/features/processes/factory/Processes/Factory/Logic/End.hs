-- | What a command ends, in which order, and with which signal.
module Processes.Factory.Logic.End (ends, Asked, Step (..), step) where

import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Numeric.Natural (Natural)
import Processes.Factory.Data.Derived.Found
import Processes.Factory.Data.Derived.Request
import Processes.Factory.Data.Derived.Served (Repository)
import Processes.Relay.Api (Signal (..))

{- | One stage after the other: chief first, so it starts nothing new, then the
agents, then the servers. A program whose folder is gone belongs to nothing we
know, so it is left.
-}
ends ::
    Repository ->
    Caller ->
    Request ->
    [Found (Maybe Repository)] ->
    [[Found (Maybe Repository)]]
ends chief caller request found = filter (not . null) [chiefs, agents, servers]
  where
    (serving, agents) = partition ((`elem` [Server, Waiting]) . (.kind)) (filter ended found)
    (chiefs, servers) = partition ((== Just chief) . (.place)) serving
    ended program =
        program.pane /= Just caller.pane
            && any (asked program.kind) program.place
    asked kind repository = case (request, kind) of
        (Stop Everything, Detached) -> True
        (Stop (Only _), Detached) -> False
        (Stop scope, _) -> within scope repository
        (Restart scope, Server) -> within scope repository
        (Restart scope, Waiting) -> within scope repository
        (Restart _, Relayed) -> False
        (Restart _, Detached) -> False
    within scope repository = Set.notMember repository caller.repositories && inScope repository scope
    inScope repository = \case
        Everything -> True
        Only named -> Set.member repository named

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
        let due = mapMaybe (next . (.target)) stage
         in Send
                due
                (Map.fromList [(target, (signal, now)) | (signal, target) <- due] <> asked)
  where
    over since = now >= since + limit
    next target = case Map.lookup target asked of
        Nothing -> Just (Interrupt, target)
        Just (Interrupt, since) | over since -> Just (Terminate, target)
        Just _ -> Nothing
    givenUp program = case Map.lookup program.target asked of
        Just (Terminate, since) -> over since
        Just (Interrupt, _) -> False
        Nothing -> False
