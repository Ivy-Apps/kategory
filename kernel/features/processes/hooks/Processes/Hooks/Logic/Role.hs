-- | What a role is to a run's flow: its lead, a step's runner, one spawned beside the advice, or none of them.
module Processes.Hooks.Logic.Role (
    spawnedBegin,
    isLead,
    inFlows,
    tracked,
    trackedRole,
    runsStep,
    spawnedBeside,
    runsNoStep,
    atStep,
) where

import Control.Monad (mfilter)
import Engine.Graph.Graph (Node (..), OpenGraph, Place (..), places)
import Engine.Graph.Step (SomeStep (..), stepName)
import Engine.Graph.Stored.AgentRole (AgentRole)
import Engine.Graph.Stored.StateName (StateName)
import Facts.Review.Api qualified as Roles
import Facts.Workgraph.Api qualified as Fan
import Processes.Hooks.Data.Derived.Call (Agent (..))
import Processes.Hooks.Data.Derived.Job (Begin (..))
import Run.Catalog (AnyStep (..))
import Run.Fold (leadsChildRuns)
import Run.Role (leads)
import Run.Table (Steps, agentRoles, checker, familyOf, stepsRunBy)

{- | How a spawned agent begins: a role that leads a flow runs its own
run, a step runner or a member of its family its steps; any other agent is
no business of the flows.
-}
spawnedBegin :: Steps -> AgentRole -> Maybe Begin
spawnedBegin steps spawned = case leads spawned of
    Just _ -> Just SpawnedLead
    Nothing
        | tracked steps spawned -> Just (SpawnedWorker spawned)
        | otherwise -> Nothing

{- | The lead is no subagent, or one whose role the flows do not know: the
engineer a 10x spawns runs its own flow. A review-lead spawning reviewers is a
worker.
-}
isLead :: Steps -> Maybe Agent -> Bool
isLead steps = \case
    Nothing -> True
    Just agent -> all (not . inFlows steps) agent.role

-- | Whether a flow spawns this role's family: a step's runner, or one spawned beside the advice.
inFlows :: Steps -> AgentRole -> Bool
inFlows steps role = familyOf steps role `elem` (agentRoles steps <> beside)

{- | A role whose hand-back this hook reads: one of a step's runner's
family. Its spawn is logged, so the lead hands back only once it returned; a
reviewer or checker spawned beside reports to its spawner alone.
-}
tracked :: Steps -> AgentRole -> Bool
tracked steps role = familyOf steps role `elem` agentRoles steps

{- | The agent's role, when its family runs a step, whose hand-back the run
reads ('tracked'): its own role, which the hand-back records.
-}
trackedRole :: Steps -> Agent -> Maybe AgentRole
trackedRole steps agent = mfilter (tracked steps) agent.role

-- | Whether the role runs a step of this name.
runsStep :: Steps -> AgentRole -> StateName -> Bool
runsStep steps role name =
    or [stepName s == name | AnyStep _ (SomeStep s) <- stepsRunBy steps role]

{- | Spawned beside the advised role, never instead of it: a reviewer a
re-review's review-lead spawns for large fixes, a fact-gap researcher, a
checker for the full check.
-}
beside :: [AgentRole]
beside = [Roles.reviewer, Fan.researcher, checker]

-- | Whether this role's family is spawned beside the advised role ('beside').
spawnedBeside :: Steps -> AgentRole -> Bool
spawnedBeside steps role = familyOf steps role `elem` beside

{- | Whether this role's family runs no step of the flow, nor leads its child
runs (whose fan is their lead's step): the 10x lead's own ci-fixer or fixer
of a task's PR. Its hand-back ends its span alone, as a worker's beside the
advice does.
-}
runsNoStep :: Steps -> OpenGraph -> AgentRole -> Bool
runsNoStep steps g role =
    not (leadsChildRuns g (familyOf steps role))
        && not (any (runsStep steps role . (.name)) (places g))

-- | Whether the node is a step whose name passes this test.
atStep :: (StateName -> Bool) -> Node -> Bool
atStep holds = \case
    At place -> holds place.name
    Out -> False
    Exit -> False
