-- | The roles a review fans out to.
module Facts.Review.Logic.Roles (
    reviewer,
    verifier,
    skeptic,
    laneRole,
    groupRole,
) where

import Engine.Graph.Flow (AgentRole (..))
import Facts.Review.Data.Stored.Reviewer (Lane, laneText)

-- | The role of each of 'Facts.Workgraph.Data.Stored.Step.Fan.reviewAgents': the worker of a reviewer.
reviewer :: AgentRole
reviewer = AgentRole "reviewer"

-- | The worker of a pr-review run's verifier group: it checks the group's kept findings.
verifier :: AgentRole
verifier = AgentRole "verifier"

{- | The researcher a pre-mortem spawns first ("Flows.Blocks.Logic.Block"'s
'Flows.Blocks.Logic.Block.risk'): of the researchers' family (@flows/steps.nix@).
-}
skeptic :: AgentRole
skeptic = AgentRole "skeptic"

{- | The role a lane's reviewer runs as: @<lane>-reviewer@. TableSpec pins
each 'Facts.Review.Data.Stored.Reviewer.spawnable' lane's in the roles list.
-}
laneRole :: Lane -> AgentRole
laneRole lane = AgentRole (laneText lane <> "-reviewer")

-- | The role a requirement group's reviewer runs as. TableSpec pins it too.
groupRole :: AgentRole
groupRole = AgentRole "requirement-reviewer"
