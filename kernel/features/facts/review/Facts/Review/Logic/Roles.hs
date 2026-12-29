-- | The role each of a review's reviewers runs as.
module Facts.Review.Logic.Roles (
    laneRole,
    groupRole,
) where

import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Facts.Review.Data.Stored.Reviewer (Lane, laneText)

{- | The role a lane's reviewer runs as: @<lane>-reviewer@. TableSpec pins
each 'Facts.Review.Data.Stored.Reviewer.spawnable' lane's in the roles list.
-}
laneRole :: Lane -> AgentRole
laneRole lane = AgentRole (laneText lane <> "-reviewer")

-- | The role a requirement group's reviewer runs as. TableSpec pins it too.
groupRole :: AgentRole
groupRole = AgentRole "requirement-reviewer"
