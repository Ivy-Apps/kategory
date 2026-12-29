-- | What a spawn records in the run, the span it starts, and the warning on one off the advice.
module Processes.Hooks.Logic.Spawn (
    spawnedAt,
    opensChild,
    offAdvice,
    spanStartOf,
) where

import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Graph.Flow (AgentRole, ScopePath, roleText)
import Engine.Graph.Graph (
    Edge (..),
    Node (..),
    OpenGraph (..),
    Place (..),
    outOf,
    pickInto,
 )
import Engine.Graph.Step (Sing, SomeStep (..), StateName, stepName)
import Engine.Plan.Work (Kind (..))
import Engine.Run.Stored.Span (
    Checkout,
    Harness,
    SpanOrigin (..),
    SpanStart (..),
 )
import Facts.Planning.Api qualified as Gather
import Facts.Planning.Api qualified as Ticket
import Facts.Workgraph.Api qualified as Build
import Facts.Workgraph.Api qualified as Fan
import Processes.Hooks.Data.Derived.Job (Spawn (..))
import Processes.Hooks.Logic.Role (atStep, inFlows, spawnedBeside)
import Run.Catalog (AnyStep (..), Layer (..))
import Run.Event (Event (Took), tookEvent, tookIn)
import Run.Role (drawnOutcomes)
import Run.Table (Steps, familyOf, stepsRunBy)
import Shared.Stored.Id (SpanId)

{- | What a lead's spawn of this role records: at a fork of the step the
role runs, the spawn of a child the group then waits for. At a place one
pick leads from into that fork, the pick and then the spawn: each spawn
leads back there, so parallel spawns in one message each record theirs.
The spawn hook carries no child id, so a spawn seen twice records twice:
none is deduplicated.
-}
spawnedAt :: Steps -> OpenGraph -> Node -> AgentRole -> [Event]
spawnedAt steps g at spawned = case at of
    At place ->
        fromMaybe [] . listToMaybe $
            [ [event]
            | AnyStep l (SomeStep s) <- runs
            , stepName s == place.name
            , Just event <- [opening place.scope l s]
            ]
                <> [ [Took place.scope pick, event]
                   | AnyStep l (SomeStep s) <- runs
                   , (into, Edge {to = At forking}) <- outOf place g.edges
                   , forking.name == stepName s
                   , pickInto g at forking == Just into
                   , pick <- take 1 [o | o <- drawnOutcomes, tookEvent place.scope o == into]
                   , Just event <- [opening forking.scope l s]
                   ]
    Out -> []
    Exit -> []
  where
    runs = stepsRunBy steps spawned

-- | Whether a lead's spawn of this step's role records the step's spawn: 'spawnedAt's rule, scope aside.
opensChild :: Layer k -> Sing (s :: k) -> Bool
opensChild l s = isJust (opening mempty l s)

-- | The event of a step's spawn of a child: only an action that opens children has one.
opening :: ScopePath -> Layer k -> Sing (s :: k) -> Maybe Event
opening scope l s = case l of
    GatherLayer -> case s of
        Gather.Research -> Just (tookIn scope Gather.ResearchSpawned)
        Gather.Interview -> Nothing
        Gather.DeriskResearch -> Just (tookIn scope Gather.DeriskResearchSpawned)
        Gather.DeriskInterview -> Nothing
        Gather.Discuss -> Nothing
        Gather.Notes -> Nothing
        Gather.Detect -> Nothing
    PlanLayer -> Nothing
    BuildLayer -> Nothing
    ReviewLayer -> Nothing
    ReviewRunLayer -> Nothing
    ShipLayer -> Nothing
    TicketLayer -> case s of
        Ticket.ReviewCode -> Just (tookIn scope Ticket.ReviewCodeSpawned)
        Ticket.WriteTicket -> Nothing
        Ticket.Explain -> Nothing
        Ticket.Doc -> Nothing
        Ticket.Brief -> Nothing
    FanLayer -> Nothing
    PickLayer -> Nothing
    FuelLayer -> Nothing

{- | The warning on a spawn off the advice: a flow role whose family is
neither the advised role's nor one spawned beside it. Slices run one after
another, so at a slices' await a slice's worker spawns while the advice
names another slice's merge, and at the refactor a slice's implementer
while it names the refactorer. A role outside the flows (Explore, Plan) is no step of the run.
-}
offAdvice :: Steps -> Node -> AgentRole -> AgentRole -> Maybe Text
offAdvice steps at advised spawned
    | not (inFlows steps spawned) = Nothing
    | family == familyOf steps advised || spawnedBeside steps spawned = Nothing
    | Set.member family Fan.sliceKind.workers && atStep Fan.awaitsSlices at =
        Nothing
    | family == Fan.implementer && atStep (== stepName Build.Refactor) at = Nothing
    | otherwise =
        Just $
            "state: the advice is SPAWN "
                <> roleText advised
                <> ", not "
                <> roleText spawned
  where
    family = familyOf steps spawned

{- | A span's start: the spawn, with its role's family, by the harness the
session runs on, under the span of its spawner, if any, at the step the run
is at, in the checkout the shell read before the lock.
-}
spanStartOf ::
    Steps -> Harness -> Maybe SpanId -> StateName -> Checkout -> Spawn -> SpanStart
spanStartOf steps harness parent step checkout spawn =
    SpanStart
        { role = spawn.role
        , family = familyOf steps spawn.role
        , harness
        , brief = spawn.brief
        , parent
        , model = spawn.model
        , step = Just step
        , checkout
        , origin = Fresh
        }
