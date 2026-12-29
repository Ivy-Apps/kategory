-- | What a spawn records in the run, the span it starts, and the warning on one off the advice.
module Processes.Hooks.Logic.Spawn (
    spawnedAt,
    opensChild,
    offAdvice,
    spanStartOf,
    spawnCallOf,
    verifierUnbriefed,
    reviewerSlot,
    reviewerUnplanned,
    reviewerSpent,
    spanStarted,
    spanIn,
) where

import Control.Monad qualified as Monad
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Graph.Flow (ScopePath)
import Engine.Graph.Graph (
    Edge (..),
    Node (..),
    OpenGraph (..),
    Place (..),
    outOf,
    pickInto,
 )
import Engine.Graph.Step (Sing, SomeStep (..), stepName)
import Engine.Graph.Stored.AgentRole (AgentRole, roleText)
import Engine.Graph.Stored.StateName (StateName)
import Engine.Plan.Work (Kind (..))
import Engine.Run.Stored.Event (EngineEvent (..))
import Engine.Run.Stored.Span (
    Checkout (..),
    Harness,
    SpanOrigin (..),
    SpanStart (..),
 )
import Engine.Run.Stored.Span qualified as Event (Harness (..))
import Facts.Planning.Api qualified as Gather
import Facts.Planning.Api qualified as Ticket
import Facts.Review.Api qualified as Review
import Facts.Review.Api qualified as Reviewer
import Facts.Review.Api qualified as Verifier
import Facts.Workgraph.Api qualified as Build
import Facts.Workgraph.Api qualified as Fan
import Processes.Hooks.Data.Derived.Job (Spawn (..), Want (..))
import Processes.Hooks.Data.Stored.Denial (ToolCallId)
import Processes.Hooks.Logic.Binding (SpanLink (..))
import Processes.Hooks.Logic.Role (atStep, inFlows, spawnedBeside)
import Processes.Hooks.Logic.Source (spanStartedSource)
import Run.Catalog (AnyStep (..), Layer (..))
import Run.Event (Event (..), Source (..), tookEvent, tookIn)
import Run.Role (drawnOutcomes)
import Run.State (RunState (..), askedAt)
import Run.State qualified as State
import Run.Table (Steps, familyOf, stepsRunBy)
import Shared.Stored.Id (RunId, SpanId (..))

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

-- | The call of a lead's spawn, when it names one: the spawn hook may deny it.
spawnCallOf :: Want -> Maybe ToolCallId
spawnCallOf = \case
    SpawnRole _ spawn _ _ -> (.toolCall) <$> spawn
    ResumeRun _ -> Nothing
    StartsSpan _ -> Nothing
    HandedBack {} -> Nothing
    SpanHandback {} -> Nothing
    ContextGrew {} -> Nothing

-- | The reviewer's slot a spawn's brief names, if its role takes one.
reviewerSlot :: Steps -> Spawn -> Maybe Review.Slot
reviewerSlot steps spawn = Reviewer.briefSlot (familyOf steps spawn.role) spawn.brief

{- | A reviewer briefed for a slot the run's plan lacks, refused as it is
recorded: the fold skips such a span, so the lead would never learn its
brief names no slot.
-}
reviewerUnplanned :: Reviewer.ReviewerWork -> Review.Slot -> Maybe State.Refusal
reviewerUnplanned reviewers slot =
    State.ReviewerRefused <$> Reviewer.unplanned slot reviewers

{- | A reviewer's worker its slot takes no more, as one past its cap of
workers, refused as it starts and never logged: the fold skips such a
span ('Facts.Review.Logic.Evolve.spanned'), so an older log written under
looser caps replays.
-}
reviewerSpent :: RunState -> Review.Slot -> Maybe State.Refusal
reviewerSpent state slot =
    State.ReviewerRefused
        <$> Reviewer.spent (State.fuelOf state) slot state.reviewers

{- | A verifier spawned on a prompt the lead wrote itself, not its brief as
printed, refused as it starts and logged as 'OffBrief' in place of its span:
the lead's own brief drops the gathered sources the verifier checks against.
-}
verifierUnbriefed :: Steps -> Spawn -> Maybe State.Refusal
verifierUnbriefed steps spawn =
    State.VerifierUnbriefed
        <$> Verifier.unbriefed (familyOf steps spawn.role) spawn.brief

{- | The span a spawn starts. The caller's own span is the parent only in this
run ('spanIn'). Its step is the run's before the batch: the step that
spawned it, not one the spawn's own events move to.
-}
spanStarted ::
    Steps ->
    Event.Harness ->
    RunState ->
    Maybe SpanLink ->
    (Spawn, Checkout) ->
    (Source, Event)
spanStarted steps harness state parent (spawn, checkout) =
    ( spanStartedSource state.run spawn.toolCall
    , OfEngine
        ( SpanStarted
            ( spanStartOf
                steps
                harness
                (spanIn state.run parent)
                (askedAt state)
                checkout
                spawn
            )
        )
    )

-- | The span a link names in this run: a span names none of another run.
spanIn :: RunId -> Maybe SpanLink -> Maybe SpanId
spanIn run = fmap (.spanId) . Monad.mfilter ((== run) . (.run))
