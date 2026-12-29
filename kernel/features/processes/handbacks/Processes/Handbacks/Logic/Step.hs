-- | The step a worker's hand-back closes, who runs it, and the gaps met there.
module Processes.Handbacks.Logic.Step (
    stepArea,
    gapEvents,
    stepHere,
    awaitedStep,
    forkedStep,
    runsStep,
) where

import Control.Applicative ((<|>))
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Engine.Graph.Graph (
    GroupAt (..),
    Metered (..),
    Node (..),
    OpenGraph (..),
    Place (..),
 )
import Engine.Graph.Step (SomeStep (..), stepName)
import Engine.Graph.Stored.AgentRole (AgentRole, roleText)
import Engine.Graph.Stored.StateName (StateName, stateNameText)
import Facts.Gaps.Api (GapArea (..), GapEvent (Gapped), GapLine, lineGap)
import Processes.Handbacks.Data.Stored.Refusal (Refusal (..))
import Run.Catalog (AnyStep (..), stepNamed)
import Run.Event (Event (OfGap))
import Run.Fold (forks)
import Run.State (RunState (..))
import Run.Table (Row (..), Runner (..), Steps, familyOf, row, stepsRunBy)
import Shared.Stored.Text (flattened)

-- | Where a gap was met: the step's name, on one line.
stepArea :: StateName -> GapArea
stepArea = GapArea . flattened . stateNameText

-- | The gaps a hand-back's well-formed @Gap:@ lines log, in order, met here by the worker that sent it.
gapEvents :: GapArea -> AgentRole -> [GapLine] -> [Event]
gapEvents here agent = mapMaybe (fmap (OfGap . Gapped) . lineGap here agent)

{- | The step a worker's hand-back closes: the one forked, as a worker of a
group hands back wherever the run is, before its bind too (structured
concurrency); else the step here.
-}
stepHere ::
    Steps -> OpenGraph -> RunState -> AgentRole -> Maybe (Place, AnyStep)
stepHere steps g state agent =
    forkedStep steps g state agent
        <|> awaitedStep g state
        <|> listToMaybe
            [(place, step) | At place <- [state.at], Just step <- [stepNamed place.name]]

{- | At a group's await, the step its fork starts each child of, at the
fork's state: an implementer works @implement_slice@ while the run awaits
the slices, a fixer @fix_slice@ while it awaits the fix slices, a reviewer
@review_group@ while it awaits the reviewers.
-}
awaitedStep :: OpenGraph -> RunState -> Maybe (Place, AnyStep)
awaitedStep g state =
    listToMaybe
        [ (fork, step)
        | At place <- [state.at]
        , Just (Awaiting group) <- [Map.lookup place g.groupStates]
        , (fork, Forking forked) <- Map.toList g.groupStates
        , forked == group
        , fork.scope == place.scope
        , Just step <- [stepNamed fork.name]
        ]

-- | The step forked that this role runs, if a group's worker of it hands back.
forkedStep ::
    Steps -> OpenGraph -> RunState -> AgentRole -> Maybe (Place, AnyStep)
forkedStep steps g state agent =
    listToMaybe
        [ (metered.place, step)
        | metered <- forks g state
        , step@(AnyStep _ (SomeStep s)) <- stepsRunBy steps agent
        , stepName s == metered.step
        ]

-- | Refuses an agent whose family does not run the step.
runsStep :: Steps -> AgentRole -> AnyStep -> Either Refusal ()
runsStep steps agent (AnyStep _ (SomeStep s)) = case (row steps s).runner of
    Agent runner _
        | runner == familyOf steps agent -> Right ()
        | otherwise ->
            Left . Why $
                label <> " is run by " <> roleText runner <> ", not " <> roleText agent
    Inline -> Left . Why $ label <> " runs inline, not by " <> roleText agent
  where
    label = stateNameText (stepName s)
