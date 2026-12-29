-- | Which hook records which of a flow's events, as @state show@ lists them.
module Processes.Hooks.View.Recorded (hookLines) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Graph.Flow (qualifyEvent)
import Engine.Graph.Graph (OpenGraph (..), Place (..))
import Engine.Graph.Step (
    EventName (..),
    SomeStep (..),
    eventText,
    handedBackOutcome,
    spawnedOutcome,
    stepName,
 )
import Engine.Graph.Stored.AgentRole (roleText)
import Processes.Hooks.Data.Derived.HookName (
    HookName (HandbackHook, SpawnHook),
    hookName,
 )
import Processes.Hooks.Logic.Spawn (opensChild)
import Run.Catalog (AnyStep (..))
import Run.Table (Steps, agentRoles, stepsRunBy)

{- | What the hooks record of the flow's events, so no agent records them
by hand: the spawn and the hand-back of each step a subagent runs as a child
of a choice, the only steps whose spawn a hook sees ('opensChild'), at each
place this flow takes it, named in its scopes. A hook is best effort: the
last line names the commands that record a missed line by hand, but in a
strict run, which records by hook alone.
-}
hookLines ::
    Steps ->
    OpenGraph ->
    -- | How to record by hand what a hook missed; none in a strict run.
    [Text] ->
    [Text]
hookLines steps g missed = case hooked of
    [] -> []
    _ ->
        hooked <> missed
  where
    hooked =
        [ line
        | role <- agentRoles steps
        , AnyStep l (SomeStep s) <- stepsRunBy steps role
        , opensChild l s
        , spawned <-
            Set.toList
                ( Set.fromList
                    [ event
                    | (place, event) <- Map.keys g.edges
                    , place.name == stepName s
                    , event == qualifyEvent place.scope (EventName (stepName s) spawnedOutcome)
                    ]
                )
        , line <-
            [ eventText spawned
                <> ": the "
                <> hookName SpawnHook
                <> " hook, as the lead spawns a "
                <> roleText role
            , eventText spawned {outcome = handedBackOutcome}
                <> ": the "
                <> hookName HandbackHook
                <> " hook, at its hand-back"
            ]
        ]
