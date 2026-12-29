-- | A slice's worker sent or stopped with its span, as the hooks log it.
module Processes.Hooks.Logic.Slice (
    sliceSent,
    sliceHalted,
) where

import Data.Maybe (fromMaybe)
import Engine.Plan.Work qualified as Work
import Facts.Workgraph.Api (SliceMove (..), WorkgraphEvent (..))
import Facts.Workgraph.Api qualified as Slice
import Processes.Hooks.Data.Derived.Job (Spawn (..))
import Processes.Hooks.Logic.Binding (SpanLink (..))
import Processes.Hooks.Logic.Source (sliceSentSource, sliceStoppedSource)
import Run.Event (Event (..), Source (..))
import Run.State (RunState (..), WorkerNode (..))
import Run.State qualified as State
import Run.Table (Steps, familyOf)

{- | A worker briefed for a slice its job takes is the slice's worker
sent, at the version its brief names, as @state slice spawned@ records
it: a spawn the lead recorded too holds already ('Slice.sliceHolds'), so it
logs once.
-}
sliceSent :: Steps -> RunState -> Spawn -> [(Source, Event)]
sliceSent steps state spawn =
    [ (sliceSentSource state.run spawn.toolCall, OfWorkgraph (SliceMoved slice sent))
    | Just slice <-
        [Slice.sliceWorked state.slices (familyOf steps spawn.role) spawn.brief]
    , let sent =
            WorkerSent
                ( fromMaybe
                    (Slice.liveVersion state.slices slice)
                    (Slice.briefVersion spawn.brief)
                )
    , not (Slice.sliceHolds (State.fuelOf state) slice sent state.slices)
    ]

{- | A slice's worker stopped with its span, as @state slice stopped@
records it: none when the span works no slice of the plan, so a brief
naming another never keeps its span open, or a stop the lead recorded
holds already ('Slice.sliceHolds'). A run that is over moves no slice: only its
span ends.
-}
sliceHalted :: RunState -> SpanLink -> [(Source, Event)]
sliceHalted state link =
    [ ( sliceStoppedSource link.run link.spanId
      , OfWorkgraph (SliceMoved slice WorkerStopped)
      )
    | not (State.over state)
    , Just (OnSlice slice) <- [State.spanNode state link.spanId]
    , not (Slice.sliceHolds (State.fuelOf state) slice WorkerStopped state.slices)
    , Right _ <- [Work.known Slice.sliceKind slice state.slices]
    ]
