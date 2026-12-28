{- | Every layer of steps, closed: a run's outcome is one of some layer's,
so a match over 'Layer' is a match over every step there is. A new layer is
its module, its 'Layer' constructor here, and the arm each match on 'Layer'
then asks for.
-}
module Run.Catalog (
    Layer (..),
    KnownLayer (..),
    AnyOutcome (..),
    outcome,
    outcomeEvent,
    outcomeData,
    outcomeDecoders,
    AnyStep (..),
    allSteps,
    historicalSteps,
    unrecordedEvents,
    leadRecords,
    stepEvents,
    termSteps,
    termSkips,
    flowOutcomes,
    stepNamed,
    shownEdges,
) where

import Data.Aeson (Object)
import Data.Aeson.Types (Parser, Series)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import Engine.Graph.Flow (
    CapTarget (..),
    Flow (
        Await,
        Capped,
        Case,
        Catch,
        Do,
        Each,
        Fork,
        Handle,
        Id,
        Loop,
        Scope,
        (:>)
    ),
    Name,
    branchesWith,
 )
import Engine.Graph.Flow qualified as Flow
import Engine.Graph.Graph (
    Cap (..),
    Edge,
    Metered (..),
    Node (..),
    OpenGraph (..),
    Place (..),
    outOf,
 )
import Engine.Graph.Step (
    CodOf,
    Decoder,
    DomOf,
    EventName (..),
    Sig,
    SomeOutcome,
    SomeStep (..),
    StateName,
    StepSet (..),
    decodeWith,
    decoderEvent,
    payload,
    sameOutcome,
 )
import Engine.Graph.Step qualified as Step
import Engine.Graph.Stored.Step.Fuel (FuelStep, Sing (Skip), skipOutcomes)
import Engine.Graph.Stored.Step.Pick (PickStep, Sing (Pick), pickOutcomes)
import Engine.Graph.Ty (KnownTy, TyOf (Ctx))
import Facts.Delivery.Data.Stored.Step.Ship (
    Outcome (AwaitCiDeferred),
    ShipStep,
 )
import Facts.Planning.Data.Stored.Step.Gather (GatherStep)
import Facts.Planning.Data.Stored.Step.Plan (PlanStep)
import Facts.Planning.Data.Stored.Step.Ticket (TicketStep)
import Facts.Review.Data.Stored.Step.Review (ReviewStep, Sing (Review))
import Facts.Review.Data.Stored.Step.ReviewRun (
    ReviewRunStep,
    Sing (GatherSources, VerifyPlan),
 )
import Facts.Workgraph.Data.Stored.Step.Build (BuildStep)
import Facts.Workgraph.Data.Stored.Step.Fan (FanStep)
import Shared.Stored.Fuel (PerFuel, SkipWhen)

-- | A layer of steps, by the kind of its steps.
data Layer k where
    GatherLayer :: Layer GatherStep
    PlanLayer :: Layer PlanStep
    BuildLayer :: Layer BuildStep
    ReviewLayer :: Layer ReviewStep
    ReviewRunLayer :: Layer ReviewRunStep
    ShipLayer :: Layer ShipStep
    TicketLayer :: Layer TicketStep
    FanLayer :: Layer FanStep
    PickLayer :: Layer PickStep
    FuelLayer :: Layer FuelStep

deriving stock instance Show (Layer k)

-- | The layer a kind of steps is, so an outcome names its own.
class (StepSet k) => KnownLayer k where
    layer :: Layer k

instance KnownLayer GatherStep where layer = GatherLayer
instance KnownLayer PlanStep where layer = PlanLayer
instance KnownLayer BuildStep where layer = BuildLayer
instance KnownLayer ReviewStep where layer = ReviewLayer
instance KnownLayer ReviewRunStep where layer = ReviewRunLayer
instance KnownLayer ShipStep where layer = ShipLayer
instance KnownLayer TicketStep where layer = TicketLayer
instance KnownLayer FanStep where layer = FanLayer
instance KnownLayer PickStep where layer = PickLayer
instance KnownLayer FuelStep where layer = FuelLayer

-- | The layers, in the order the flows run them.
layers :: [SomeLayer]
layers =
    [ SomeLayer GatherLayer
    , SomeLayer PlanLayer
    , SomeLayer BuildLayer
    , SomeLayer ReviewLayer
    , SomeLayer ReviewRunLayer
    , SomeLayer ShipLayer
    , SomeLayer TicketLayer
    , SomeLayer FanLayer
    , SomeLayer PickLayer
    , SomeLayer FuelLayer
    ]
  where
    _listsEvery :: Layer k -> ()
    _listsEvery = \case
        GatherLayer -> ()
        PlanLayer -> ()
        BuildLayer -> ()
        ReviewLayer -> ()
        ReviewRunLayer -> ()
        ShipLayer -> ()
        TicketLayer -> ()
        FanLayer -> ()
        PickLayer -> ()
        FuelLayer -> ()

data SomeLayer where
    SomeLayer :: (KnownLayer k) => Layer k -> SomeLayer

-- | A step's outcome, or a mode's skip, with the layer it is of.
data AnyOutcome where
    AnyOutcome :: (KnownLayer k) => Layer k -> SomeOutcome k -> AnyOutcome

instance Show AnyOutcome where
    showsPrec d (AnyOutcome _ o) = showsPrec d o

instance Eq AnyOutcome where
    AnyOutcome _ o == AnyOutcome _ o' = sameOutcome o o'

-- | An outcome of its layer, packed by the layer's total 'pack'.
outcome :: (KnownLayer k) => Step.Outcome (s :: k) l -> AnyOutcome
outcome o = AnyOutcome layer (pack o)

-- | The graph's name for the edge an outcome takes: its step's, then its leg's.
outcomeEvent :: AnyOutcome -> EventName
outcomeEvent (AnyOutcome _ o) = Step.outcomeEvent o

-- | The outcome's @data@ on the wire.
outcomeData :: AnyOutcome -> Series
outcomeData (AnyOutcome _ o) = payload o

{- | A reader per outcome of every layer, each keyed by the event it reads:
a flow's picks and skips are read where the flows are known ("Run.Role").
-}
outcomeDecoders :: [(EventName, Object -> Parser AnyOutcome)]
outcomeDecoders = foldMap readers layers
  where
    readers (SomeLayer l) = map (reader l) decoders
    reader ::
        (KnownLayer k) =>
        Layer k -> Decoder k -> (EventName, Object -> Parser AnyOutcome)
    reader l d = (decoderEvent d, fmap (AnyOutcome l) . decodeWith d)

-- | A step of some layer, with its types known.
data AnyStep where
    AnyStep :: (KnownLayer k) => Layer k -> SomeStep k -> AnyStep

-- | Every step 'Engine.Graph.Flow.Do' draws, layer by layer, in the order the flows run them.
allSteps :: [AnyStep]
allSteps = foldMap stepsOf layers
  where
    stepsOf (SomeLayer l) = map (AnyStep l) layerSteps

{- | The steps no flow draws any more, whose outcomes old logs still hold:
their readers stay (ADR 0023), so each old line decodes, and the fold
replays it. No layer lists them, so none has a row or a state.

The architect's talk once picked @issue@ and @doc@ itself, and
@engineer@ for a child's brief; finalize now delivers the first two, and
prompt writes the brief. Its pick keeps those labels here, so an old
@architect.issue@ decodes typed: lenient replay drops it as an edge the
graph lacks, and a strict resume refuses the run.

A review's gather once ran a @context@ research loop before its risk loop;
its pick keeps its labels here, so an old @context.enough@ decodes typed
too (ADR 0025).
-}
historicalSteps :: [AnyStep]
historicalSteps =
    [ AnyStep ReviewLayer (SomeStep Review)
    , AnyStep
        PickLayer
        ( SomeStep
            ( Pick @'Ctx @'[ '("issue", 'Ctx), '("doc", 'Ctx), '("engineer", 'Ctx)]
                "architect"
            )
        )
    , AnyStep
        PickLayer
        (SomeStep (Pick @'Ctx @'[ '("enough", 'Ctx), '("research", 'Ctx)] "context"))
    ]

{- | The step outcomes no lead records: a forked child's done, which its
worker's hand-back carries, a pure join's, which passes at once, a
review's gather's, which @state next@ logs with the sources it reads, a
pr-review's verify_plan's, which triage.done's write logs with the groups it
plants, and a deferred CI, which the PR's base decides.
-}
unrecordedEvents :: [EventName]
unrecordedEvents =
    [ EventName (stepName s) name
    | AnyStep _ (SomeStep s) <- allSteps
    , name <- unrecorded (outcomes s)
    ]
        <> stepEvents GatherSources
        <> stepEvents VerifyPlan
        <> [outcomeEvent (outcome AwaitCiDeferred)]
  where
    unrecorded :: Step.Outcomes e o -> [Step.OutcomeName]
    unrecorded = \case
        Step.ChildDone done -> [done]
        Step.PureJoin join -> [join]
        Step.Continues _ -> []
        Step.ExitsOr _ _ -> []
        Step.ExitsOneOf _ -> []
        Step.Branches -> []
        Step.OpensChildren -> []

-- | Whether a lead may record the event at this step, in any scope: none of 'unrecordedEvents'.
leadRecords :: StateName -> EventName -> Bool
leadRecords name event = EventName name event.outcome `notElem` unrecordedEvents

-- | A step's events: its exit and continuing ones, or one per branch.
stepEvents :: (StepSet k) => Sing (s :: k) -> [EventName]
stepEvents s = map (EventName (stepName s)) (Step.outcomeNames (outcomes s))

{- | The pick and skip steps of a term: a flow names its own, with its
labels, so no layer lists them. In the term's order; a fork's child is
its own run, of its own flow.
-}
termSteps :: Flow s i e o -> [AnyStep]
termSteps = \case
    Do s -> drawnStep s
    Capped _ _ (Step s) -> drawnStep s
    -- The forked step is the child's: no pick or skip of this flow.
    Capped _ _ (ForkOf _ _) -> []
    Id -> []
    f :> g -> termSteps f <> termSteps g
    Loop _ body -> termSteps body
    Case branches -> concat (branchesWith termSteps branches)
    Flow.Exit -> []
    Each body -> termSteps body
    Fork _ _ -> []
    Await _ -> []
    Catch body -> termSteps body
    Scope _ body -> termSteps body
    Handle _ body -> termSteps body

-- | Each optional block of a term, by its name, with the levels that skip it: in the term's order.
termSkips :: Flow s i e o -> [(Name, PerFuel SkipWhen)]
termSkips flow =
    [(name, when) | AnyStep FuelLayer (SomeStep (Skip name when)) <- termSteps flow]

-- | The step, when it is a pick or a skip: a layer that lists its steps has it in 'allSteps'.
drawnStep ::
    forall k (s :: k).
    (StepSet k, KnownTy (DomOf (Sig s)), KnownTy (CodOf (Sig s))) =>
    Sing s -> [AnyStep]
drawnStep s = case (eqT @k @PickStep, eqT @k @FuelStep) of
    (Just Refl, _) -> [AnyStep PickLayer (SomeStep s)]
    (_, Just Refl) -> [AnyStep FuelLayer (SomeStep s) | not (null (skipOutcomes s))]
    (Nothing, Nothing) -> []

-- | The outcomes of a flow's pick or skip, which carry no data.
flowOutcomes :: AnyStep -> [AnyOutcome]
flowOutcomes (AnyStep l (SomeStep s)) = case l of
    PickLayer -> map (AnyOutcome PickLayer) (pickOutcomes s)
    FuelLayer -> map (AnyOutcome FuelLayer) (skipOutcomes s)
    GatherLayer -> []
    PlanLayer -> []
    BuildLayer -> []
    ReviewLayer -> []
    ReviewRunLayer -> []
    ShipLayer -> []
    TicketLayer -> []
    FanLayer -> []

-- | The step a state is named after; a fan-out's state names none.
stepNamed :: StateName -> Maybe AnyStep
stepNamed name = lookup name [(nameOf some, some) | some <- allSteps]
  where
    nameOf (AnyStep _ (SomeStep s)) = stepName s

{- | The edges out of a state in the order they are shown: a choice's
actions' first, in the order the term declares them, each one's outcomes as
its step declares them; then the state's own, by name.
-}
shownEdges :: OpenGraph -> Place -> [(EventName, Edge Node)]
shownEdges g place = sortOn (shown . fst) (outOf place g.edges)
  where
    ranks =
        Map.fromList
            [ (metered.step, cap.rank)
            | (metered, cap) <- Map.toList g.caps
            , metered.place == place
            , metered.step /= place.name
            ]
    shown event = case Map.lookup event.step ranks of
        Just rank -> (0 :: Int, rank, declared event)
        Nothing -> (1, 0, 0)
    declared event = case stepNamed event.step of
        Just (AnyStep _ (SomeStep s)) -> length (takeWhile (/= event) (stepEvents s))
        Nothing -> 0
