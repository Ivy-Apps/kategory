{- | The name of a flow a run follows. A leaf, so a breakdown's task can name
its flow without importing the flows themselves: "Run.Role" re-exports it
with each flow's definition.
-}
module Shared.Stored.FlowName (
    FlowName (..),
    LedFlow (..),
    ReviewedFlow (..),
    ledFlow,
    reviewedFlow,
    flowKind,
    ledOf,
    defaultLed,
    defaultFlow,
    flowText,
    namedFlowText,
    fixedFuel,
) where

import Data.Text (Text)
import Shared.Stored.Fuel (Fuel (Max))

{- | The Fuel a flow runs at whoever starts it: the 10x picks each task's
Fuel and runs at Max itself, so its user is asked none.
-}
fixedFuel :: FlowName -> Maybe Fuel
fixedFuel = \case
    TenXFlow -> Just Max
    EngineerFlow -> Nothing
    ArchitectFlow -> Nothing
    UpgraderFlow -> Nothing
    FleetFlow -> Nothing
    ReviewFlow -> Nothing
    PrReviewFlow -> Nothing

{- | A flow a run follows. Each but the two review flows is named after the
role that leads it: the review-lead leads @review@ and @pr-review@
("Run.Role").
-}
data FlowName
    = EngineerFlow
    | TenXFlow
    | ArchitectFlow
    | UpgraderFlow
    | FleetFlow
    | ReviewFlow
    | PrReviewFlow
    deriving stock (Eq, Show, Enum, Bounded)

{- | A flow its role leads: every flow but the review flows, whose run
reviews a target instead ("Shared.Stored.StepArtifact" 'RunFlow').
-}
data LedFlow = Engineer | TenX | Architect | Upgrader | Fleet
    deriving stock (Eq, Show, Enum, Bounded)

ledFlow :: LedFlow -> FlowName
ledFlow = \case
    Engineer -> EngineerFlow
    TenX -> TenXFlow
    Architect -> ArchitectFlow
    Upgrader -> UpgraderFlow
    Fleet -> FleetFlow

-- | A flow whose run reviews a target ("Shared.Stored.StepArtifact" 'RunFlow').
data ReviewedFlow = Review | PrReview
    deriving stock (Eq, Show, Enum, Bounded)

reviewedFlow :: ReviewedFlow -> FlowName
reviewedFlow = \case
    Review -> ReviewFlow
    PrReview -> PrReviewFlow

-- | The one split of flow names: a run reviews a target or its role leads it.
flowKind :: FlowName -> Either ReviewedFlow LedFlow
flowKind = \case
    EngineerFlow -> Right Engineer
    TenXFlow -> Right TenX
    ArchitectFlow -> Right Architect
    UpgraderFlow -> Right Upgrader
    FleetFlow -> Right Fleet
    ReviewFlow -> Left Review
    PrReviewFlow -> Left PrReview

-- | The led flow a name is, unless it names a review flow.
ledOf :: FlowName -> Maybe LedFlow
ledOf = either (const Nothing) Just . flowKind

-- | The flow a run, or a breakdown's task, follows when none is named.
defaultLed :: LedFlow
defaultLed = Engineer

-- | 'defaultLed', named.
defaultFlow :: FlowName
defaultFlow = ledFlow defaultLed

-- | Its wire name: @--flow@'s and the step table's.
flowText :: FlowName -> Text
flowText = \case
    EngineerFlow -> "engineer"
    TenXFlow -> "10x"
    ArchitectFlow -> "architect"
    UpgraderFlow -> "upgrader"
    FleetFlow -> "fleet"
    ReviewFlow -> "review"
    PrReviewFlow -> "pr-review"

{- | Its wire name, unless it is 'defaultFlow', which a line or an encoding
leaves out so it reads as it did before flows.
-}
namedFlowText :: FlowName -> Maybe Text
namedFlowText flow
    | flow == defaultFlow = Nothing
    | otherwise = Just (flowText flow)
