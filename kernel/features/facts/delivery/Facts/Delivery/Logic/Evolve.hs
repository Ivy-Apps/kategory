{- | What the outcome of a ship step changes in the run. The run's fold calls
each where its change stands in the fold's own order.
-}
module Facts.Delivery.Logic.Evolve (
    shipped,
    keepsPr,
) where

import Data.List.NonEmpty qualified as NonEmpty
import Data.Set (Set)
import Data.Set qualified as Set
import Engine.Graph.Step (Outcome)
import Facts.Delivery.Data.Stored.Step.Ship (Outcome (..), ShipStep)
import Shared.Stored.Problem (Problem (..))
import Shared.Stored.StepArtifact (Url)

-- | A red CI's failing checks, and the PR a ready, or a skipped one, leaves.
shipped :: Outcome (s :: ShipStep) l -> (Set Problem, Maybe Url)
shipped = \case
    AwaitCiRed _ failing -> (Set.fromList (map Failing (NonEmpty.toList failing)), Nothing)
    ReadyDone url -> (Set.empty, Just url)
    ReadySkipped url -> (Set.empty, Just url)
    DescribeDone _ -> (Set.empty, Nothing)
    VisualDone _ -> (Set.empty, Nothing)
    SimplifyPrDone _ -> (Set.empty, Nothing)
    AwaitCiGreen _ -> (Set.empty, Nothing)
    AwaitCiDeferred -> (Set.empty, Nothing)
    FixPrDone _ -> (Set.empty, Nothing)
    GapsDone -> (Set.empty, Nothing)

-- | A @ready@ that leaves the PR as it is.
keepsPr :: Outcome (s :: ShipStep) l -> Bool
keepsPr = \case
    ReadySkipped _ -> True
    ReadyDone _ -> False
    DescribeDone _ -> False
    VisualDone _ -> False
    SimplifyPrDone _ -> False
    AwaitCiGreen _ -> False
    AwaitCiDeferred -> False
    AwaitCiRed _ _ -> False
    FixPrDone _ -> False
    GapsDone -> False
