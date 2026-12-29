-- | The door of the delivery: the steps that ship a diff as a pull request.
module Facts.Delivery.Api (
    Outcome (..),
    ShipStep (..),
    Sing (..),
    Readiness (..),
    keepsPr,
    shipped,
) where

import Facts.Delivery.Data.Derived.Readiness (Readiness (..))
import Facts.Delivery.Data.Stored.Step.Ship (
    Outcome (..),
    ShipStep (..),
    Sing (..),
 )
import Facts.Delivery.Logic.Evolve (keepsPr, shipped)
