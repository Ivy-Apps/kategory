{- | The upgrader flow: bring a repository up to the standard. The lead first
detects how far the repository is from it and keeps the report in the
notes, then picks a mode. @stop@ ends the run there: the repository is at
the standard, and the end names the report. @bootstrap@ gathers, derisks,
plans and settles the upgrade as the engineer's plan, adopts it, files it
as an issue and writes a 10x's prompt to carry it out; the end names the
notes and the issue's url.
-}
module Flows.Upgrader.Logic.Flow (upgrader, UpgraderS) where

import Engine.Graph.Combinator (ChoiceS, choice)
import Engine.Graph.Effect (Eff (PickE), Handler (PickHandler))
import Engine.Graph.Flow (
    Branch (..),
    Branches (..),
    Flow (..),
    Shape (..),
 )
import Engine.Graph.Stored.Step.Fuel (FuelStep (Fuel), Sing (Fuel))
import Engine.Graph.Ty (TyOf (..))
import Facts.Planning.Data.Stored.Step.Gather (
    GatherStep (Detect),
    Sing (Detect),
 )
import Facts.Planning.Data.Stored.Step.Plan (PlanStep (Adopt), Sing (Adopt))
import Facts.Planning.Data.Stored.Step.Ticket (Sing (..), TicketStep (..))
import Flows.Blocks.Logic.Block (
    DeriskS,
    GatherS,
    ProposeS,
    derisk,
    gather,
    propose,
 )

{- | @stop@ is an 'Id' arm with nothing after the pick, so it ends the run:
an 'Exit' would leave the flow an exit, which a whole flow may not have.
So the bootstrap arm holds the rest of the flow. The 10x's 'Brief' sits in
a scope, as the architect's does, so its event reads @10x/brief.written@.
-}
upgrader :: Flow (HandleS PickE UpgraderS) 'Ctx 'Nothing 'Ctx
upgrader =
    Handle PickHandler $
        Do Fuel
            :> Do Detect
            :> choice
                "mode"
                ( #bootstrap
                    :-> gather
                    :> Loop "plan" (derisk :> propose)
                    :> Do Adopt
                    :> Do WriteTicket
                    :> Scope "10x" (Do Brief)
                    :& #stop
                    :-> Id
                    :& End
                )

type UpgraderS =
    DoS Fuel
        :>> DoS Detect
        :>> ChoiceS
                'Ctx
                '[ '("bootstrap", 'Ctx), '("stop", 'Ctx)]
                '[ GatherS
                    :>> LoopS (DeriskS :>> ProposeS)
                    :>> DoS Adopt
                    :>> DoS WriteTicket
                    :>> ScopeS (DoS Brief)
                 , IdS
                 ]
