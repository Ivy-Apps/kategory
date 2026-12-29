{- | The door of planning: the steps that gather a task's context, write its plan
and its ticket, and settle them with the user.
-}
module Facts.Planning.Api (
    -- * Gather
    GatherStep (..),
    Outcome (..),
    Sing (..),

    -- * Plan
    Correction,
    PlanStep (..),
    correctionText,
    parseCorrection,

    -- * Ticket
    TicketStep,

    -- * Evolve
    correctedBy,
    notesDone,
    spawnOf,
    ticketOf,
) where

import Facts.Planning.Data.Stored.Step.Gather (
    GatherStep (..),
    Outcome (..),
    Sing (..),
 )
import Facts.Planning.Data.Stored.Step.Plan (
    Correction,
    Outcome (..),
    PlanStep (..),
    Sing (..),
    correctionText,
    parseCorrection,
 )
import Facts.Planning.Data.Stored.Step.Ticket (
    Outcome (..),
    Sing (..),
    TicketStep,
 )
import Facts.Planning.Logic.Evolve (
    correctedBy,
    notesDone,
    spawnOf,
    ticketOf,
 )
