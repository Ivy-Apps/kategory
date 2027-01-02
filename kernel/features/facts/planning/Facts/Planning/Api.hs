{- | The door of planning: the steps that gather a task's context, write its plan
and its ticket, and settle them with the user.
-}
module Facts.Planning.Api (
    -- * Events
    PlanningEvent (..),
    planningEventType,
    planningEventData,
    planningEventReaders,

    -- * Gather
    GatherStep (..),
    Outcome (..),
    Sing (..),

    -- * Plan
    Correction,
    PlanStep (..),
    correctionText,
    correctedTo,
    parseCorrection,

    -- * Ticket
    TicketStep,

    -- * Evolve
    correctedBy,
    notesDone,
    spawnOf,
    ticketOf,
) where

import Facts.Planning.Data.Stored.Codec (
    planningEventData,
    planningEventReaders,
 )
import Facts.Planning.Data.Stored.Event (PlanningEvent (..), planningEventType)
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
    correctedTo,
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
