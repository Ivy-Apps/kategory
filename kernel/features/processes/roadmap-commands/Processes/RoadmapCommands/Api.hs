{- | The door of the roadmap's commands: their arguments, how their flags are
read, what they log, which starts of its items are over, and how a take, a
refusal and where each item stands read.
-}
module Processes.RoadmapCommands.Api (
    -- * The arguments of @state roadmap@
    RoadmapStep (..),
    roadmapInfo,

    -- * An edit as typed, and what it logs
    TypedEdit (..),
    TypedFlags (..),
    ChangeOnly (..),
    typedBrief,
    readItem,
    briefNotStored,
    acceptedLines,
    editEvents,
    EditStop (..),
    Input (..),
    InputRefusal (..),
    BriefTaker (..),
    BriefFault (..),
    EditRefusal (..),

    -- * Chief's act on an item
    ChiefAct (..),
    deployStepText,
    actEvent,

    -- * A take of another run's roadmap
    takeEvents,
    TakeStop (..),
    takenLines,

    -- * Where each item stands
    StartSession (..),
    endedStarts,
    runEnds,
    hubLines,
    listLines,
    nextStepOf,
    stoppedText,
    retryText,

    -- * Why a command is refused
    Refused (..),
    Fix (..),
    editRefused,
    inputRefused,
    notMade,
    takeRefused,
) where

import Processes.RoadmapCommands.Logic.Edit
import Processes.RoadmapCommands.Logic.Ended
import Processes.RoadmapCommands.Logic.Input
import Processes.RoadmapCommands.Logic.Typed
import Processes.RoadmapCommands.View.Command (RoadmapStep (..), roadmapInfo)
import Processes.RoadmapCommands.View.Forms
import Processes.RoadmapCommands.View.Refusal
import Processes.RoadmapCommands.View.Standing
import Processes.RoadmapCommands.View.Taken
