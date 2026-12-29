-- | What a relay decides, how the session that handed over ends, and what its end waits for.
module Processes.Handover.Data.Derived.Relay (
    Relay (..),
    Ending (..),
    EndWait (..),
    endWaitName,
) where

import Data.Text (Text)
import Numeric.Natural (Natural)
import Processes.Handover.Data.Stored.SelfResume (RelayRefusal)

-- | What @state relay@ decides: a successor of this restart may start, it may not and why, or nothing waits to be relayed.
data Relay = Relay Natural | Refuse RelayRefusal | NothingToRelay
    deriving stock (Eq, Show)

{- | How a session that handed its run over ends: a launcher (@AGENT_RELAY@)
starts its successor session and ends this one, the user resumes a run they
started with its resume prompt (@/engineer resume <run>@), or the session
just ends and its caller resumes it (a spawned lead).
-}
data Ending = Launches Text | UserResumes Text | EndsByHand
    deriving stock (Eq, Show)

{- | What the relay's end step waits for before it ends the predecessor
(@state relay await@): its successor bound the run, then the predecessor's
turn ended, so the end interrupts no turn.
-}
data EndWait = Bound | Idle
    deriving stock (Bounded, Enum, Eq, Show)

-- | An 'EndWait' as @state relay await@ takes it.
endWaitName :: EndWait -> Text
endWaitName = \case
    Bound -> "bound"
    Idle -> "idle"
