{- | What the new tab does next: it starts the agent, and ends the old one once
the new one has the run.

The types hold when a wait may be cut. The shell runs 'Wait' beside the agent
and cancels it when the agent ends. It runs the 'EndOld' a wait ends with to its
end, whatever the agent does. So a wait cut early never signals, and an end once
begun is finished and logged.
-}
module Processes.Relay.Logic.Tab (
    TabAction (..),
    NotTaken (..),
    Wait (..),
    EndOld (..),
    Signal (..),
    Outcome (..),
    tab,
    whenRead,
) where

import Data.Set (Set)
import Numeric.Natural (Natural)
import Processes.Relay.Data.Derived.Backend (Command)
import Processes.Relay.Data.Derived.Environment (Name)
import Processes.Relay.Data.Derived.Process (
    Facts,
    Observed (..),
    Pid,
    Process (..),
 )
import Processes.Relay.Data.Derived.Ticket (Ticket (..))
import Processes.Relay.Logic.Process (alive)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Id (RunId)

data TabAction
    = EnterFolder AbsPath (Bool -> TabAction)
    | DeleteTicket TabAction
    | -- | False on any error: the ticket is not ours.
      TakeTicket (Bool -> TabAction)
    | -- | With only these names of the environment, and the wait beside it.
      StartAgent Command (Set Name) Wait
    | -- | No agent was started.
      Stop NotTaken

data NotTaken = NoFolder | TicketLost
    deriving stock (Eq, Show)

-- | Ends at once when the new agent does.
data Wait
    = -- | The exit code of one @state relay await bound@, in the run's folder.
      AwaitBound (Int -> Wait)
    | -- | In seconds.
      Sleep Natural Wait
    | -- | @state relay await idle@, up to its limit. However it ends, go on.
      AwaitIdle Wait
    | Waited EndOld

-- | Never cut.
data EndOld
    = -- | Nothing when no process has the id. See 'whenRead'.
      ReadFacts Pid (Maybe Facts -> EndOld)
    | Send Signal Pid EndOld
    | -- | Until it is gone, or the end limit is over.
      AwaitGone Process EndOld
    | -- | @state relay ended@, from @/@: the old folder may be gone.
      RecordEnded RunId EndOld
    | Finished Outcome

-- | No SIGKILL: the old agent would archive nothing.
data Signal = Interrupt | Terminate
    deriving stock (Eq, Show)

data Outcome
    = OldEnded
    | OldStillRuns
    | -- | It gets no more signal, and its end is not logged.
      OldUnreadable
    | -- | The next agent can never take the run, so the old one lives.
      NeverBound
    deriving stock (Eq, Show)

tab :: Ticket -> TabAction
tab ticket = EnterFolder ticket.nextFolder $ \case
    False -> DeleteTicket (Stop NoFolder)
    True -> TakeTicket $ \case
        False -> Stop TicketLost
        True -> StartAgent ticket.command ticket.sent (waitFor ticket.run ticket.old)

waitFor :: RunId -> Process -> Wait
waitFor run old = AwaitBound $ \case
    0 -> AwaitIdle (Waited (endOld run old))
    2 -> Waited (Finished NeverBound)
    -- A failure may come at once: the sleep keeps the loop slow.
    _ -> Sleep 1 (waitFor run old)

{- | Reads the old agent's facts again before each signal, as its id may by then
be another process's. SIGTERM only for one that SIGINT did not end.
-}
endOld :: RunId -> Process -> EndOld
endOld run old = foldr signalled (whileAlive (Finished OldStillRuns)) [Interrupt, Terminate]
  where
    signalled signal later = whileAlive (Send signal old.pid (AwaitGone old later))
    whileAlive next = ReadFacts old.pid $ \facts ->
        if alive old facts then next else RecordEnded run (Finished OldEnded)

{- | Answers 'ReadFacts'. A process that cannot be read may be the old agent or a
later one, so nothing more is done to it.
-}
whenRead :: (Maybe Facts -> EndOld) -> Observed -> EndOld
whenRead next = \case
    NoProcess -> next Nothing
    Observed facts -> next (Just facts)
    Unreadable -> Finished OldUnreadable
