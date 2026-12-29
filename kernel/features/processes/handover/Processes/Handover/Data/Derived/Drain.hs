-- | Where a lead that hands its run over stands: who is at work, its mode, its pace and the spawns it owes.
module Processes.Handover.Data.Derived.Drain (
    Drain (..),
    AtWork (..),
    Mode (..),
    Handing (..),
    DrainPace (..),
    Owing (..),
    Held (..),
) where

import Data.List.NonEmpty (NonEmpty)
import Run.State (Worker)
import Shared.Stored.StepArtifact (TaskId)

{- | Whether an agent of the run is at work, and which: the 10x's child
leads, or a step's workers. A successor would lose them, so the lead waits
for them.
-}
data Drain = Drained | Busy (NonEmpty AtWork)
    deriving stock (Eq, Show)

-- | An agent of the run at work: a step's worker, or a child lead on its task.
data AtWork = WorkerAtWork Worker | ChildLeadAtWork TaskId
    deriving stock (Eq, Show)

{- | Where the caller's session stands in a self-resume: it leads, it drains
for its handover, or it handed the run over and has yet to end. The last two
are handover mode: the session that crossed its warn limit stays in it
until it ends, so it starts no big work after its handover either. Once the
run is taken over in that same session, by a successor or by the lead itself,
the session leads again, as does any other session.
-}
data Mode = Leads | HandsOver Handing
    deriving stock (Eq, Show)

-- | Where a session in handover mode stands: before its handover, or after it.
data Handing = Drains | HandedOn
    deriving stock (Eq, Show)

-- | What a drain does to its lead: holds new work back, or leaves the pace to it.
data DrainPace = HoldsNewWork | LeadPaces
    deriving stock (Eq, Show)

{- | Whether the session's drain still owes a spawn, and to which tasks,
oldest first: a task recorded @spawning@ before the drain started waits on
the agent the lead sends it, and the drain waits on that task, so its spawn
is no new work.
-}
data Owing = Owes (NonEmpty TaskId) | OwesNone
    deriving stock (Eq, Show)

{- | Why the run holds its lead's spawn ('spawnRefusal'): the lead drains or
handed over, or 'maxChildLeads' are at work. The spawn hook alone finds the
other refusals, and tells them itself: the ready list's by 'unadmittedText',
a verifier's off its brief as it is found ("App.Shell"'s @spawnLogged@).
-}
data Held = HeldByDrain | HeldAtCap
    deriving stock (Eq, Show)
