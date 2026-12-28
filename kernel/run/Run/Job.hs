{- | A worker's job: what of its role's brief an open worker of the run
works, read off its span ('Fold.workers'), and which job a starting agent
holds. A start names no spawn call, so the job is resolved from the run:
by the agent's prompt where its harness gives one, else the one open worker
that fits, else none or several.
-}
module Run.Job (
    BriefPart (..),
    Job (..),
    Found (..),
    Prompted (..),
    jobsOf,
    starting,
) where

import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Engine.Graph.Flow (AgentRole)
import Engine.Graph.Step (StateName)
import Facts.Review.Data.Stored.Slot (Slot)
import Facts.Review.Data.Stored.Verification (VerifierGroup)
import Run.State (Worker (..), WorkerNode (..))
import Shared.Stored.Id (SliceId, SpanId (..))
import Shared.Stored.StepArtifact (TaskId)

{- | What of a role's brief to print: all of it, with a child engineer's
task, an implementer's slice, a reviewer's slot, or one step's section.
-}
data BriefPart
    = Whole (Maybe TaskId)
    | OfSlice SliceId
    | OfReviewer Slot
    | OfVerifier VerifierGroup
    | Section StateName
    deriving stock (Eq, Show)

{- | An open worker's job: its span, its role, and the part of its role's
brief it works, none when its brief names no node and its role runs no
step where the run is.
-}
data Job = Job {spanId :: SpanId, role :: AgentRole, part :: Maybe BriefPart}
    deriving stock (Eq, Show)

-- | What fits an asker: none, one, or two and more.
data Found a = NoJob | OneJob a | Jobs a a [a]
    deriving stock (Eq, Show)

{- | The run's open workers as jobs, oldest first, given the step a role
runs where the run is: a slice's worker works the slice, a reviewer's the
reviewer, any other that step.
-}
jobsOf :: (AgentRole -> Maybe StateName) -> [Worker] -> [Job]
jobsOf stepOf = map job
  where
    job worker = Job (SpanId worker.spawnedAt) worker.role $ case worker.node of
        OnSlice slice -> Just (OfSlice slice)
        OnReviewer reviewer -> Just (OfReviewer reviewer)
        OnVerifier group -> Just (OfVerifier group)
        OnNoNode -> Section <$> stepOf worker.role

{- | What an agent tells of its spawn as it starts: the spans whose brief is
its prompt, or nothing, as a harness that gives no prompt (OpenCode).
-}
data Prompted = Briefed (Set SpanId) | Unprompted
    deriving stock (Eq, Show)

{- | The jobs an agent of this role may take at its start, other agents
holding these spans: the open spans of its role none holds, so it never
takes a held one. A prompted agent takes the newest of them its prompt
briefed, or none: spawns of one prompt are interchangeable, and a failed
spawn leaves an older one open. An unprompted one takes the only one.
-}
starting :: AgentRole -> Set SpanId -> Prompted -> [Job] -> Found Job
starting role held prompted jobs = case prompted of
    Briefed briefs ->
        -- Jobs are oldest first ('jobsOf'): the newest is the last.
        maybe
            NoJob
            OneJob
            (listToMaybe (reverse [job | job <- open, Set.member job.spanId briefs]))
    Unprompted -> foundOf open
  where
    open = [job | job <- jobs, job.role == role, Set.notMember job.spanId held]

foundOf :: [a] -> Found a
foundOf = \case
    [] -> NoJob
    [one] -> OneJob one
    first : second : rest -> Jobs first second rest
