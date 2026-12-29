-- | What a run logs of itself: its start, its sessions, its refusals and the agents it launched.
module Engine.Run.Stored.Event (
    EngineEvent (..),
    engineEventType,
    Start (..),
    childDeadline,
    Session (..),
    Note (..),
    RefusalCode (..),
    AgentLaunch (..),
) where

import Data.Set (Set)
import Data.Text (Text)
import Data.Time (UTCTime, addUTCTime, diffUTCTime)
import Engine.Graph.Stored.AgentRole (AgentRole)
import Engine.Graph.Stored.StateName (StateName)
import Engine.Run.Stored.Child (Stop, StopCause)
import Engine.Run.Stored.Principal (Op (..), Principal (..))
import Engine.Run.Stored.Span (
    Harness (..),
    Model (..),
    Response,
    SpanEnding,
    SpanStart,
 )
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Id (AgentId, SessionId (..), SpanId)
import Shared.Stored.StepArtifact (
    Branch (..),
    NonBlank,
    Repo (..),
    RunFlow (..),
    Sha,
 )
import Shared.Stored.Text (OneLine)
import Shared.Stored.Trigger (Trigger)

-- | What the engine logs of any run: its life, its sessions and the spans of its agents.
data EngineEvent
    = Started Start
    | {- | The user let the gather loop go on, and why: its researchers and
      questions start afresh.
      -}
      Extended Text
    | -- | The run stops: frozen, it keeps every question and task as they stand.
      Stopped (Stop StopCause)
    | -- | A stopped run goes on where it stopped, and why (@state init --resume --reopen@).
      Reopened Text
    | -- | The escape edge, outside the graph: to the named state, and why.
      Overridden StateName Text
    | -- | An event the run refused, logged so the next read can warn of it.
      Refused Note
    | {- | The lead's session started afresh, so every agent it had at work
      is gone: no task has one until the 10x sends one again.
      -}
      Restarted
    | {- | A worker's hand-back line 1 the run triages as a question of its own
      (@state ask --from <role>@) before it goes on: a stop, or a question with no kind.
      -}
      WorkerHandedBack AgentRole OneLine
    | {- | The agent leading this child run stopped before it handed back: a
      user's stop, its spawner's, a crash (written by the stop hook).
      -}
      AgentEnded AgentId
    | {- | The line of this seq is void, and why: replay drops it and this
      line, as if neither was logged ("Run.Fold").
      -}
      Voided Natural Text
    | {- | The run moved to this worktree, of this GitHub repo when its
      @origin@ names one: the worktree its @init@ logged no longer holds it.
      -}
      WorktreeMoved AbsPath (Maybe Repo)
    | -- | A harness session started on the run (written by the session-start hook).
      SessionStarted Session
    | {- | The run's lead spawned a subagent: a span, named by this line's
      seq, open until a 'SpanEnded' names it (written by the spawn hook).
      -}
      SpanStarted SpanStart
    | {- | The subagent of this span ended, how, what its own requests got
      back, and the commit its checkout was at then (OpenTelemetry's
      @vcs.ref.head.revision@): none when its span ran in no repository, the
      kernel could not read it (a worker that died with no hand-back), or on a
      line from before heads were recorded.
      -}
      SpanEnded SpanId SpanEnding Response (Maybe Sha)
    | {- | The harness agent of this id runs the span: logged where its bind
      file is written, the record that file only caches. The newest one of a
      span is in force.
      -}
      SpanBound SpanId AgentId
    | -- | The run's lead launched an agent in a session of its own.
      Launched AgentLaunch
    | -- | The run's title from here on, logged only: "Run.Title" reads the newest.
      Titled OneLine
    deriving stock (Eq, Show)

-- | An event's type, as the log names it.
engineEventType :: EngineEvent -> Text
engineEventType = \case
    Started _ -> "started"
    Extended _ -> "extend"
    Stopped _ -> "stop"
    Reopened _ -> "reopened"
    Overridden _ _ -> "overridden"
    Refused _ -> "refused"
    Restarted -> "restarted"
    WorkerHandedBack _ _ -> "worker_handed_back"
    AgentEnded _ -> "agent_ended"
    Voided _ _ -> "voided"
    WorktreeMoved _ _ -> "worktree_moved"
    SessionStarted _ -> "session_started"
    SpanStarted _ -> "span_started"
    SpanEnded {} -> "span_ended"
    SpanBound {} -> "span_bound"
    Launched _ -> "launched"
    Titled _ -> "titled"

{- | The run's environment is data here, read by whoever delivers advice, never
by the flow: a flow does not branch on who runs it (law Principal-blind).
-}
data Start = Start
    { flow :: RunFlow
    , notes :: FilePath
    , principal :: Principal
    , interface :: Set Op
    , worktree :: AbsPath
    -- ^ The git top of the directory @init@ ran in.
    , repo :: Maybe Repo
    -- ^ The worktree's GitHub repo, when its @origin@ names one.
    , deadline :: Maybe UTCTime
    {- ^ When the job that runs it is killed, as @REVIEW_DEADLINE@ told
    @init@: none for a run with no time budget.
    -}
    }
    deriving stock (Eq, Show)

{- | When each child of a run that started at this time must have ended,
under the run's deadline: three quarters of the way there, so the lead
keeps the last quarter to triage and report. A deadline already past gives
one past too.
-}
childDeadline :: UTCTime -> UTCTime -> UTCTime
childDeadline started deadline =
    addUTCTime (diffUTCTime deadline started * 3 / 4) started

-- | A harness session as its session-start hook saw it.
data Session = Session
    { harness :: Harness
    -- ^ The harness's own name for itself, its adapter's constant.
    , transcript :: Maybe AbsPath
    {- ^ The session's transcript file. Optional, unlike #552's Appendix B:
    a harness that writes none (OpenCode) leaves the key out.
    -}
    , launchDir :: Maybe AbsPath
    {- ^ The directory the session was launched in, which stays put when its
    shell changes directory: OpenTelemetry's @process.working_directory@ of
    the harness. A harness that names none leaves the key out. The run's
    first one is its origin ('Processes.Handover.Logic.Relay.origin').
    -}
    , trigger :: Trigger
    -- ^ Why the session started on this run. Not @source@: an envelope's is who wrote it.
    , model :: Maybe Model
    -- ^ The model the harness asked for, when the hook names it.
    }
    deriving stock (Eq, Show)

-- | A refusal as the reader saw it: its code, what was wrong, and the fix.
data Note = Note {code :: RefusalCode, message :: Text, fix :: Text}
    deriving stock (Eq, Show)

{- | A refusal's stable snake_case name, low-cardinality like OpenTelemetry's
@error.type@: one per refusal constructor, never @other@.
-}
newtype RefusalCode = RefusalCode {codeText :: Text}
    deriving stock (Eq, Ord, Show)

{- | An agent launched in a session of its own: the repo and worktree it
works in, its branch, its session's title and id. The id ties it to the runs
it starts: it may leave its worktree.
-}
data AgentLaunch = AgentLaunch
    { repo :: Repo
    , worktree :: AbsPath
    , branch :: Branch
    , title :: NonBlank
    -- ^ As logged: an older one may be no title a launcher can pass on.
    , session :: SessionId
    }
    deriving stock (Eq, Show)
