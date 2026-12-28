-- | What a run logs of itself: its start, its sessions, its refusals and the agents it launched.
module Engine.Run.Stored.Event (
    Start (..),
    epochDeadline,
    childDeadline,
    Session (..),
    Note (..),
    RefusalCode (..),
    AgentLaunch (..),
) where

import Data.Char (isDigit)
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, addUTCTime, diffUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Engine.Run.Stored.Principal (Op (..), Principal (..))
import Engine.Run.Stored.Span (Harness (..), Model (..))
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Id (SessionId (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    NonBlank,
    Repo (..),
    RunFlow (..),
 )
import Shared.Stored.Trigger (Trigger)
import Text.Read (readMaybe)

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

{- | A run's deadline from @REVIEW_DEADLINE@'s text: whole seconds since
the Unix epoch, digits only. Any other text is none, which @init@ refuses.
-}
epochDeadline :: Text -> Maybe UTCTime
epochDeadline raw
    -- readMaybe alone takes a sign and spaces.
    | Text.all isDigit raw =
        posixSecondsToUTCTime . fromInteger <$> readMaybe (Text.unpack raw)
    | otherwise = Nothing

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
