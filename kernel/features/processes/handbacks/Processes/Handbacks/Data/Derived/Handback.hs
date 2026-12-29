-- | A worker's hand-back as read from its message, and what the run records of it.
module Processes.Handbacks.Data.Derived.Handback (
    Handback (..),
    Token (..),
    Need (..),
    Typed (..),
    recorded,
    LoggedLine (..),
    UnloggedLine (..),
) where

import Data.Set (Set)
import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole)
import Engine.Graph.Stored.Waiting (Waiting)
import Engine.Run.Stored.Span qualified as Event (HandoverReason)
import Engine.Run.Stored.Weight (Weight)
import Facts.Gaps.Api (Gap, GapText)
import Facts.Questions.Api (Question)
import Numeric.Natural (Natural)
import Run.Event (Event)
import Shared.Stored.Fuel (Area)
import Shared.Stored.Id (RunId)
import Shared.Stored.StepArtifact (Sha)
import Shared.Stored.Text (OneLine, Verbatim)

data Handback = Handback
    { token :: Maybe Token
    -- ^ 'Nothing' when line 1 is no token: a review-lead's report opens with its table.
    , run :: Maybe RunId
    -- ^ A flow role's own run.
    , reviewedHead :: Maybe Sha
    , simplified :: Maybe Sha
    , touches :: Maybe (Set Area)
    {- ^ 'Nothing' when no @Touches:@ line came: 'Processes.Handbacks.Logic.Typing.typeHandback' reads it as
    every area from an implementer and none from a fixer, the safe default.
    -}
    , brief :: Maybe Natural
    -- ^ The version of its brief an implementer hands back for, its @Brief: v<n>@ line.
    , remaining :: Maybe Text
    {- ^ What an implementer left undone, its @Remaining:@ line as its commit
    has it: a successor takes it on. A line that says none ('Shared.Stored.StepArtifact.nonNone') is
    no line: nothing is left.
    -}
    , important :: [Text]
    -- ^ Every @Ruling IMPORTANT@ line past its mark, in order: the run's rulings the user should see.
    }
    deriving stock (Eq, Show)

data Token
    = Ready OneLine
    | NeedsDecision Need
    | -- | What the sender cannot wait on itself, and its ref: the parent waits.
      Await Waiting OneLine
    | {- | A tasked child's handover, its run named on the @Run:@ line: its
      parent waits on nothing, it resumes the child with a fresh agent
      ('Processes.Handbacks.Logic.Child.childGone'). Any other run refuses it as 'NotAwaitable'.
      -}
      AwaitHandover Event.HandoverReason
    | Blocked OneLine
    | Failed OneLine
    deriving stock (Eq, Show)

data Need
    = -- | Asked already by a flow role's @state ask@, under its id.
      Asks Question
    | StuckOn OneLine
    | PlanWrong OneLine
    | -- | No kind given: the reader triages it.
      Untyped OneLine
    deriving stock (Eq, Show)

-- | What a hand-back records, and a question for the run itself to triage.
data Typed = Typed {events :: [Event], untriaged :: Maybe OneLine}
    deriving stock (Eq, Show)

-- | These events, with nothing to triage.
recorded :: [Event] -> Typed
recorded events = Typed events Nothing

-- | What a hand-back's line logs, whatever its step makes of the hand-back.
data LoggedLine
    = LoggedGap Gap
    | -- | What a worker of this role decided.
      LoggedDecision AgentRole Weight Verbatim
    deriving stock (Eq, Show)

-- | A line that means to log and logs nothing: its hand-back is still taken, and recording it prints the fix.
data UnloggedLine = MalformedGap GapText | BlankDecision
    deriving stock (Eq, Show)
