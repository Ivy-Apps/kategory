-- | What a run logs of its questions, and of what the user must do by hand.
module Facts.Questions.Data.Stored.Event (
    QuestionEvent (..),
    questionEventType,
) where

import Data.Set (Set)
import Data.Text (Text)
import Facts.Questions.Data.Stored.Asking (Asking)
import Facts.Questions.Data.Stored.Decider (Decider)
import Facts.Questions.Data.Stored.Need (Need)
import Facts.Questions.Data.Stored.Question (Above, Proposal)
import Numeric.Natural (Natural)
import Shared.Stored.QId (QId)
import Shared.Stored.Reply (Reply)
import Shared.Stored.RunLabel (RunLabel)
import Shared.Stored.StepArtifact (NonBlank)
import Shared.Stored.Text (OneLine)

data QuestionEvent
    = {- | A question for this run to rule on or forward: its own, or one handed
      up to it, under the id it was first asked by, and the labels it was
      asked with. The fold reads the 'Asking' alone.
      -}
      Asked Asking (Set RunLabel)
    | {- | The question is 'Facts.Questions.Data.Stored.Question.Security' from here on. The event names no
      kind, so none re-tags a question away from it (law Ceiling).
      -}
      RetaggedSecurity QId
    | -- | This run ruled on the question (law Audit).
      RuledOn QId Proposal
    | -- | This run passed the question up, to whoever started it.
      Forwarded QId Above
    | -- | The answer that came down, who gave it, and who decided it.
      Answered QId Reply Above Decider
    | {- | The question waits for a later answer, and why: it stays open, and
      only 'Answered' closes it. Not @Parked@: a task's 'TaskState' is.
      -}
      QuestionParked QId OneLine
    | -- | The user must do something by hand, open until a 'UserNeededDone' names its seq.
      UserNeeded Need
    | -- | The need logged at this seq of the run is done, maybe with a note.
      UserNeededDone Natural (Maybe NonBlank)
    deriving stock (Eq, Show)

-- | An event's type, as the log names it.
questionEventType :: QuestionEvent -> Text
questionEventType = \case
    Asked _ _ -> "asked"
    RetaggedSecurity _ -> "retagged"
    RuledOn _ _ -> "ruled"
    Forwarded _ _ -> "forwarded"
    Answered {} -> "answered"
    QuestionParked _ _ -> "parked"
    UserNeeded _ -> "user_needed"
    UserNeededDone _ _ -> "user_needed_done"
