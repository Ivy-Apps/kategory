{- | A question as the log holds it: its kind, its words, the answer a role
proposes and who it is sent up to. Who may answer it is
"Facts.Questions.Logic.Authority".
-}
module Facts.Questions.Data.Stored.Question (
    Kind (..),
    kindName,
    parseKind,
    Question (..),
    Proposal (..),
    Basis (..),
    Above (..),
) where

import Data.Text (Text)
import Engine.Run.Stored.Weight (Weight)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.Id (EventId, RunId)
import Shared.Stored.QId (QId)
import Shared.Stored.Text (OneLine)

{- | What a question is about, which decides who may answer it. 'Security' is
above every other kind and the rest are not ordered, so no 'Ord': only
'Facts.Questions.Logic.Triage.raise' moves a kind, and only up to 'Security'.
-}
data Kind = Fact | Pick | Design | Scope | Confirm | Security | Stuck
    deriving stock (Eq, Show, Enum, Bounded)

-- | The wire name, as a hand-back's @NEEDS_DECISION <Kind>@ spells it.
kindName :: Kind -> Text
kindName = \case
    Fact -> "Fact"
    Pick -> "Pick"
    Design -> "Design"
    Scope -> "Scope"
    Confirm -> "Confirm"
    Security -> "Security"
    Stuck -> "Stuck"

parseKind :: Text -> Maybe Kind
parseKind = parseByName kindName

data Question = Question {qid :: QId, kind :: Kind, text :: OneLine}
    deriving stock (Eq, Show)

-- | A role's answer, before 'Facts.Questions.Logic.Triage.triage' checks the role may give it.
data Proposal = Proposal
    { answer :: OneLine
    , why :: OneLine
    , cost :: OneLine
    , basis :: Maybe Basis
    , weight :: Weight
    }
    deriving stock (Eq, Show)

{- | What a ruling rests on: why one on a 'Security' question may stand without
the user, or the event that settles a 'Design' or 'Scope' one in a child run.
-}
data Basis
    = -- | The event that answered it, such as the user's earlier answer, or that settles it.
      AnsweredBy EventId
    | -- | Why the answer is obvious.
      Obvious OneLine
    deriving stock (Eq, Show)

-- | Whoever started a run: where its questions go and its answers come from.
data Above
    = -- | Ask the user.
      TheUser
    | -- | Hand back with the question's @NEEDS_DECISION@ line to the parent run.
      ParentRun RunId
    | -- | Hand back with the question's @NEEDS_DECISION@ line to the agent that spawned this one, which holds no run of this one's.
      TheCaller
    deriving stock (Eq, Show)
