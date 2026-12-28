{- | The run's questions and needs after one more event. Called only once
"Facts.Questions.Logic.Decide" took the event, so it refuses nothing.
-}
module Facts.Questions.Logic.Evolve (evolve, evolveNeeds) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Facts.Questions.Data.Derived.Pending (Pending (..), Waits (..), isOn)
import Facts.Questions.Data.Derived.Ruling (Ruling (..))
import Facts.Questions.Data.Derived.State (Questions (..))
import Facts.Questions.Data.Stored.Asking (Asking (..))
import Facts.Questions.Data.Stored.Event (QuestionEvent (..))
import Facts.Questions.Data.Stored.Need (Need)
import Facts.Questions.Data.Stored.Question (Kind (Security), Question (..))
import Numeric.Natural (Natural)
import Shared.Stored.QId (QId)

-- | The questions after the event. A need's event leaves them: 'evolveNeeds' takes it.
evolve :: Questions -> QuestionEvent -> Questions
evolve questions = \case
    Asked asking _ ->
        questions
            { pending = questions.pending <> [Pending asking ForTriage]
            , everAsked = Set.insert asking.question.qid questions.everAsked
            }
    RetaggedSecurity qid -> adjusted qid $ \pending ->
        pending
            { asking =
                pending.asking
                    { question = Question qid Security pending.asking.question.text
                    }
            }
    -- Built with no check: @decide@ took the line, so its row allows the ruling and its basis stands.
    RuledOn qid proposal ->
        (closed qid)
            { rulings =
                questions.rulings
                    <> [ Accepted qid open.asking.question.kind proposal
                       | open <- questions.pending
                       , isOn qid open
                       ]
            }
    Forwarded qid _ -> adjusted qid $ \pending -> pending {waits = ForAnswer}
    Answered qid _ _ _ -> closed qid
    QuestionParked qid why -> adjusted qid $ \pending -> pending {waits = ForLater why}
    UserNeeded _ -> questions
    UserNeededDone _ _ -> questions
  where
    adjusted qid change = questions {pending = adjust qid change questions.pending}
    closed qid = questions {pending = filter (not . isOn qid) questions.pending}

adjust :: QId -> (Pending -> Pending) -> [Pending] -> [Pending]
adjust qid change =
    map (\pending -> if isOn qid pending then change pending else pending)

{- | What the user has yet to do by hand after the event logged at this seq.
Apart from 'evolve', as a question's event needs no seq. A question's event
leaves the needs.
-}
evolveNeeds ::
    Map Natural Need -> Natural -> QuestionEvent -> Map Natural Need
evolveNeeds needs n = \case
    UserNeeded need -> Map.insert n need needs
    UserNeededDone target _ -> Map.delete target needs
    Asked _ _ -> needs
    RetaggedSecurity _ -> needs
    RuledOn _ _ -> needs
    Forwarded _ _ -> needs
    Answered {} -> needs
    QuestionParked _ _ -> needs
