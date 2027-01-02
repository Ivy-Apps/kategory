{- | The user's messages and the answers they gave. The links come from the
order of the log and are never saved.
-}
module Run.Said (
    spoken,
    heard,
    underQuestion,
) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Facts.Notes.Api (Memory (..), NoteEvent (UserMessage))
import Facts.Notes.Api qualified as Note
import Facts.Questions.Api (Asking (..), Question (..), QuestionEvent (..))
import Numeric.Natural (Natural)
import Run.Event (Envelope (..), Event (..))
import Run.State (RunState (..))
import Shared.Stored.QId (QId)

{- | The newest answer of each question, by its line, and each message logged
between the question and it. A message may speak to several questions. One sent
before the question or after the answer is none of them.
-}
spoken :: [Envelope] -> Map QId (Natural, [Natural])
spoken kept = Map.intersectionWith between asked answered
  where
    between from to = (to, [n | n <- messages, from < n, n < to])
    messages = [line.seq | line <- kept, OfNote (UserMessage _) <- [line.event]]
    asked =
        Map.fromListWith
            min
            [ (asking.question.qid, line.seq)
            | line <- kept
            , OfQuestion (Asked asking _) <- [line.event]
            ]
    answered =
        Map.fromList
            [ (qid, line.seq) | line <- kept, OfQuestion (Answered qid _ _ _) <- [line.event]
            ]

{- | The run's memory with each message under the newest answer it spoke to.
To read by only: a move is judged by the run's own memory.
-}
heard :: RunState -> [Envelope] -> Memory
heard state kept =
    Note.linked
        ( Map.fromListWith
            max
            [(n, answer) | (answer, messages) <- Map.elems (spoken kept), n <- messages]
        )
        state.memory

{- | The lines under a question's answers and rulings, by seq: each message
that spoke to it and has no place of its own, and each line merged under one.
-}
underQuestion :: RunState -> [Envelope] -> QId -> [Natural]
underQuestion state kept = \qid ->
    sort . nubOrd $
        filter
            (`Map.notMember` state.memory.places)
            (foldMap snd (Map.lookup qid links))
            <> foldMap (Note.standingUnder state.memory) (Map.findWithDefault [] qid decided)
  where
    links = spoken kept
    decided =
        Map.fromListWith
            (<>)
            ( [ (qid, [line.seq])
              | line <- kept
              , OfQuestion (Answered qid _ _ _) <- [line.event]
              ]
                <> [(qid, [line.seq]) | line <- kept, OfQuestion (RuledOn qid _) <- [line.event]]
            )
