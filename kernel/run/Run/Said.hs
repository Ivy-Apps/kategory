{- | The user's messages and the answers they gave. The links come from the
order of the log and are never saved.
-}
module Run.Said (
    spoken,
    heard,
    underQuestion,
    answersRead,
    rulingsRead,
) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Facts.Notes.Api (Memory (..), NoteEvent (UserMessage), readText)
import Facts.Notes.Api qualified as Note
import Facts.Questions.Api (
    Asking (..),
    Proposal (..),
    Question (..),
    QuestionEvent (..),
    Ruling,
    reworded,
 )
import Numeric.Natural (Natural)
import Run.Event (Envelope (..), Event (..))
import Run.State (Answer (..), RunState (..))
import Shared.Stored.QId (QId)
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.Text (Verbatim, flattened, oneLineText)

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
    answered = Map.fromList (answeredAt kept)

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
    decided = Map.fromListWith (<>) (map (fmap pure) (answeredAt kept <> ruledAt kept))

{- | Each answer as it reads now, with the agent's larger edit of it, if any.
The user's messages under it stay as they are.
-}
answersRead :: RunState -> [Envelope] -> [(Answer, Maybe Verbatim)]
answersRead state kept = map read' state.answers
  where
    read' answer = case answer.given of
        Chose text -> given Chose text
        Other text -> given Other text
      where
        given reply text =
            let (now, edit) = readText (fixAt (answeredAt kept) state answer.about.qid) text
             in (answer {given = reply now}, edit)

-- | The same for each ruling: its answer, as the rest of it says why.
rulingsRead :: RunState -> [Envelope] -> [(Ruling, Maybe Verbatim)]
rulingsRead state kept = map read' state.rulings
  where
    read' ruling =
        let (now, edit) =
                readText
                    (fixAt (ruledAt kept) state ruling.qid)
                    (oneLineText ruling.proposal.answer)
         in (reworded (flattened now) ruling, edit)

-- | The fix of the newest of these lines that decided the question.
fixAt :: [(QId, Natural)] -> RunState -> QId -> Maybe Verbatim
fixAt lines' state qid =
    Map.lookup qid (Map.fromList lines') >>= (`Map.lookup` state.memory.fixes)

-- | The lines that answered a question, oldest first.
answeredAt :: [Envelope] -> [(QId, Natural)]
answeredAt kept =
    [ (qid, line.seq) | line <- kept, OfQuestion (Answered qid _ _ _) <- [line.event]
    ]

-- | The lines that ruled on one, oldest first.
ruledAt :: [Envelope] -> [(QId, Natural)]
ruledAt kept =
    [(qid, line.seq) | line <- kept, OfQuestion (RuledOn qid _) <- [line.event]]
