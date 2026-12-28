{- | An answer chief relays into the run that asked: what stands for a question,
what to log, and what was replaced. The user wins: words the user gave through
chief replace chief's own answer, and nothing replaces the user's.
-}
module Processes.Chief.Logic.RelayedAnswer (
    -- * What stands
    Decided (..),
    newestDecided,
    replacedBefore,
    askingOf,
    askerBelow,

    -- * What to log
    ToLog,
    toLog,
    logWith,
    forwardDue,
) where

import Data.Foldable (toList)
import Data.List (find, sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe)
import Engine.Run.Stored.Event (EngineEvent (Voided), Start (..))
import Facts.Notes.Api (NoteEvent (Instructed))
import Facts.Notes.Data.Stored.Instruction (
    About (..),
    Instruction (..),
    InstructionKind (RuleInstruction),
 )
import Facts.Questions.Api (QuestionEvent (Answered, Asked, Forwarded))
import Facts.Questions.Data.Derived.Pending (Pending (..), Waits (..))
import Facts.Questions.Data.Stored.Asking (Asker (..), Asking (..))
import Facts.Questions.Data.Stored.Decider (Decider (..))
import Facts.Questions.Data.Stored.Question (Question (..), deliver)
import Numeric.Natural (Natural)
import Run.Event (Envelope (..), Event (OfEngine, OfNote, OfQuestion))
import Run.Fold qualified as Fold
import Run.State (Refusal (AnsweredOtherwise), RunState (..), pendingAt)
import Shared.List (lastMaybe)
import Shared.Stored.Id (RunId)
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply)

-- | A reply given to a question, who decided it, and the seq of its line.
data Decided = Decided
    { qid :: QId
    , reply :: Reply
    , decider :: Decider
    , line :: Natural
    }
    deriving stock (Eq, Show)

-- | The decision to go by on each question the log keeps one for: its newest.
newestDecided :: RunState -> NonEmpty Envelope -> Map QId Decided
newestDecided state logged =
    Map.fromList [(one.qid, one) | one <- decided state logged]

{- | Every decision the log keeps, oldest first: its answers, and the user's
words about a question logged beside its answer. Words an instruction retired
since are none, so a relay of them is news again. The state is the one the log
replays to.
-}
decided :: RunState -> NonEmpty Envelope -> [Decided]
decided state logged =
    sortOn
        (.line)
        ( foldMap answerIn (fst (Fold.unvoided (toList logged)))
            <> [ Decided about.question about.reply (UserSaid instruction.text) n
               | (n, instruction) <- Map.toList state.instructions
               , Just about <- [instruction.about]
               ]
        )

{- | Chief's own answer that the one in force replaced: the last voided one
with another reply. None while the question holds no answer.
-}
replacedBefore :: NonEmpty Envelope -> QId -> Maybe Decided
replacedBefore logged qid = do
    inForce <- find ((== qid) . (.qid)) (foldMap answerIn kept)
    lastMaybe
        [ old
        | old <- foldMap answerIn dropped
        , old.qid == qid
        , isChiefs old
        , old.reply /= inForce.reply
        ]
  where
    (kept, dropped) = Fold.unvoided (toList logged)

-- | The line that asked the question, as these lines hold it.
askingOf :: (Foldable t) => t Envelope -> QId -> Maybe Asking
askingOf logged qid =
    listToMaybe
        [ asking
        | OfQuestion (Asked asking _) <- map (.event) (toList logged)
        , asking.question.qid == qid
        ]

{- | The child of this run that asked the question, by the lines the run keeps:
a closed question is pending no more. None for a question of the run's own, as
one about a child's stop: that child never asked it.
-}
askerBelow :: RunId -> NonEmpty Envelope -> QId -> Maybe RunId
askerBelow run logged qid@(QId asker _) = do
    asking <- askingOf (fst (Fold.unvoided (toList logged))) qid
    case asking.from of
        ChildRun child | asker /= run -> Just child
        ChildRun _ -> Nothing
        Itself -> Nothing
        Subagent _ -> Nothing

answerIn :: Envelope -> [Decided]
answerIn envelope =
    [ Decided qid reply decider envelope.seq
    | OfQuestion (Answered qid reply _ decider) <- [envelope.event]
    ]

{- | What a relayed answer logs. Abstract, so its fallback cannot be
forgotten: 'logWith' is the one way to its events.
-}
data ToLog
    = -- | All of these or none. No event: the log says it already.
      Logs [Event]
    | -- | All of the first, or the second when the run refuses any of them.
      LogsElse [Event] Event
    | Refuses Refusal
    deriving stock (Eq, Show)

{- | Logs it by this commit, which writes all the events it is given or none.
On a refusal nothing was logged.
-}
logWith :: ([Event] -> Either Refusal a) -> ToLog -> Either Refusal a
logWith commit = \case
    Logs events -> commit events
    LogsElse events fallback -> either (const (commit [fallback])) Right (commit events)
    Refuses refusal -> Left refusal

{- | What to log for this reply to a question the run asked, by who decided
it. The state is the one the log replays to.

The first that fits the user's words:

* The question is open: they answer it.
* The newest decision is the user's through chief, this reply in these words:
  nothing to log, the same relay came twice.
* The answer is chief's own: they replace it even where it gave the same reply,
  so the answer is the user's. Where work built on it, they are logged beside.
* Anything else, as the user's own answer or no answer at all: they are logged
  beside, the same reply in other words too, so no words are lost.

Where they are the answer and the user has older words on the question, they are
logged as words too, to replace those: a void of the older ones would be refused
where work rests on them. They go before the answer, which is then the newest
decision. Any other answer is the fold's to judge, but chief's never closes a
question the user has words on.
-}
toLog :: RunState -> NonEmpty Envelope -> QId -> Reply -> Decider -> ToLog
toLog state logged qid reply decider = case decider of
    InAgentSession -> Logs [answer]
    ByProof _
        | open, Just word <- usersWord -> Refuses (AnsweredOtherwise qid word.reply)
        | otherwise -> Logs (forwardDue state qid <> [answer])
    UserSaid verbatim
        | open -> Logs (overOlder verbatim <> [answer])
        | Just newest <- lastMaybe decisions
        , newest.reply == reply
        , newest.decider == decider ->
            Logs []
        | Just chiefs <- find isChiefs decisions ->
            LogsElse
                ( OfEngine (Voided chiefs.line "the user answered it, through chief")
                    : overOlder verbatim <> [answer]
                )
                (said verbatim)
        | otherwise -> Logs [said verbatim]
  where
    open = isJust (pendingAt state qid)
    decisions = filter ((== qid) . (.qid)) (decided state logged)
    usersWord = lastMaybe (filter (not . isChiefs) decisions)
    answer = OfQuestion (Answered qid reply (deliver state.start.principal) decider)
    overOlder verbatim = [said verbatim | isJust saidBefore]
    said verbatim =
        OfNote
            ( Instructed
                (Instruction RuleInstruction verbatim (Just (About qid reply)))
                saidBefore
            )
    -- The words in force on this question: the new ones retire them.
    saidBefore =
        listToMaybe
            [ n
            | (n, instruction) <- Map.toDescList state.instructions
            , Just about <- [instruction.about]
            , about.question == qid
            ]

{- | What an answer to this question needs logged before it: a forward to whoever
is above, while it is in triage. The fold judges whether its run may send it up.
-}
forwardDue :: RunState -> QId -> [Event]
forwardDue state qid = case (.waits) <$> pendingAt state qid of
    Just ForTriage -> [OfQuestion (Forwarded qid (deliver state.start.principal))]
    Just ForAnswer -> []
    Just (ForLater _) -> []
    Nothing -> []

-- | Whether chief decided it on its own. Every other decision is the user's word.
isChiefs :: Decided -> Bool
isChiefs one = case one.decider of
    ByProof _ -> True
    UserSaid _ -> False
    InAgentSession -> False
