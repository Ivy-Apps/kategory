{- | An answer chief relays into the run that asked: what stands for a question,
what to log, and what was replaced. The user wins: words the user gave through
chief replace chief's own answer, and nothing replaces the user's.
-}
module State.Protocol.RelayedAnswer (
    -- * What stands
    Decided (..),
    newestDecided,
    replacedBefore,
    askingOf,

    -- * What to log
    ToLog,
    toLog,
    logWith,
) where

import Data.Foldable (toList)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Set qualified as Set
import Numeric.Natural (Natural)
import State.Run.Ask (QId, Question (..), Reply, deliver)
import State.Run.Event (
    About (..),
    Asking (..),
    Decider (..),
    Envelope (..),
    Event (Answered, Asked, Instructed, Voided),
    Instruction (..),
    InstructionKind (RuleInstruction),
    Start (..),
 )
import State.Run.Fold (Refusal (AnsweredOtherwise), RunState (..), pendingAt)
import State.Run.Fold qualified as Fold

-- | A reply given to a question, who decided it, and the seq of its line.
data Decided = Decided
    { qid :: QId
    , reply :: Reply
    , decider :: Decider
    , line :: Natural
    }
    deriving stock (Eq, Show)

-- | The decision to go by on each question the log keeps one for: its newest.
newestDecided :: NonEmpty Envelope -> Map QId Decided
newestDecided logged = Map.fromList [(one.qid, one) | one <- decided logged]

{- | Every decision the log keeps, oldest first: its answers, and the user's
words about a question logged beside its answer. Words an instruction retired
since are none, so a relay of them is news again.
-}
decided :: NonEmpty Envelope -> [Decided]
decided logged = concatMap decisions kept
  where
    kept = fst (Fold.unvoided (toList logged))
    retired =
        Set.fromList [n | envelope <- kept, Instructed _ (Just n) <- [envelope.event]]
    decisions envelope =
        answerIn envelope
            <> [ Decided about.question about.reply (UserSaid text) envelope.seq
               | Set.notMember envelope.seq retired
               , Instructed (Instruction _ text (Just about)) _ <- [envelope.event]
               ]

{- | Chief's own answer that the one in force replaced: the last voided one
with another reply. None while the question holds no answer.
-}
replacedBefore :: NonEmpty Envelope -> QId -> Maybe Decided
replacedBefore logged qid = do
    inForce <- find ((== qid) . (.qid)) (concatMap answerIn kept)
    lastOf
        [ old
        | old <- concatMap answerIn dropped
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
        | Asked asking _ <- map (.event) (toList logged)
        , asking.question.qid == qid
        ]

answerIn :: Envelope -> [Decided]
answerIn envelope =
    [ Decided qid reply decider envelope.seq
    | Answered qid reply _ decider <- [envelope.event]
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

The user's words answer an open question, and replace chief's own answer even
where it gave the same reply, so the answer is the user's. Where they cannot,
as work built on the old answer or the answer in force is the user's own, they
are logged beside it. Any other answer is the fold's to judge, but chief's
never closes a question the user has words on.
-}
toLog :: RunState -> NonEmpty Envelope -> QId -> Reply -> Decider -> ToLog
toLog state logged qid reply decider = case decider of
    InAgentSession -> Logs [answer]
    ByProof _
        | open, Just word <- usersWord -> Refuses (AnsweredOtherwise qid word.reply)
        | otherwise -> Logs [answer]
    UserSaid verbatim
        | open -> Logs [answer]
        | Just newest <- lastOf decisions
        , not (isChiefs newest)
        , newest.reply == reply ->
            Logs []
        | Just chiefs <- find isChiefs decisions ->
            LogsElse
                [Voided chiefs.line "the user answered it, through chief", answer]
                (said verbatim)
        | otherwise -> Logs [said verbatim]
  where
    open = isJust (pendingAt state qid)
    decisions = filter ((== qid) . (.qid)) (decided logged)
    usersWord = lastOf (filter (not . isChiefs) decisions)
    answer = Answered qid reply (deliver state.start.principal) decider
    said verbatim =
        Instructed
            (Instruction RuleInstruction verbatim (Just (About qid reply)))
            saidBefore
    -- The words in force on this question: the new ones retire them.
    saidBefore =
        listToMaybe
            [ n
            | (n, instruction) <- Map.toDescList state.instructions
            , Just about <- [instruction.about]
            , about.question == qid
            ]

-- | Whether chief decided it on its own. Every other decision is the user's word.
isChiefs :: Decided -> Bool
isChiefs one = case one.decider of
    ByProof _ -> True
    UserSaid _ -> False
    InAgentSession -> False

lastOf :: [a] -> Maybe a
lastOf = listToMaybe . reverse
