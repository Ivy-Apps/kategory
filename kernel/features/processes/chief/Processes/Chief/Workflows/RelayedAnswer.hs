{- | The answers chief writes into other runs, before and after they are written:
which root run each goes to, which child asked it there, and what chief is told
of it. What a run logs for one is "Processes.Chief.Logic.RelayedAnswer"'s.
-}
module Processes.Chief.Workflows.RelayedAnswer (
    Relay (..),
    Reach (..),
    reachOf,
    resolve,
    takesUsers,
    recordedLine,
    notRecorded,

    -- * On the way down
    heldBelow,
    unwrittenBelow,
    refusedBelow,
) where

import App.Command (
    Exit (BadInput),
    Failure (..),
    questionInRun,
    relayForm,
    relayOtherForm,
 )
import App.Show (quoted)
import Control.Applicative ((<|>))
import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.Char (isAlphaNum)
import Data.Either (isRight)
import Data.Foldable (for_, toList)
import Data.List (find, tails)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Child (Stop (..), StopCause (..))
import Engine.Run.Stored.Event (EngineEvent (Voided), Start (..))
import Facts.Questions.Api (QuestionEvent (Answered))
import Facts.Questions.Data.Derived.Pending (Pending (..), Waits (..))
import Facts.Questions.Data.Stored.Asking (Asking (..))
import Facts.Questions.Data.Stored.Decider (Decider (..))
import Facts.Questions.Data.Stored.Question (
    Above (TheUser),
    Question (..),
    deliver,
    replyWords,
 )
import Processes.Chief.Logic.Lineage (Lineage (..), Member (..), everyRun)
import Processes.Chief.Logic.RelayedAnswer (askingOf)
import Processes.Chief.Logic.Waiting (Askable (..), Root (..), Typed (..))
import Processes.Chief.Logic.Waiting qualified as Waiting
import Run.Commands (
    Slot (AnswerSlot, WhySlot),
    commented,
    reopenInit,
    reviveForm,
    slot,
    slotName,
 )
import Run.Event (Envelope (..), Event (OfEngine, OfQuestion))
import Run.Fold qualified as Fold
import Run.Lifecycle (Standing (..))
import Run.State (RunState (..), pendingAt)
import Run.State qualified as State
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.QId (QId (..), qidText)
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.Text (oneLineText)

-- | An answer and the question it is to, in the root run whose log holds it.
data Relay = Relay {root :: RunId, question :: Question, reply :: Reply}
    deriving stock (Eq, Show)

-- | Which questions of a run an answer may be to.
data Reach
    = -- | Those its agent sent up to the user.
      SentUp
    | -- | One its agent has yet to rule on too: whether the proof takes it is "Processes.Chief.Logic.ProvenAnswer"'s to judge.
      InTriageToo

reachOf :: Decider -> Reach
reachOf = \case
    ByProof _ -> InTriageToo
    UserSaid _ -> SentUp
    InAgentSession -> SentUp

{- | Where each answer goes, or why one of them goes nowhere: then none is
written. Each question takes one answer. A run this kernel cannot read is as
none: its questions are not seen, so it never blocks a code.
-}
resolve ::
    Reach ->
    [Member] ->
    NonEmpty (Typed, Reply) ->
    Either Failure (NonEmpty Relay)
resolve reach members answers = do
    relays <- traverse relayOf (NonEmpty.zip typedBefore answers)
    for_ (doubled (map (.question.qid) (toList relays))) $ \qid ->
        Left
            ( refused
                (qidText qid)
                "it is answered twice here"
                (pure (relayForm (qidText qid)))
            )
    pure relays
  where
    -- The question of the answer typed before each, whose words this one may be.
    typedBefore = Nothing NonEmpty.<| fmap (Just . fst) answers
    asked = concat [Waiting.askable root | Read root <- members]
    relayOf (before, (to, reply)) = do
        relay <- first (orPartOf before) $ case to of
            TypedCode code -> byCode asked code reply
            TypedQId qid -> byQId reach members qid reply
        relay <$ holdsNoOther asked relay
    orPartOf before failure =
        failure
            { fixes =
                NonEmpty.appendList
                    failure.fixes
                    [relayOtherForm (Waiting.typedText to) | Just to <- [before]]
            }

-- | The one of these questions with this code.
byCode :: [Askable] -> Waiting.Code -> Reply -> Either Failure Relay
byCode asked code reply = case Waiting.named code asked of
    [one] -> Right (Relay one.root.run one.question reply)
    [] ->
        Left
            ( refused
                (Waiting.codeText code)
                "no question open or answered through chief has this code"
                ( "chief open"
                    :| [ relayForm "<qid>"
                            `commented` "a question closed otherwise, as by a ruling, takes its full qid"
                       ]
                )
            )
    one : others ->
        Left
            ( refused
                (Waiting.codeText code)
                ( "several questions share this code: "
                    <> Text.intercalate ", " (map inRun (one : others))
                )
                ( fmap
                    (\each -> relayForm (qidText each.question.qid) `commented` inRun each)
                    (one :| others)
                )
            )
  where
    inRun one = questionInRun one.question.qid one.root.run

-- | Refuses an answer that names one of these questions: @K52 A and N7 3@ must not give the first both answers.
holdsNoOther :: [Askable] -> Relay -> Either Failure ()
holdsNoOther asked relay = case relay.reply of
    Other _ -> Right ()
    Chose words' -> for_ (listToMaybe (mapMaybe named (pieces words'))) $ \word ->
        Left
            ( refused
                (qidText relay.question.qid)
                ("its answer names another question, " <> word)
                ( ( relayForm ("<code> " <> slotName AnswerSlot <> ", <code>")
                        `commented` "a comma before each code"
                  )
                    :| [relayOtherForm (qidText relay.question.qid)]
                )
            )
  where
    named word =
        Waiting.typedQuestion word >>= \case
            TypedCode code -> word <$ listToMaybe (Waiting.named code asked)
            TypedQId qid -> word <$ find ((== qid) . (.question.qid)) asked
    pieces =
        map (Text.dropAround (not . isAlphaNum))
            . Text.split (\c -> not (isAlphaNum c || c == ':'))

{- | The root the question goes to. The one its asker runs under comes first,
when it takes the user's answer: another root may hold the question only
because an agent it spawned named it in a hand-back. Else the root whose log
holds the question, a child's once it was handed up there: that one takes none
in triage, as it may be no run of the asker's.
-}
byQId :: Reach -> [Member] -> QId -> Reply -> Either Failure Relay
byQId reach members qid reply = case find (isRight . taken) askers <|> find holds roots <|> listToMaybe askers of
    -- Refused by the asker's own root, its last choice, as its log never held it.
    Just root -> Relay (runOf root) <$> taken root <*> pure reply
    Nothing ->
        Left
            ( refused
                (qidText qid)
                "no run this kernel reads holds it"
                (pure "chief open")
            )
  where
    QId asker _ = qid
    roots = [root | Read root <- members]
    runOf lineage = lineage.state.run
    askers = filter asksThere roots
    asksThere = any ((== asker) . runOf) . everyRun
    holds root = isJust (askedIn root.logged qid)
    taken root =
        takesUsers (if asksThere root then reach else SentUp) root.state root.logged qid

{- | The question, when an answer of this reach may be to it in this root run:
the run's questions go to the user, its log holds this one, and its agent sent
it up, unless the reach is wider.
-}
takesUsers ::
    Reach -> RunState -> NonEmpty Envelope -> QId -> Either Failure Question
takesUsers reach state logged qid = do
    unless (deliver state.start.principal == TheUser) $
        no "the questions of its run go to whoever started it, not to the user"
    question <-
        maybe
            (no "its log never held it: it was not handed up to the user")
            (Right . (.question))
            (askedIn logged qid)
    case (.waits) <$> pendingAt state qid of
        Just ForTriage -> case reach of
            SentUp -> no "its agent has yet to rule on it or forward it to the user"
            InTriageToo -> Right question
        Just ForAnswer -> Right question
        Just (ForLater _) -> Right question
        Nothing -> Right question
  where
    no :: Text -> Either Failure a
    no why =
        Left
            ( refused
                (qidText qid)
                ("run " <> runIdText state.run <> ": " <> why)
                (pure ("chief open" `commented` "the questions the user may answer"))
            )

askedIn :: NonEmpty Envelope -> QId -> Maybe Asking
askedIn = askingOf . fst . Fold.unvoided . toList

-- | What chief is told of an answer, by the events it added to the run and the state after them.
recordedLine :: Relay -> RunState -> [Event] -> Text
recordedLine relay after events = did <> toQuestion <> aside <> "\n"
  where
    (did, aside)
        | null events = ("recorded already: ", "")
        | not (null [() | OfQuestion Answered {} <- events]) =
            ( "answered: "
            , -- Only chief's own answer is ever voided for the user's.
              if null [() | OfEngine Voided {} <- events]
                then ""
                else ", replacing chief's own answer"
            )
        | otherwise =
            ( "told the agent: "
            , case State.heldAnswer after relay.question.qid of
                Just reply -> ", beside the answer " <> quoted (replyWords reply) <> ", which stands"
                Nothing -> ", as the question is closed"
            )
    toQuestion =
        qidText relay.question.qid
            <> " "
            <> quoted (oneLineText relay.question.text)
            <> " -> "
            <> quoted (replyWords relay.reply)
            <> " in run "
            <> runIdText relay.root

{- | The failure of one answer among several: it names its question, and says
the answer is lost unless given again.
-}
notRecorded :: Relay -> Maybe RunState -> Failure -> Failure
notRecorded relay run failure =
    failure
        { what = "the answer to " <> qidText relay.question.qid <> " is NOT recorded"
        , why = failure.what <> ": " <> failure.why
        , fixes = case State.standingOf <$> run of
            Just (RunStopped stop) -> case stop.reason of
                Gave _ ->
                    pure
                        ( reopenInit relay.root (slot WhySlot)
                            `commented` "in its agent's own session, run alone; then run the same state answer again"
                        )
                ClosedByChief ->
                    pure
                        ( reviveForm (runIdText relay.root) Nothing
                            `commented` "it opens the run again; then run the same state answer again"
                        )
            Just RunActive -> failure.fixes
            Just RunFinished -> failure.fixes
            Nothing -> failure.fixes
        }

-- | A child whose log never held the question takes no answer to it.
heldBelow :: NonEmpty Envelope -> QId -> Either Text ()
heldBelow logged qid =
    maybe
        (Left "it never held the question")
        (const (Right ()))
        (askedIn logged qid)

{- | A child whose log could not be written. The same command again is the fix,
even for one with other answers: it adds only what is missing.
-}
unwrittenBelow :: RunId -> Failure -> Text
unwrittenBelow child failure =
    below child (failure.what <> " - " <> failure.why)
        <> "fix: once that is mended, run the same state answer again\n"

{- | A child whose run refused the answer. No command is named: the same
one is refused again, and a plain answer by chief is too.
-}
refusedBelow :: QId -> RunState -> Text -> Text
refusedBelow qid state why =
    below
        state.run
        ( why
            <> "; its log holds "
            <> maybe
                "no answer to it"
                (("the answer " <>) . quoted . replyWords)
                (State.heldAnswer state qid)
        )

below :: RunId -> Text -> Text
below child why =
    "child "
        <> runIdText child
        <> ": the answer is NOT recorded there: "
        <> why
        <> "\n"

refused :: Text -> Text -> NonEmpty Text -> Failure
refused question = Failure BadInput ("question " <> question)

-- | The first item that comes again later.
doubled :: (Eq a) => [a] -> Maybe a
doubled items = listToMaybe [one | one : later <- tails items, one `elem` later]
