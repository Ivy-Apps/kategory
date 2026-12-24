{- | The answers chief relays from the user, before and after they are written:
which root run each goes to, which child asked it there, and what chief is told
of it. What a run logs for one is "State.Protocol.RelayedAnswer"'s.
-}
module State.Cli.RelayedAnswer (
    Relay (..),
    resolve,
    takesUsers,
    recordedLine,
    notRecorded,

    -- * On the way down
    askerBelow,
    heldBelow,
    unwrittenBelow,
    refusedBelow,
) where

import Control.Monad (unless)
import Data.Char (isAlphaNum)
import Data.Foldable (fold, for_, toList)
import Data.List (find, genericLength)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import State.Cli.Command (
    Exit (BadInput),
    Failure (..),
    mayAskIt,
    questionInRun,
    relayForm,
    relayOtherForm,
    reopenInit,
 )
import State.Cli.View (quoted)
import State.Protocol.Lineage (Lineage (..), Member (..), everyRun)
import State.Protocol.Record (
    Slot (AnswerSlot, WhySlot),
    commented,
    slot,
    slotName,
 )
import State.Protocol.RelayedAnswer (askingOf)
import State.Protocol.Waiting (Askable (..), Root (..), Typed (..))
import State.Protocol.Waiting qualified as Waiting
import State.Run.Ask (
    Above (TheUser),
    QId (..),
    Question (..),
    Reply (..),
    deliver,
    oneLineText,
    qidText,
    replyWords,
 )
import State.Run.Event (
    Asker (..),
    Asking (..),
    Envelope (..),
    Event (Answered, Voided),
    RunId,
    Start (..),
    runIdText,
 )
import State.Run.Fold (Pending (..), RunState (..), Waits (..), pendingAt)
import State.Run.Fold qualified as Fold
import State.Run.Lifecycle (Standing (..))

-- | An answer and the question it is to, in the root run whose log holds it.
data Relay = Relay {root :: RunId, question :: Question, reply :: Reply}
    deriving stock (Eq, Show)

{- | Where each answer goes, or why one of them goes nowhere: then none is
written. Each question takes one answer.
-}
resolve ::
    [Member] -> NonEmpty (Typed, Reply) -> Either Failure (NonEmpty Relay)
resolve members answers = do
    relays <- traverse relayOf (NonEmpty.zip befores answers)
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
    befores = Nothing NonEmpty.<| fmap (Just . fst) answers
    asked = concat [Waiting.askable root | Read root <- members]
    relayOf (before, (to, reply)) = do
        relay <- case to of
            TypedCode code -> byCode before code reply
            TypedQId qid -> byQId members qid reply
        relay <$ holdsNoOther relay reply
    byCode before code reply = case (Waiting.named code asked, mayAskToo) of
        ([one], Nothing) -> Right (Relay one.root.run one.question reply)
        ([], unread) ->
            Left
                ( refused
                    (Waiting.codeText code)
                    ("no question open or answered through chief has this code" <> fold unread)
                    ( "state report waiting"
                        :| ( relayForm "<qid>"
                                `commented` "a question closed otherwise, as by a ruling, takes its full qid"
                           )
                        : [inTheAnswer (Waiting.typedText to) | Just to <- [before]]
                    )
                )
        (one : others, unread) ->
            Left
                ( refused
                    (Waiting.codeText code)
                    ( case others of
                        [] -> "it may not be the only one with this code" <> fold unread
                        _ : _ ->
                            "several questions share this code: "
                                <> Text.intercalate ", " (map inRun (one : others))
                    )
                    ( fmap
                        (\each -> relayForm (qidText each.question.qid) `commented` inRun each)
                        (one :| others)
                    )
                )
    mayAskToo =
        (\unread -> ": " <> unread <> " too")
            <$> mayAskIt (genericLength (Waiting.unreadRuns members))
    inRun one = questionInRun one.question.qid one.root.run
    -- @K52 A and N7 3@ must not give the first question both answers.
    holdsNoOther relay = \case
        Other _ -> Right ()
        Chose words' -> for_ (listToMaybe (mapMaybe named (pieces words'))) $ \word ->
            Left
                ( refused
                    (qidText relay.question.qid)
                    ("its answer names another question, " <> word)
                    ( ( relayForm ("<code> " <> slotName AnswerSlot <> ", <code>")
                            `commented` "a comma before each code"
                      )
                        :| [inTheAnswer (qidText relay.question.qid)]
                    )
                )
    inTheAnswer question =
        relayOtherForm question `commented` "when the name is part of the answer"
    named word =
        Waiting.typedQuestion word >>= \case
            TypedCode code -> word <$ listToMaybe (Waiting.named code asked)
            TypedQId qid -> word <$ find ((== qid) . (.question.qid)) asked
    pieces =
        map (Text.dropAround (not . isAlphaNum))
            . Text.split (\c -> not (isAlphaNum c || c == ':'))

-- | The root whose log holds the question, a child's once it was handed up there.
byQId :: [Member] -> QId -> Reply -> Either Failure Relay
byQId members qid reply = case (find holds roots, find (any ((== asker) . runOf) . everyRun) roots) of
    (Just root, _) -> relayIn root
    -- Refused there, as its log never held it.
    (Nothing, Just root) -> relayIn root
    (Nothing, Nothing) ->
        Left
            ( refused
                (qidText qid)
                "no run this kernel reads holds it"
                (pure "state report waiting")
            )
  where
    QId asker _ = qid
    roots = [root | Read root <- members]
    runOf lineage = lineage.state.run
    holds root = isJust (askedIn root.logged qid)
    relayIn root = Relay (runOf root) <$> takesUsers root.state root.logged qid <*> pure reply

{- | The question, when the user may answer it in this root run: the run's
questions go to the user, its log holds this one, and its agent sent it up.
-}
takesUsers :: RunState -> NonEmpty Envelope -> QId -> Either Failure Question
takesUsers state logged qid = do
    unless (deliver state.start.principal == TheUser) $
        no "the questions of its run go to whoever started it, not to the user"
    question <-
        maybe
            (no "its log never held it: it was not handed up to the user")
            (Right . (.question))
            (askedIn logged qid)
    case (.waits) <$> pendingAt state qid of
        Just ForTriage -> no "its agent has yet to rule on it or forward it to the user"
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
                (pure ("state report waiting" `commented` "the questions the user may answer"))
            )

askedIn :: NonEmpty Envelope -> QId -> Maybe Asking
askedIn = askingOf . fst . Fold.unvoided . toList

-- | What chief is told of an answer, by the events it added to the run.
recordedLine :: Relay -> RunState -> [Event] -> Text
recordedLine relay after events = did <> toQuestion <> aside <> "\n"
  where
    (did, aside)
        | null events = ("recorded already: ", "")
        | not (null [() | Answered {} <- events]) =
            ( "answered: "
            , if null [() | Voided {} <- events] then "" else ", replacing chief's own answer"
            )
        | otherwise =
            ( "told the agent: "
            , case Fold.heldAnswer after relay.question.qid of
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
the user's words are lost unless relayed again.
-}
notRecorded :: Relay -> Maybe RunState -> Failure -> Failure
notRecorded relay run failure =
    failure
        { what = "the answer to " <> qidText relay.question.qid <> " is NOT recorded"
        , why = failure.what <> ": " <> failure.why
        , fixes = case Fold.standingOf <$> run of
            Just (RunStopped _) ->
                pure
                    ( reopenInit relay.root (slot WhySlot)
                        `commented` "in its agent's own session, run alone; then relay the words again"
                    )
            Just RunActive -> failure.fixes
            Just RunFinished -> failure.fixes
            Nothing -> failure.fixes
        }

{- | The child of this run that asked the question, by the lines the run keeps:
a closed question is pending no more. None for a question of the run's own, as
one about a child's stop: that child never asked it.
-}
askerBelow :: RunId -> NonEmpty Envelope -> QId -> Maybe RunId
askerBelow run logged qid@(QId asker _) = do
    asking <- askedIn logged qid
    case asking.from of
        ChildRun child | asker /= run -> Just child
        ChildRun _ -> Nothing
        Itself -> Nothing
        Subagent _ -> Nothing

-- | A child whose log never held the question takes no words on it.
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
        <> "fix: once that is mended, run the same state answer again, with the same --said\n"

{- | A child whose run refused the user's words. No command is named: the same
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
                (Fold.heldAnswer state qid)
        )

below :: RunId -> Text -> Text
below child why =
    "child "
        <> runIdText child
        <> ": the user's answer is NOT recorded there: "
        <> why
        <> "\n"

refused :: Text -> Text -> NonEmpty Text -> Failure
refused question = Failure BadInput ("question " <> question)

doubled :: (Eq a) => [a] -> Maybe a
doubled = \case
    [] -> Nothing
    one : rest | one `elem` rest -> Just one
    _ : rest -> doubled rest
