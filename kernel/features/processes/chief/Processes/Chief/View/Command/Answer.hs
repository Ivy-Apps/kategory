{- | The answers chief gives to the questions of other runs, read from the words
of @state answer@ and @state chief answer@.
-}
module Processes.Chief.View.Command.Answer (
    Relayed (..),
    AnswerMode (..),
    relayedAnswers,
    provenAnswer,
    provenUsage,
    relayUsage,
) where

import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Facts.Review.Api (pathFromTop)
import Processes.Chief.Logic.ProvenAnswer (
    Claim (..),
    ClaimedSource (..),
    Picked,
    parsePicked,
 )
import Processes.Chief.Logic.Waiting qualified as Waiting
import Run.Commands (relayForm, relayOtherForm)
import Shared.Arguments (parsedOr)
import Shared.Console (Exit (..), Failure (..))
import Shared.FixLine (commented)
import Shared.Stored.Quote (Quote (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.StepArtifact (parseNonBlank)
import Shared.Stored.Text (Verbatim, parseVerbatim, verbatimText)

-- | The answers chief writes into the runs that asked.
data Relayed
    = -- | The user's: their words, and the reply to each question named, whichever root run asked it.
      InTheirWords Verbatim (NonEmpty (Waiting.Typed, Reply))
    | -- | Chief's own, on proof: one question, and the option it picks.
      OnProof Claim Waiting.Typed Picked
    deriving stock (Eq, Show)

-- | What @state answer@'s words are: an option chosen, a reply none covers, or why it is parked.
data AnswerMode = AsChosen | AsOther | AsPark

-- | Answers in the user's words, each after its code or qid: the text, how it answers, @--by@ and @--said@.
relayedAnswers ::
    Text -> AnswerMode -> Maybe Text -> Maybe Text -> Either Failure Relayed
relayedAnswers whole mode by userWords = do
    answers <- case (mode, by) of
        (_, Just _) ->
            Left
                ( relayUsage
                    "--by"
                    "an answer through chief is the user's: --said gives its words"
                )
        (AsPark, Nothing) -> Left (relayUsage "--park" "only the run that asked parks its question")
        (AsChosen, Nothing) -> fmap (replying Chose) <$> first unsplit (Waiting.splitAnswers whole)
        (AsOther, Nothing) -> pure . replying Other <$> first unsplit (Waiting.wholeAnswer whole)
    verbatim <-
        maybe
            ( Left
                ( relayUsage
                    "no --said"
                    "an answer by code is relayed by chief, and carries the user's own words"
                )
            )
            Right
            (parseVerbatim =<< userWords)
    Right (InTheirWords verbatim answers)

-- | Chief's own answer: the text, how it answers, @--by@, @--said@, the line @--quote@ gives and its @--file@.
provenAnswer ::
    Text ->
    AnswerMode ->
    Maybe Text ->
    Maybe Text ->
    Text ->
    Maybe Text ->
    Either Failure Relayed
provenAnswer whole mode by userWords line file = do
    case (mode, by, userWords) of
        (AsChosen, Nothing, Nothing) -> Right ()
        (AsOther, _, _) -> no "--other" "proof backs one of the question's options"
        (AsPark, _, _) -> no "--park" "only the run that asked parks its question"
        (AsChosen, Just _, _) -> no "--by" "an answer on proof is chief's own"
        (AsChosen, Nothing, Just _) -> no "--said" "an answer is the user's words or chief's proof, never both"
    first unsplit (Waiting.splitAnswers whole) >>= \case
        answer :| [] ->
            OnProof
                <$> ( Claim
                        <$> quote
                        <*> maybe (Right UsersOwnLine) fromFile file
                    )
                <*> pure answer.to
                <*> parsedOr
                    ("answer " <> verbatimText answer.words)
                    "an answer on proof is an option's label, on one line"
                    (parsePicked (verbatimText answer.words))
        _ :| _ : _ -> no "several answers" "a proof answers one question"
  where
    no :: Text -> Text -> Either Failure a
    no what why = Left (provenUsage what why)
    quote =
        maybe
            (no "--quote" "it is one line of text, not blank")
            (Right . Quote)
            (parseNonBlank line)
    fromFile raw =
        maybe
            ( no
                ("--file " <> raw)
                "it is a path from the repo's top, neither absolute nor with .. in it"
            )
            (Right . FileOnMain)
            (pathFromTop raw)

-- | An answer on proof refused, its form the fix.
provenUsage :: Text -> Text -> Failure
provenUsage what why = Failure BadInput what why (pure provenForm)

replying :: (Text -> Reply) -> Waiting.TypedAnswer -> (Waiting.Typed, Reply)
replying reply answer = (answer.to, reply (verbatimText answer.words))

unsplit :: Waiting.SplitFault -> Failure
unsplit = \case
    Waiting.NoQuestion word ->
        relayUsage
            ("answer " <> word)
            "it starts with no question's code, such as K52, or full qid"
    Waiting.NoAnswer before to ->
        Failure
            BadInput
            ("question " <> Waiting.typedText to)
            "it has no answer after it"
            ( relayForm "<qid>"
                :| [relayOtherForm (Waiting.typedText one) | Just one <- [before]]
            )

-- | An answer to another run refused, its form the fix.
relayUsage :: Text -> Text -> Failure
relayUsage what why = Failure BadInput what why (pure (relayForm "<qid>"))

-- | Chief's own answer, on proof, as a fix line shows it.
provenForm :: Text
provenForm =
    "state answer \"<qid> <option>\" --quote \"<line>\""
        `commented` "with --file <path> when the line is in a file of the asking run's repo"
