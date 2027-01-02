{- | The commands that ask a question, rule on one, send it up and list those
that wait: their arguments and their help. App runs what it reads.
-}
module Facts.Questions.View.Command (
    Asked (..),
    askInfo,
    Ruled (..),
    ruleInfo,
    Raise (..),
    Raised (..),
    forwardInfo,
    pendingInfo,
) where

import Control.Applicative (many, optional)
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Rung (Rung (Lead))
import Engine.Run.Stored.Weight (Weight (..))
import Facts.Questions.Data.Derived.Routing (
    Cond (PlanSettles),
    Route (..),
    Rule (AnswersIf),
 )
import Facts.Questions.Data.Stored.Asking (Asker (..))
import Facts.Questions.Data.Stored.Question (
    Basis (..),
    Kind (..),
    Proposal (..),
    kindName,
 )
import Facts.Questions.Logic.Authority (authority)
import Facts.Questions.View.Lines (basisSlots)
import Options.Applicative (ParserInfo)
import Options.Applicative qualified as Optparse
import Shared.Arguments (
    labelsOption,
    oneLine,
    parsedOr,
    sentence,
    textArgument,
    textOption,
    usage,
 )
import Shared.Console (Exit (BadInput), Failure (..), refused)
import Shared.FixLine (Slot (..), slot, slotName)
import Shared.Stored.Fuel (choices, parseByNameAnyCase)
import Shared.Stored.Id (parseEventId)
import Shared.Stored.RunLabel (RunLabel)
import Shared.Stored.Text (OneLine)

-- | A question, under these labels.
data Asked
    = -- | The run's own, sent as its row says or to the user at once.
      OwnQuestion Kind Route OneLine (Set RunLabel)
    | -- | One put to the run, for its triage: a worker's, a child run's or its own.
      PutQuestion Kind Asker OneLine (Set RunLabel)

-- | @state ask@, the @--from@ it takes read by this parser.
askInfo :: (Text -> Either Failure Asker) -> ParserInfo (Either Failure Asked)
askInfo asker =
    Optparse.info
        ( askOf asker
            <$> textOption "kind" (choices kindName) "the question's kind"
            <*> optional
                (textOption "from" "<role|run>" "the worker or child run that asked it")
            <*> optional
                ( textOption
                    "to"
                    "user|self"
                    ( "the run's own question: user sends it up at once, asked of the user or handed back by a child; self keeps a "
                        <> Text.unpack keptKinds
                        <> " one here, to rule on"
                    )
                )
            <*> labelsOption
            <*> sentence "<question>"
        )
        ( Optparse.progDesc "Ask a question: the run's, a worker's or a child's"
            <> Optparse.forwardOptions
        )

askOf ::
    (Text -> Either Failure Asker) ->
    Text ->
    Maybe Text ->
    Maybe Text ->
    Either Failure (Set RunLabel) ->
    Text ->
    Either Failure Asked
askOf asker kind from to labels question = case (from, to) of
    (Nothing, Nothing) -> own ByRow
    (Nothing, Just "user") -> own ToUser
    (Nothing, Just "self") -> put (keptHere =<< kindOf kind) (Right Itself)
    (Nothing, Just other) -> Left (usage ("--to " <> other) "--to is one of user|self")
    (Just _, Just _) ->
        Left
            ( usage
                "--to with --from"
                "--to places only the run's own question; a worker's or a child's is triaged here"
            )
    (Just raw, Nothing) -> put (kindOf kind) (asker raw)
  where
    put kept asking =
        PutQuestion <$> kept <*> asking <*> oneLine question <*> labels
    own route =
        OwnQuestion <$> kindOf kind <*> pure route <*> oneLine question <*> labels

-- | A kind whose question the run may keep to rule on.
keptHere :: Kind -> Either Failure Kind
keptHere kind
    | planSettles kind = Right kind
    | otherwise =
        Left $
            refused
                ("--to self on a " <> kindName kind <> " question")
                ( "only a "
                    <> keptKinds
                    <> " question stays with the run: ask this one without --to self"
                )
                ("state ask --kind " <> kindName kind <> " " <> slot QuestionSlot)

-- | The kinds 'keptHere' takes, as a reader sees them.
keptKinds :: Text
keptKinds =
    Text.intercalate " or " . map kindName . filter planSettles $
        [minBound .. maxBound]

-- | A lead's plan can settle a question of this kind.
planSettles :: Kind -> Bool
planSettles kind = authority Lead kind == AnswersIf PlanSettles

-- | A kind in any case: the hand-back's @NEEDS_DECISION <Kind>@ alone is spelled exactly.
kindOf :: Text -> Either Failure Kind
kindOf raw =
    parsedOr
        ("no kind " <> raw)
        ("one of " <> choices kindName)
        (parseByNameAnyCase kindName raw)

-- | A ruling on a question, by its id as typed, raised first if asked.
data Ruled = Ruled Text Raise Proposal

ruleInfo :: ParserInfo (Either Failure Ruled)
ruleInfo =
    Optparse.info
        ( ( \qid strays answer why cost basis weight raise ->
                Ruled
                    <$> oneWordEach qid strays
                    <*> raising raise
                    <*> ( Proposal
                            <$> oneLine answer
                            <*> oneLine why
                            <*> oneLine cost
                            <*> traverse basisOf basis
                            <*> pure weight
                        )
          )
            <$> textArgument "<qid>"
            -- The words past an option's one: an unquoted answer, why or cost, refused below.
            <*> many (Optparse.strArgument @Text (Optparse.metavar "" <> Optparse.internal))
            <*> textOption "answer" (slotName AnswerSlot) "the answer"
            <*> textOption "why" (slotName WhySlot) "why it is the answer"
            <*> textOption "cost" (slotName CostSlot) "what the answer costs"
            <*> optional
                ( textOption
                    "basis"
                    basisSlots
                    "the event that answered or settles it, or, for Security, why it is obvious"
                )
            <*> Optparse.flag
                Routine
                Important
                ( Optparse.long "important"
                    <> Optparse.help "listed first, bold in the PR body"
                )
            <*> optional raiseOption
        )
        (Optparse.progDesc "Rule on a question: the answer, why and its cost")

oneWordEach :: Text -> [Text] -> Either Failure Text
oneWordEach qid = \case
    [] -> Right qid
    _ : _ ->
        Left
            ( Failure
                BadInput
                "--answer, --why and --cost"
                "each takes one word: quote a longer one"
                (pure ("state rule " <> qid <> " --answer \"<a>\" --why \"<w>\" --cost \"<c>\""))
            )

basisOf :: Text -> Either Failure Basis
basisOf raw = case Text.stripPrefix "obvious:" raw of
    Just why -> Obvious <$> oneLine (Text.strip why)
    Nothing ->
        AnsweredBy
            <$> parsedOr
                ("--basis " <> raw)
                "an event id such as r7f2:12, or obvious:<why>"
                (parseEventId raw)

-- | A question kept at its kind, or raised to 'Security' first.
data Raise = AsAsked | ToSecurity
    deriving stock (Eq, Show)

raiseOption :: Optparse.Parser Text
raiseOption = textOption "raise" "security" "raise the question to a Security one first"

raising :: Maybe Text -> Either Failure Raise
raising = \case
    Nothing -> Right AsAsked
    Just "security" -> Right ToSecurity
    Just other -> Left (usage ("--raise " <> other) "a question is only raised to security")

-- | A question sent up, by its id as typed, raised first if asked.
data Raised = Raised Text Raise

forwardInfo :: ParserInfo (Either Failure Raised)
forwardInfo =
    Optparse.info
        ( (\qid raise -> Raised qid <$> raising raise)
            <$> textArgument "<qid>"
            <*> optional raiseOption
        )
        (Optparse.progDesc "Forward a question up, to the parent run or the user")

pendingInfo :: ParserInfo (Either Failure ())
pendingInfo =
    Optparse.info
        (pure (Right ()))
        (Optparse.progDesc "List the questions awaiting an answer")
