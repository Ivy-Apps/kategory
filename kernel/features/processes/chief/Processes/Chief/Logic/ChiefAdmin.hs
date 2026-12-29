{- | The start of chief's one admin session (@state chief admin@), its pure
core: whether a line of the user asks for it, the prompt it starts with and the
one JSON object the launcher acts on. The launcher checks the folder and that
none is open, and starts it.
-}
module Processes.Chief.Logic.ChiefAdmin (
    Ask (..),
    Opening,
    parseOpening,
    deploySentence,
    Start (..),
    startJson,
    Refusal (..),
    admitted,
) where

import Control.Monad (guard, unless)
import Data.Aeson (Value, object, (.=))
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Notes.Api (Instruction (..), InstructionKind (..))
import Facts.Roadmap.Api (
    ItemId,
    Roadmap,
    Standing (Deploying),
    parseItemId,
    standing,
 )
import Numeric.Natural (Natural)
import Processes.Chief.Logic.ChiefStart (
    Prompt,
    PromptTooLong,
    bounded,
    promptText,
    usersWords,
 )
import Shared.Stored.Id (
    EventRef (..),
    RunId,
    SessionId,
    eventRefText,
    sessionText,
 )
import Shared.Stored.Text (Verbatim, parseVerbatim, verbatimText)

-- | What chief asks for: the seq of the user's line in its run, and the words the session starts with.
data Ask = Ask {order :: Natural, opening :: Opening}
    deriving stock (Eq, Show)

-- | The first words of the session, chief's own. Built by 'parseOpening' alone.
newtype Opening = Opening Verbatim
    deriving stock (Eq, Show)

-- | None for blank words, or for a leading @-@: the agent's program would read a flag.
parseOpening :: Text -> Maybe Opening
parseOpening raw = do
    guard (not ("-" `Text.isPrefixOf` raw))
    Opening <$> parseVerbatim raw

-- | A session the launcher may start.
data Start = Start
    { session :: SessionId
    , order :: EventRef
    -- ^ The user's line that asks for it.
    , prompt :: Prompt
    }
    deriving stock (Eq, Show)

-- | The start as the launcher reads it, every key always there.
startJson :: Start -> Value
startJson start =
    object
        [ "session" .= sessionText start.session
        , "order" .= eventRefText start.order
        , "prompt" .= promptText start.prompt
        ]

data Refusal
    = -- | No instruction in force has this seq.
      NotInForce EventRef
    | -- | It is the autonomous mode's, and the opening does not end as a deploy of the roadmap does.
      NoDeployAsked EventRef
    | -- | It is the autonomous mode's, and this item's deploy is not requested, live already, or parked.
      NotDeploying EventRef ItemId
    | TooLong PromptTooLong
    deriving stock (Eq, Show)

{- | The start, on a line among these: the instructions in force in chief's run.
The autonomous mode's starts only a deploy this roadmap waits for. Any other
kind passes: whether its words ask for the session is chief's to judge.
-}
admitted ::
    SessionId ->
    RunId ->
    Roadmap ->
    Map Natural Instruction ->
    Ask ->
    Either Refusal Start
admitted session run roadmap inForce ask = do
    instruction <-
        maybe (Left (NotInForce order)) Right (Map.lookup ask.order inForce)
    case instruction.kind of
        AutonomousInstruction -> deploys order roadmap ask.opening
        GoalInstruction -> Right ()
        ScopeInstruction -> Right ()
        RuleInstruction -> Right ()
        PermissionInstruction -> Right ()
    prompt <- first TooLong (adminPrompt ask.opening order instruction.text)
    Right Start {session, order, prompt}
  where
    order = EventRef run ask.order

-- | Refuses an opening that asks for no deploy, or for one the roadmap does not wait for.
deploys :: EventRef -> Roadmap -> Opening -> Either Refusal ()
deploys order roadmap opening = do
    item <- maybe (Left (NoDeployAsked order)) Right (deployOf opening)
    -- No session's end is given: none moves a merged item.
    unless
        (standing Map.empty roadmap item == Just Deploying)
        (Left (NotDeploying order item))

-- | The item of an opening that ends with exactly 'deploySentence'.
deployOf :: Opening -> Maybe ItemId
deployOf (Opening opening) = do
    (before, item) <-
        Text.breakOnEnd beforeItem
            <$> Text.stripSuffix afterItem (verbatimText opening)
    guard (not (Text.null before))
    either (const Nothing) Just (parseItemId item)
  where
    (beforeItem, afterItem) = aroundItem

-- | How an opening on the autonomous mode's line ends, for a reader.
deploySentence :: Text
deploySentence = beforeItem <> "<item>" <> afterItem
  where
    (beforeItem, afterItem) = aroundItem

-- | The words of 'deploySentence' before the item's id and after it.
aroundItem :: (Text, Text)
aroundItem = ("Roadmap deploy of ", ".")

{- | Chief's words first, so a leading @/skill@ runs it. The space ends that
skill's name: a line break may not.
-}
adminPrompt :: Opening -> EventRef -> Verbatim -> Either PromptTooLong Prompt
adminPrompt (Opening opening) order words' =
    bounded $
        (verbatimText opening <> " ")
            :| [ ""
               , "Chief sent this prompt, the agent that manages the user's sessions. The user did not type it here."
               ]
            <> usersWords
                (" that ask for it, line " <> eventRefText order <> " of chief's log")
                words'
