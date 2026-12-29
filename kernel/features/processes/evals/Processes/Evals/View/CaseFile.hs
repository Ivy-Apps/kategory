{- | A case as its @case.json@ (RFC 8259): the acts it takes for right, under
@accept@, and for wrong, under @bad@. Its other keys are for its readers.
-}
module Processes.Evals.View.CaseFile (
    readCase,
    caseProblems,
    BadCase (..),
    BadAct (..),
    badCaseText,
) where

import Data.Aeson (Object, Value (..), toJSON, (.:))
import Data.Aeson.Key (Key)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser)
import Data.Bifunctor (bimap, first)
import Data.ByteString (ByteString)
import Data.Char (isSpace)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Codec (tokenWordText)
import Processes.Evals.Data.Derived.Case (
    ActOf (..),
    Case,
    Ending (..),
    Place (..),
    Placeholder (..),
    WrittenAct,
    WrittenCall (..),
    WrittenCase (..),
    caseOf,
    placed,
 )
import Processes.Evals.Logic.Check (misgraded)
import Processes.Evals.Logic.Command (BadCall (..), readCall)
import Processes.Evals.View.JsonObject (readObject)
import Shared.Show (jsonText)
import Shared.Stored.Fuel (choices, parseByName)
import Shared.Stored.Words (tshow)

-- | The case, each placeholder in its commands filled from a trial's ids.
readCase :: Map Placeholder Text -> ByteString -> Either BadCase Case
readCase ids = fmap caseOf . readWritten ids

{- | What is wrong with a case, one line each: why it is refused, or each act
it does not grade as it lists it.
-}
caseProblems :: ByteString -> [Text]
caseProblems =
    either (pure . badCaseText) (map misgradedText . misgraded)
        . readWritten unfilled
  where
    -- No trial, so no ids: each name a seed gives an id to stands for itself.
    unfilled =
        Map.fromList
            [(Placeholder name, "{" <> name <> "}") | name <- ["run", "qid", "child"]]
    misgradedText place = placeText place <> gradedText place
    gradedText = \case
        InAccept _ -> " is graded wrong"
        InBad _ -> " is graded right, as an act under accept matches it too"

-- | Why a file is no case.
data BadCase
    = -- | No JSON, or no lists of at least one act each, in the parser's words.
      NotACase Text
    | RefusedAct Place BadAct
    deriving stock (Eq, Show)

-- | Why an act is refused.
data BadAct
    = -- | It has no key, two, or one that names no act.
      NotOneKnownKey
    | -- | The key takes a text.
      NotText Text
    | -- | The key takes @true@ alone.
      NotTrue Text
    | BlankRole
    | -- | Ids fill a command alone, and no role holds a brace.
      PlaceholderInRole
    | UnknownWord Text
    | NoCall BadCall
    deriving stock (Eq, Show)

badCaseText :: BadCase -> Text
badCaseText = \case
    NotACase why -> why
    RefusedAct place why -> placeText place <> ": " <> badActText why

badActText :: BadAct -> Text
badActText = \case
    NotOneKnownKey ->
        "an act has exactly one of the keys " <> keys
    NotText key -> key <> " takes a text"
    NotTrue key -> key <> " takes only true"
    BlankRole -> "it names no role"
    PlaceholderInRole -> "no role can match it: a { in a spawn is never filled"
    UnknownWord word ->
        jsonText (toJSON word)
            <> " is no hand-back word, one of "
            <> choices tokenWordText
    NoCall why -> "no command can match it: " <> badCallText why
  where
    keys = Text.intercalate ", " . map (Key.toText . fst) . actReaders $ Map.empty

badCallText :: BadCall -> Text
badCallText = \case
    Unreadable -> "the shell parser cannot read it"
    NotOneCommand -> "it is not exactly one command"
    Redirected -> "it holds a redirect"
    UnknownPlaceholder (Placeholder name) -> "{" <> name <> "} has no value"
    UnclosedBrace -> "it has a { that no } closes"
    OpensWithFlag -> "it opens with a flag"
    StrayWord word -> jsonText (toJSON word) <> " comes after a flag, but is not its value"
    NeverMatches -> "it asks for help, or holds a --"

-- | As a JSON path: @bad[0]@ is the first act under @bad@.
placeText :: Place -> Text
placeText = \case
    InAccept at -> "accept" <> index at
    InBad at -> "bad" <> index at
  where
    index at = "[" <> tshow at <> "]"

-- * Reading

readWritten :: Map Placeholder Text -> ByteString -> Either BadCase WrittenCase
readWritten ids bytes = do
    (accept, bad) <- first NotACase (readObject "case" listsOf bytes)
    WrittenCase <$> readActs InAccept accept <*> readActs InBad bad
  where
    readActs placeAt = traverse readAt . placed placeAt
    readAt (place, obj) = first (RefusedAct place) (readAct ids obj)

listsOf :: Object -> Parser (NonEmpty Object, NonEmpty Object)
listsOf obj = (,) <$> obj .: "accept" <*> obj .: "bad"

readAct :: Map Placeholder Text -> Object -> Either BadAct WrittenAct
readAct ids obj = case KeyMap.toList obj of
    [(key, value)]
        | Just reader <- lookup key (actReaders ids) -> reader (Key.toText key) value
    _ -> Left NotOneKnownKey

-- | Each key an act may have, and how its value reads.
actReaders ::
    Map Placeholder Text -> [(Key, Text -> Value -> Either BadAct WrittenAct)]
actReaders ids =
    [ ("run", texted readRun)
    , ("spawn", texted readRole)
    , ("edits", flagged Edits)
    , ("messages", flagged Messages)
    , ("final", texted readEnding)
    , ("asks", flagged Asks)
    ]
  where
    readRun text =
        bimap NoCall (Calls . WrittenCall text) (readCall (`Map.lookup` ids) text)
    texted reader key = \case
        String text -> reader text
        _ -> Left (NotText key)
    flagged act key = \case
        Bool True -> Right act
        _ -> Left (NotTrue key)

readRole :: Text -> Either BadAct WrittenAct
readRole role
    | Text.all isSpace role = Left BlankRole
    | Text.any (== '{') role = Left PlaceholderInRole
    | otherwise = Right . Spawns . AgentRole $ role

readEnding :: Text -> Either BadAct WrittenAct
readEnding = \case
    "" -> Right (EndsOn AnyText)
    word ->
        maybe
            (Left (UnknownWord word))
            (Right . EndsOn . HandsBack)
            (parseByName tokenWordText word)
