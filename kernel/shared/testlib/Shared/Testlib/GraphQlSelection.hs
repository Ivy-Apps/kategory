{- | What a GraphQL document asks for, so that a fake of GitHub answers no
field that its query left out.
-}
module Shared.Testlib.GraphQlSelection (selectedBy) where

import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text

data Selection
    = -- | A field by its alias, or its name without one, and what is asked of it.
      Field Text [Selection]
    | -- | What is asked of a node of this type alone.
      On Text [Selection]
    | Spread Text

-- | Only the fields this document asks for, as GitHub answers it.
selectedBy :: Text -> Value -> Value
selectedBy document = select (Map.findWithDefault [] "" definitions)
  where
    definitions = definitionsIn (tokens document)
    select asked = \case
        Object node | not (null asked) -> Object (KeyMap.fromList (pairs node asked))
        Array nodes -> Array (select asked <$> nodes)
        leaf -> leaf
    pairs node = foldMap $ \case
        Field name inner ->
            [ (key, select inner value)
            | let key = Key.fromText name
            , Just value <- [KeyMap.lookup key node]
            ]
        On kind inner
            | all (== String kind) (KeyMap.lookup "__typename" node) ->
                pairs node inner
            | otherwise -> []
        Spread name -> pairs node (Map.findWithDefault [] name definitions)

-- | The query under no name, and each fragment under its own.
definitionsIn :: [Text] -> Map Text [Selection]
definitionsIn = \case
    "query" : _ : "{" : rest -> define "" rest
    "fragment" : name : "on" : _ : "{" : rest -> define name rest
    _ -> Map.empty
  where
    define name rest =
        let (inner, after) = selections rest
         in Map.insert name inner (definitionsIn after)

-- | The selections up to the brace that closes them, and what follows it.
selections :: [Text] -> ([Selection], [Text])
selections = \case
    [] -> ([], [])
    "}" : rest -> ([], rest)
    "..." : "on" : kind : "{" : rest -> nested (On kind) rest
    "..." : name : rest -> next (Spread name) rest
    alias : ":" : _ : rest -> field alias rest
    name : rest -> field name rest
  where
    field name = \case
        "{" : rest -> nested (Field name) rest
        rest -> next (Field name []) rest
    nested selection rest = let (inner, after) = selections rest in next (selection inner) after
    next selection rest = let (others, after) = selections rest in (selection : others, after)

-- | Its words and marks, without the arguments, which hold no parenthesis.
tokens :: Text -> [Text]
tokens = Text.words . spaced . withoutArguments
  where
    spaced text = foldr apart text ["{", "}", "...", ":"]
    apart mark = Text.replace mark (" " <> mark <> " ")
    withoutArguments text = case Text.breakOn "(" text of
        (whole, "") -> whole
        (before, rest) ->
            before <> " " <> withoutArguments (Text.drop 1 (Text.dropWhile (/= ')') rest))
