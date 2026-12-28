{- | What every GitHub GraphQL read shares: the request, and the errors of a
reply. Pure: "Shared.Effects.Github" sends it.
-}
module Shared.Github.GraphQl (
    GraphQl (..),
    Variable (..),
    repoVariables,
    OptionalError (..),
    ErrorType (..),
    optionalErrors,
    objectAt,
    optionalIn,
) where

import Control.Applicative ((<|>))
import Control.Monad (foldM, join)
import Data.Aeson (FromJSON, Key, Object, Value (String))
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (Parser, parseEither, withObject, (.:), (.:?))
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import Shared.Stored.StepArtifact (Repo (..))

-- | A GraphQL request: its document and its variables, by name.
data GraphQl = GraphQl {document :: Text, variables :: [(Text, Variable)]}
    deriving stock (Eq, Show)

{- | A variable's JSON type. @gh api graphql@ sends a string with @-f@, as
written, and an integer with @-F@, which also expands @{owner}@ and @\@file@
in a string: so @-F@ carries integers alone.
-}
data Variable = StringVariable Text | IntVariable Natural
    deriving stock (Eq, Show)

repoVariables :: Repo -> [(Text, Variable)]
repoVariables repo = [("owner", StringVariable repo.owner), ("name", StringVariable repo.name)]

-- | An execution error under an optional source: the path that failed, and its kind.
data OptionalError = OptionalError {path :: [Value], kind :: Maybe ErrorType}
    deriving stock (Eq, Show)

-- | An execution error's kind as GitHub names it, such as @FORBIDDEN@.
newtype ErrorType = ErrorType Text
    deriving stock (Eq, Show)

{- | The execution errors of a reply, in its order. Every one must sit at or
under one of these paths, else the reply is 'Left': an outage. An error's
@path@ names the field that failed, aliases by their alias and list items by
index (GraphQL spec, September 2026, 7.1.4 and 7.1.6). Its null may have
bubbled higher, past the source: the caller's parse of @data@ still refuses
that.
-}
optionalErrors :: [[Text]] -> Value -> Either String [OptionalError]
optionalErrors prefixes = parseEither $ withObject "reply" $ \reply -> do
    errors <- fromMaybe [] <$> reply .:? "errors"
    traverse optionalError errors
  where
    optionalError = withObject "error" $ \e -> do
        path <- e .:? "path"
        case path of
            Just segments
                | any (\prefix -> map String prefix `isPrefixOf` segments) prefixes ->
                    OptionalError segments <$> errorType e
            _ -> do
                message <- e .:? "message"
                fail ("an error outside the optional sources: " <> maybe "" Text.unpack message)
    -- GitHub names the type at the top level, the spec's way is extensions.code.
    errorType e = do
        type' <- e .:? "type"
        code <- optionalIn "extensions" "code" e
        pure (ErrorType <$> (type' <|> code))

-- | The object at the end of these keys.
objectAt :: [Text] -> Object -> Parser Object
objectAt keys start = foldM step start keys
  where
    step parent key = parent .: Key.fromText key >>= withObject (Text.unpack key) pure

-- | This key of the object at the outer one: Nothing when either is absent or null.
optionalIn :: (FromJSON a) => Key -> Key -> Object -> Parser (Maybe a)
optionalIn outer key o = o .:? outer >>= fmap join . traverse (.:? key)
