-- | GitHub's reply about the open pull requests of many repositories, read back.
module Processes.Chief.View.Pull.OpenPrs (parseOpenPrs) where

import Control.Monad ((>=>))
import Data.Aeson (Object, Value (String))
import Data.Aeson.Types (Parser, parseEither, withObject, (.:))
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Chief.Logic.Pull.OpenPrs (
    Author (..),
    NoPrs (..),
    OpenPr (..),
    OpenPrs (..),
    aliased,
 )
import Processes.Chief.View.Pull.Query (nodesOf, statusOutcome)
import Shared.Github.GraphQl (
    ErrorType (..),
    OptionalError (..),
    objectAt,
    optionalErrors,
 )
import Shared.Stored.Codec (named)
import Shared.Stored.StepArtifact (Repo, parsePrAddress)

{- | The reply to the query for these repositories, one answer for each, in
their order. 'Left' when it is no answer about them at all, as in an outage.
-}
parseOpenPrs ::
    NonEmpty Repo -> Value -> Either String (NonEmpty (Repo, Either NoPrs OpenPrs))
parseOpenPrs repos value = do
    failures <- optionalErrors [[alias] | (alias, _) <- toList asked] value
    answers <- parseEither (withObject "reply" (.: "data")) value
    pure ((\(alias, repo) -> (repo, answerAt alias failures answers)) <$> asked)
  where
    asked = aliased repos

{- | A failure anywhere below a repository fails all of it: the null it leaves
behind would read as a PR where no check ran.
-}
answerAt :: Text -> [OptionalError] -> Object -> Either NoPrs OpenPrs
answerAt alias failures answers =
    case [ (below, failed.kind)
         | failed <- failures
         , String at : below <- [failed.path]
         , at == alias
         ] of
        [] ->
            first
                (Unread . Text.pack)
                (parseEither (objectAt [alias, "pullRequests"] >=> openPrs) answers)
        ([], Just (ErrorType "NOT_FOUND")) : _ -> Left RepoNotShown
        (below, kind) : _ -> Left (Unread (failureText below kind))

failureText :: [Value] -> Maybe ErrorType -> Text
failureText below kind =
    Text.intercalate ": " $
        ["GitHub failed"]
            <> [Text.intercalate "." fields | not (null fields)]
            <> [name | Just (ErrorType name) <- [kind]]
  where
    fields = [field | String field <- below]

openPrs :: Object -> Parser OpenPrs
openPrs connection =
    OpenPrs <$> connection .: "totalCount" <*> nodesOf openPr connection

openPr :: Object -> Parser OpenPr
openPr pr =
    OpenPr
        <$> (pr .: "url" >>= named "PR url" parsePrAddress)
        <*> pr .: "title"
        <*> pr .: "isDraft"
        <*> (pr .: "author" >>= maybe (pure SomeoneElse) authorOf)
        <*> (pr .: "statusCheckRollup" >>= traverse ((.: "state") >=> statusOutcome))

{- | GraphQL names an app without the @[bot]@ that sets its login apart from a
person's: only login and type together name Dependabot.
-}
authorOf :: Object -> Parser Author
authorOf author = do
    kind <- author .: "__typename"
    login <- author .: "login"
    pure $ case (kind :: Text, login :: Text) of
        ("Bot", "dependabot") -> Dependabot
        _ -> SomeoneElse
