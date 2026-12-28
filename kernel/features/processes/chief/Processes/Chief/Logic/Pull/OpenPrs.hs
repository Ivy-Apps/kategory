{- | The open pull requests of many repositories, read from GitHub in one
GraphQL query: its document, and its reply. A repository that GitHub does not
show or fails on is told as that, and the others are still read.
-}
module Processes.Chief.Logic.Pull.OpenPrs (
    openPrsQuery,
    newestAsked,
    OpenPrs (..),
    OpenPr (..),
    Author (..),
    NoPrs (..),
    parseOpenPrs,
) where

import Control.Monad ((>=>))
import Data.Aeson (Object, Value (String))
import Data.Aeson.Types (Parser, parseEither, withObject, (.:))
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import Processes.Chief.Logic.Pull (Outcome)
import Processes.Chief.Logic.Pull.Query (nodesOf, statusOutcome)
import Shared.Github.GraphQl (
    ErrorType (..),
    GraphQl (..),
    OptionalError (..),
    Variable (..),
    objectAt,
    optionalErrors,
 )
import Shared.Stored.StepArtifact (PrAddress, Repo (..), named, parsePrAddress)
import Shared.Stored.Words (tshow)

-- * The query

{- | One request for all of these repositories, each under its own alias. It
asks for the 'newestAsked' PRs of each and how many there are: with no order
given, GitHub lists the oldest.
-}
openPrsQuery :: NonEmpty Repo -> GraphQl
openPrsQuery repos =
    GraphQl
        { document =
            Text.unlines $
                [ "query OpenPrs("
                    <> Text.intercalate
                        ", "
                        ["$" <> variable <> ": String!" | (variable, _) <- variables]
                    <> ") {"
                ]
                    <> [ "  "
                            <> alias
                            <> ": repository(owner: $"
                            <> ownerOf alias
                            <> ", name: $"
                            <> nameOf alias
                            <> ") { ...Open }"
                       | (alias, _) <- asked
                       ]
                    <> [ "}"
                       , "fragment Open on Repository {"
                       , "  pullRequests(states: OPEN, first: "
                            <> tshow newestAsked
                            <> ", orderBy: {field: CREATED_AT, direction: DESC}) { totalCount nodes {"
                       , "    url title isDraft author { __typename login } statusCheckRollup { state } } }"
                       , "}"
                       ]
        , variables
        }
  where
    asked = toList (aliased repos)
    variables =
        concat
            [ [ (ownerOf alias, StringVariable repo.owner)
              , (nameOf alias, StringVariable repo.name)
              ]
            | (alias, repo) <- asked
            ]
    ownerOf alias = alias <> "owner"
    nameOf alias = alias <> "name"

-- | How many of a repository's open PRs are read, the newest.
newestAsked :: Natural
newestAsked = 50

-- | Each with the alias its answer comes under. A repository may be asked for twice.
aliased :: NonEmpty a -> NonEmpty (Text, a)
aliased = NonEmpty.zip (("r" <>) . tshow <$> NonEmpty.iterate (+ 1) (0 :: Natural))

-- * The reply

-- | How many PRs are open, and the newest of them, newest first.
data OpenPrs = OpenPrs {total :: Int, prs :: [OpenPr]}
    deriving stock (Eq, Show)

data OpenPr = OpenPr
    { address :: PrAddress
    , title :: Text
    , draft :: Bool
    , author :: Author
    , checks :: Maybe Outcome
    -- ^ All checks of its head as one: 'Nothing' when none ran.
    }
    deriving stock (Eq, Show)

-- | Who opened it, as far as it matters here. A deleted account is someone else.
data Author = Dependabot | SomeoneElse
    deriving stock (Bounded, Enum, Eq, Show)

-- | Why a repository's PRs are not known.
data NoPrs
    = -- | GitHub shows this account no such repository.
      RepoNotShown
    | -- | GitHub failed on it, or gave an answer not understood.
      Unread Text
    deriving stock (Eq, Show)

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
