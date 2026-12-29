{- | The open pull requests of many repositories, read from GitHub in one
GraphQL query: its document, and what its reply can say, which
"Processes.Chief.View.Pull.OpenPrs" reads. A repository that GitHub does not
show or fails on is told as that, and the others are still read.
-}
module Processes.Chief.Logic.Pull.OpenPrs (
    openPrsQuery,
    newestAsked,
    aliased,
    OpenPrs (..),
    OpenPr (..),
    Author (..),
    NoPrs (..),
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import Processes.Chief.Logic.Pull (Outcome)
import Shared.Github.GraphQl (GraphQl (..), Variable (..))
import Shared.Stored.StepArtifact (PrAddress, Repo (..))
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
