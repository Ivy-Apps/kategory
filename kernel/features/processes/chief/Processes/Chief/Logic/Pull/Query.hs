{- | The pull requests of one repository, read from GitHub in one GraphQL
query: its document, and its reply as "Processes.Chief.Logic.Pull" facts. A reply
that is partial or not understood is 'Left', never a guess, but for one gap:
a review GitHub cut from it goes unnoticed ('pullsDocument').
-}
module Processes.Chief.Logic.Pull.Query (
    PullsQuery (..),
    pullsQueries,
    alias,
    PullsReply (..),
    PullAnswer (..),
    pullTold,
    ItemAnswer (..),
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import Processes.Chief.Logic.Pull
import Shared.Github.GraphQl (GraphQl (..), repoVariables)
import Shared.Stored.StepArtifact (Repo)
import Shared.Stored.Words (tshow)

-- * The query

-- | One request, and the PRs it asks for: 'Processes.Chief.View.Pull.Query.parsePulls' takes both.
data PullsQuery = PullsQuery {numbers :: NonEmpty Natural, request :: GraphQl}
    deriving stock (Eq, Show)

{- | The queries that read these PRs, 20 in each: GitHub stops a query at 10
seconds and is slow to compute @mergeStateStatus@. With it, 50 timed out in 3
of 4 busy repositories on 2026-12-24.
-}
pullsQueries :: Repo -> NonEmpty Natural -> NonEmpty PullsQuery
pullsQueries repo (first :| rest) =
    PullsQuery batch (GraphQl (pullsDocument batch) (repoVariables repo))
        :| foldMap (toList . pullsQueries repo) (NonEmpty.nonEmpty later)
  where
    batch = first :| now
    (now, later) = splitAt 19 rest

{- | One alias per PR. A page that GitHub cuts short says so:
'Processes.Chief.View.Pull.Query.parsePulls' refuses it, or marks which comments are not known. An edit can come at any
time, so comments are listed by their last one.

Known gap: reviews have no such order, so only the newest 30 are read, each
with 100 inline comments. An agent's reply in a thread is a review too: words
of the approver in a review with 30 newer ones are not seen.
-}
pullsDocument :: NonEmpty Natural -> Text
pullsDocument numbers =
    Text.unlines $
        [ "query Pulls($owner: String!, $name: String!) {"
        , "  viewer { login }"
        , "  repository(owner: $owner, name: $name) {"
        , "    defaultBranchRef {"
        , "      name"
        , "      refUpdateRule { requiredStatusCheckContexts }"
        , "      rules(first: 100) { pageInfo { hasNextPage } nodes { type parameters {"
        , "        ... on RequiredStatusChecksParameters { requiredStatusChecks { context integrationId } } } } }"
        , "      target { ... on Commit { oid statusCheckRollup { ...Rollup } } }"
        , "    }"
        ]
            <> [ "    "
                    <> alias number
                    <> ": pullRequest(number: "
                    <> tshow number
                    <> ") { ...Pull }"
               | number <- toList numbers
               ]
            <> [ "  }"
               , "}"
               , "fragment Pull on PullRequest {"
               , "  state isDraft baseRefName headRefName headRefOid mergeStateStatus mergedAt"
               , "  statusCheckRollup { ...Rollup }"
               , "  latestOpinionatedReviews(first: 50, writersOnly: true) { pageInfo { hasNextPage } nodes { author { login } state submittedAt commit { oid } } }"
               , "  reviews(last: 30, states: [COMMENTED, APPROVED, CHANGES_REQUESTED, DISMISSED]) { nodes {"
               , "    author { login } submittedAt lastEditedAt body"
               , "    comments(first: 100) { nodes { lastEditedAt body } } } }"
               , "  comments(last: 50, orderBy: {field: UPDATED_AT, direction: ASC}) { pageInfo { hasPreviousPage } nodes {"
               , "    author { login } createdAt updatedAt lastEditedAt body } }"
               , "  timelineItems(last: 1, itemTypes: [BASE_REF_CHANGED_EVENT, AUTOMATIC_BASE_CHANGE_SUCCEEDED_EVENT]) {"
               , "    nodes { ... on BaseRefChangedEvent { createdAt } ... on AutomaticBaseChangeSucceededEvent { createdAt } } }"
               , "  commits(last: 1) { nodes { commit { committedDate checkSuites(first: 10) { nodes { createdAt push { pusher { login } } } } } } }"
               , "}"
               , "fragment Rollup on StatusCheckRollup { contexts(first: 100) { pageInfo { hasNextPage } nodes {"
               , "  __typename"
               , "  ... on CheckRun { name status conclusion startedAt checkSuite { app { databaseId } workflowRun { event workflow { name } } } }"
               , "  ... on StatusContext { context state createdAt } } } }"
               ]

alias :: Natural -> Text
alias number = "p" <> tshow number

-- * The reply

-- | What GitHub told, with an @answer@ for each PR.
data PullsReply answer
    = -- | GitHub shows this account no such repository.
      RepoNotFound
    | -- | Each PR asked for, in order.
      PullsRead RepoFacts [(Natural, answer)]
    deriving stock (Eq, Functor, Show)

data PullAnswer
    = -- | GitHub knows no PR by this number.
      NotShown
    | Told PullFacts
    deriving stock (Eq, Show)

-- | What GitHub told of the PR, if it knows one by this number.
pullTold :: PullAnswer -> Maybe PullFacts
pullTold = \case
    NotShown -> Nothing
    Told facts -> Just facts

-- | The answer for an item's PR, which may be missing for that PR alone.
data ItemAnswer
    = -- | GitHub has not computed yet whether it merges.
      NotToldYet
    | Known PullAnswer
    deriving stock (Eq, Show)
