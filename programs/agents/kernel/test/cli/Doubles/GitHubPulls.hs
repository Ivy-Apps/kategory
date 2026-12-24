{- | GitHub as it stands over time, on the fake clock: one repository and its
PRs, read by the query of "State.Protocol.Pull.Query" and changed by a merge or
by what a test plans.
-}
module Doubles.GitHubPulls (
    GitHub (..),
    noPulls,
    runGitHubPulls,
    answer,
) where

import Data.Aeson (Value (Null), object, (.=))
import Data.Aeson.Key qualified as Key
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpose, passthrough)
import Effectful.Exception (throwIO)
import Effectful.State.Static.Local (State, gets, modify, state)
import Effects.Clock (Clock, now)
import Effects.Gh (Gh (..), GhOutage (..), RateLimit (..))
import Numeric.Natural (Natural)
import State.GraphQl (GraphQl (..), repoVariables)
import State.Protocol.Pull
import State.Show (tshow)
import State.Step.Artifact (
    Branch (..),
    PrAddress (..),
    Repo,
    Sha,
    prAddress,
    repoKey,
    shaText,
 )
import Text.Read (readMaybe)

data GitHub = GitHub
    { repo :: Repo
    -- ^ The only one this account sees.
    , facts :: RepoFacts
    , pulls :: Map Natural PullFacts
    , down :: Maybe Text
    -- ^ Why every query fails, while it does.
    , limit :: RateLimit
    , planned :: [(UTCTime, GitHub -> GitHub)]
    -- ^ What changes from these times on.
    , reads :: [UTCTime]
    -- ^ When each query came, the newest first.
    }

noPulls :: Repo -> RepoFacts -> RateLimit -> GitHub
noPulls repo facts limit =
    GitHub
        { repo
        , facts
        , pulls = Map.empty
        , down = Nothing
        , limit
        , planned = []
        , reads = []
        }

-- | The PRs' query, a merge and the rate limit; any other call goes to the GitHub below.
runGitHubPulls ::
    (Clock :> es, Gh :> es, State GitHub :> es) => Eff es a -> Eff es a
runGitHubPulls = interpose $ \env -> \case
    GraphQlQuery query | "query Pulls(" `Text.isPrefixOf` query.document -> do
        at <- upToNow
        modify (\hub -> hub {reads = at : hub.reads})
        gets @GitHub (.down) >>= maybe (gets (answer query)) (throwIO . GhOutage)
    PrMerge url headSha -> do
        at <- upToNow
        state (merged at (prAddress url) headSha)
    ReadRateLimit -> upToNow *> (Right <$> gets @GitHub (.limit))
    other -> passthrough env other

-- | Apply what was planned up to now.
upToNow :: (Clock :> es, State GitHub :> es) => Eff es UTCTime
upToNow = do
    at <- now
    modify $ \hub ->
        let (due, later) = partition ((<= at) . fst) hub.planned
         in foldl (flip snd) hub {planned = later} due
    pure at

-- | As gh: it says something only when it did not merge.
merged :: UTCTime -> Maybe PrAddress -> Sha -> GitHub -> (Text, GitHub)
merged at address headSha hub = case address of
    Just pr
        | repoKey pr.repo == repoKey hub.repo
        , Just pull@PullFacts {stage = UpForMerge _} <- Map.lookup pr.number hub.pulls ->
            if pull.head == headSha
                then
                    ( "gh pr merge said nothing: ExitSuccess"
                    , hub {pulls = Map.insert pr.number pull {stage = MergedAt at} hub.pulls}
                    )
                else ("GraphQL: Head branch was modified. Review and try the merge again.", hub)
    _ -> ("GraphQL: Pull Request is not mergeable", hub)

-- | GitHub's reply to the PRs' query.
answer :: GraphQl -> GitHub -> Value
answer query hub
    | query.variables /= repoVariables hub.repo = failing [["repository"]] Null
    | otherwise =
        failing
            [["repository", alias number] | (number, Nothing) <- asked]
            ( object
                ( ("defaultBranchRef" .= mainRef hub.facts)
                    : [ Key.fromText (alias number) .= maybe Null pullJson pull
                      | (number, pull) <- asked
                      ]
                )
            )
  where
    asked =
        [ (number, Map.lookup number hub.pulls)
        | number <- mapMaybe (numberIn . snd) (Text.breakOnAll marker query.document)
        ]
    numberIn =
        readMaybe
            . Text.unpack
            . Text.takeWhile (/= ')')
            . Text.drop (Text.length marker)
    marker = "pullRequest(number: "
    alias number = "p" <> tshow number
    failing :: [[Text]] -> Value -> Value
    failing paths repository =
        object
            ( ( "data"
                    .= object ["viewer" .= loginJson hub.facts.viewer, "repository" .= repository]
              )
                : ["errors" .= map notFound paths | not (null paths)]
            )
    notFound path = object ["type" .= ("NOT_FOUND" :: Text), "path" .= path]

mainRef :: RepoFacts -> Value
mainRef facts =
    object
        [ "name" .= branchName facts.defaultBranch
        , "refUpdateRule" .= Null
        , "rules" .= page [rule]
        , "target"
            .= object
                [ "oid" .= shaText facts.mainHead
                , "statusCheckRollup" .= rollup facts.mainChecks
                ]
        ]
  where
    rule =
        object
            [ "type" .= ("REQUIRED_STATUS_CHECKS" :: Text)
            , "parameters" .= object ["requiredStatusChecks" .= map required facts.required]
            ]
    required check = object ["context" .= check.name, "integrationId" .= check.app]

pullJson :: PullFacts -> Value
pullJson pull =
    object $
        ("headRefOid" .= shaText pull.head) : case pull.stage of
            MergedAt at -> [stateIs "MERGED", "mergedAt" .= at]
            ClosedUnmerged -> [stateIs "CLOSED"]
            BasedOn base -> [stateIs "OPEN", "baseRefName" .= branchName base, "isDraft" .= False]
            InDraft -> [stateIs "OPEN", mainBase, "isDraft" .= True]
            UpForMerge open ->
                [ stateIs "OPEN"
                , mainBase
                , "isDraft" .= False
                , "mergeable" .= case open.mergeability of
                    Mergeable -> "MERGEABLE" :: Text
                    Conflicted -> "CONFLICTING"
                , "statusCheckRollup" .= rollup open.checks
                , "latestOpinionatedReviews" .= page (map opinionJson open.opinions)
                , -- As GitHub, each opinion is in the list of reviews too.
                  "reviews"
                    .= object
                        [ "totalCount" .= length open.opinions
                        , "nodes" .= map wordlessJson open.opinions
                        ]
                , "reviewers" .= object ["nodes" .= ([] :: [Value])]
                , "comments" .= page (map saidJson open.said)
                , "timelineItems"
                    .= object ["nodes" .= [object ["createdAt" .= at] | Just at <- [open.baseChanged]]]
                , "commits"
                    .= object
                        ["nodes" .= [object ["commit" .= object ["checkSuites" .= suites open.pushes]]]]
                ]
  where
    stateIs name = "state" .= (name :: Text)
    mainBase = "baseRefName" .= ("main" :: Text)
    suites pushes =
        object
            [ "nodes"
                .= [ object ["createdAt" .= at, "push" .= object ["pusher" .= loginJson who]]
                   | (who, at) <- pushes
                   ]
            ]
    opinionJson opinion =
        object
            [ "author" .= fmap loginJson opinion.author
            , "submittedAt" .= opinion.at
            , "commit" .= fmap (\sha -> object ["oid" .= shaText sha]) opinion.commit
            , "state" .= case opinion.verdict of
                Approves -> "APPROVED" :: Text
                WantsChanges -> "CHANGES_REQUESTED"
            ]
    wordlessJson opinion =
        object
            [ "author" .= fmap loginJson opinion.author
            , "submittedAt" .= opinion.at
            , "body" .= ("" :: Text)
            , "comments" .= page []
            ]
    saidJson said =
        object
            [ "author" .= fmap loginJson said.author
            , "createdAt" .= said.at
            , "updatedAt" .= fromMaybe said.at said.edited
            , "lastEditedAt" .= said.edited
            , "body" .= Text.unlines said.texts
            ]

-- | The checks, each as a commit status would be, or a run of its app.
rollup :: [Reported] -> Value
rollup checks = object ["contexts" .= page (map checkJson checks)]
  where
    checkJson check = object $ case check.source of
        CommitStatus ->
            [ "__typename" .= ("StatusContext" :: Text)
            , "context" .= check.name
            , "createdAt" .= check.started
            , "state" .= case check.outcome of
                Passed -> "SUCCESS" :: Text
                Unfinished -> "PENDING"
                Cancelled -> "ERROR"
                Failed -> "FAILURE"
            ]
        CheckRun {app, workflow, event} ->
            [ "__typename" .= ("CheckRun" :: Text)
            , "name" .= check.name
            , "startedAt" .= check.started
            , "status"
                .= if check.outcome == Unfinished then "IN_PROGRESS" else "COMPLETED" :: Text
            , "conclusion" .= case check.outcome of
                Passed -> Just "SUCCESS" :: Maybe Text
                Unfinished -> Nothing
                Cancelled -> Just "CANCELLED"
                Failed -> Just "FAILURE"
            , "checkSuite"
                .= object
                    [ "app" .= object ["databaseId" .= app]
                    , "workflowRun"
                        .= fmap
                            (\name -> object ["event" .= event, "workflow" .= object ["name" .= name]])
                            workflow
                    ]
            ]

-- | A whole list, nothing cut from either end: 'saidSince' and 'cutReviews' are not played.
page :: [Value] -> Value
page nodes =
    object
        [ "pageInfo" .= object ["hasNextPage" .= False, "hasPreviousPage" .= False]
        , "nodes" .= nodes
        ]

loginJson :: Login -> Value
loginJson (Login login) = object ["login" .= login]

branchName :: Branch -> Text
branchName (Branch name) = name
