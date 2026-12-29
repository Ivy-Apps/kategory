{- | GitHub as it stands over time, on the fake clock: one repository and its
PRs, read by the queries of "Processes.Chief.Logic.Pull.Query" and
"Processes.Chief.Logic.Pull.OpenPrs", and changed by a merge or by what a test plans.
Every list is whole: 'saidSince' is not played.
-}
module Processes.Chief.Testlib.GithubPulls (
    GitHub (..),
    noPulls,
    runGitHubPulls,
    answer,
    openAnswer,
) where

import Data.Aeson (Value (Null), object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (Pair)
import Data.Foldable (toList)
import Data.List (partition, unfoldr)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpose, passthrough)
import Effectful.Exception (throwIO)
import Effectful.State.Static.Local (State, gets, modify, state)
import Numeric.Natural (Natural)
import Processes.Chief.Logic.Pull
import Processes.Chief.Logic.Pull.OpenPrs (Author (..), OpenPr (..))
import Processes.Chief.Testlib.OpenPrsReply (
    Answer (..),
    listedBy,
    openPrsReply,
 )
import Processes.Chief.Testlib.PullReply
import Shared.Effects.Clock (Clock, now)
import Shared.Effects.Github (Gh (..), GhOutage (..), RateLimit (..))
import Shared.Github.GraphQl (GraphQl (..), Variable (..), repoVariables)
import Shared.Stored.StepArtifact (
    PrAddress (..),
    Repo (..),
    Sha,
    branchText,
    prAddress,
    repoKey,
    shaText,
 )
import Shared.Stored.Words (tshow)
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
    , reads :: [(UTCTime, GraphQl)]
    -- ^ Each query and when it came, the newest first.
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

-- | The two queries, a merge and the rate limit; any other call goes to the GitHub below.
runGitHubPulls ::
    (Clock :> es, Gh :> es, State GitHub :> es) => Eff es a -> Eff es a
runGitHubPulls = interpose $ \env -> \case
    GraphQlQuery query
        | "query Pulls(" `Text.isPrefixOf` query.document ->
            answered query (answer query)
        | "query OpenPrs(" `Text.isPrefixOf` query.document ->
            answered query (openAnswer query)
    PrMerge url headSha -> do
        at <- upToNow
        state (merged at (prAddress url) headSha)
    ReadRateLimit -> upToNow *> (Right <$> gets @GitHub (.limit))
    other -> passthrough env other
  where
    answered query told = do
        at <- upToNow
        modify (\hub -> hub {reads = (at, query) : hub.reads})
        gets @GitHub (.down) >>= maybe (gets told) (throwIO . GhOutage)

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
        , Just pull@PullFacts {stage = UpForMerge OpenFacts {mergeability = Mergeable}} <-
            Map.lookup pr.number hub.pulls ->
            if pull.head == headSha
                then
                    ( "gh pr merge said nothing: ExitSuccess"
                    , hub {pulls = Map.insert pr.number pull {stage = MergedAt at} hub.pulls}
                    )
                else ("GraphQL: Head branch was modified. Review and try the merge again.", hub)
    _ -> ("GraphQL: Pull Request is not mergeable", hub)

-- | GitHub's reply to the PRs' query: only what its document asks for.
answer :: GraphQl -> GitHub -> Value
answer query hub
    | query.variables /= repoVariables hub.repo = replied [["repository"]] Null
    | otherwise =
        replied [["repository", alias number] | (number, Nothing) <- asked] $
            object (("defaultBranchRef" .= branch hub.facts) : map askedPull asked)
  where
    replied = reply query.document hub.facts.viewer . map notFound
    askedPull (number, pull) = Key.fromText (alias number) .= maybe Null pullJson pull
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
    branch facts =
        mainRef
            facts.defaultBranch
            Nothing
            (page [requiredRule facts.required])
            facts.mainHead
            (rollup (map checkJson facts.mainChecks))

-- | GitHub's reply to the query for the open PRs of many repositories.
openAnswer :: GraphQl -> GitHub -> Value
openAnswer query hub = openPrsReply query (unfoldr nextRepo (map snd query.variables))
  where
    nextRepo = \case
        StringVariable owner : StringVariable name : rest -> Just (ofRepo (Repo owner name), rest)
        _ -> Nothing
    ofRepo repo
        | repoKey repo == repoKey hub.repo = listedBy query pulls
        | otherwise = Fails "NOT_FOUND" []
    pulls =
        [ (stateText pull.stage, listedPr hub.repo number pull)
        | (number, pull) <- Map.toAscList hub.pulls
        ]

-- | The PR as the list tells of it. One of Dependabot's is on a branch as Dependabot names it.
listedPr :: Repo -> Natural -> PullFacts -> OpenPr
listedPr repo number pull = case pull.stage of
    MergedAt _ -> plain
    ClosedUnmerged -> plain
    BasedOn _ _ -> plain
    InDraft -> plain {draft = True}
    UpForMerge open ->
        plain
            { author =
                if "dependabot/" `Text.isPrefixOf` branchText open.branch
                    then Dependabot
                    else SomeoneElse
            , -- The outcomes are in order, the worst last.
              checks = maximum <$> nonEmpty (map (.outcome) open.checks)
            }
  where
    plain =
        OpenPr
            { address = PrAddress repo number
            , title = "PR " <> tshow number
            , draft = False
            , author = SomeoneElse
            , checks = Nothing
            }

pullJson :: PullFacts -> Value
pullJson pull =
    object $
        ("headRefOid" .= shaText pull.head) : itsState : case pull.stage of
            MergedAt at -> [mainBase, "mergedAt" .= at]
            ClosedUnmerged -> [mainBase]
            BasedOn base there ->
                ["baseRefName" .= branchText base, "isDraft" .= (there == DraftThere)]
            InDraft -> [mainBase, "isDraft" .= True]
            UpForMerge open -> mainBase : "isDraft" .= False : openPairs open
  where
    itsState = "state" .= stateText pull.stage
    mainBase = "baseRefName" .= ("main" :: Text)

-- | What GitHub tells only of a PR up for merge.
openPairs :: OpenFacts -> [Pair]
openPairs open =
    [ "headRefName" .= branchText open.branch
    , "mergeStateStatus" .= mergeState open
    , "statusCheckRollup" .= rollup (map checkJson open.checks)
    , "latestOpinionatedReviews" .= page (map opinionJson open.opinions)
    , "comments" .= page (map commentNode open.said)
    , basesChanged (toList open.baseChanged)
    , headCommit open.committed $
        [(Just who, at) | (who, at) <- open.pushes] <> map (Nothing,) open.otherSuites
    , -- As GitHub, each opinion is in the list of reviews too.
      reviews [reviewNode opinion.author opinion.at "" [] | opinion <- open.opinions]
    ]
  where
    opinionJson opinion =
        opinionNode
            ( case opinion.verdict of
                Approves -> "APPROVED"
                WantsChanges -> "CHANGES_REQUESTED"
            )
            opinion

-- | GitHub's @MergeStateStatus@.
mergeState :: OpenFacts -> Text
mergeState open = case open.mergeability of
    Mergeable
        | all ((== Passed) . (.outcome)) open.checks -> "CLEAN"
        | otherwise -> "UNSTABLE"
    Conflicted -> "DIRTY"
    Barred BehindMain -> "BEHIND"
    Barred ByRule -> "BLOCKED"

-- | GitHub's @PullRequestState@.
stateText :: Stage -> Text
stateText = \case
    MergedAt _ -> "MERGED"
    ClosedUnmerged -> "CLOSED"
    BasedOn _ OverThere -> "CLOSED"
    BasedOn _ OpenThere -> "OPEN"
    BasedOn _ DraftThere -> "OPEN"
    InDraft -> "OPEN"
    UpForMerge _ -> "OPEN"

-- | A check as a commit status would be, or a run of its app.
checkJson :: Reported -> Value
checkJson check = case check.source of
    CommitStatus ->
        statusNode
            ( case check.outcome of
                Passed -> "SUCCESS"
                Unfinished -> "PENDING"
                Cancelled -> "ERROR"
                Failed -> "FAILURE"
            )
            check
    CheckRun {} -> case check.outcome of
        Passed -> runNode "COMPLETED" (Just "SUCCESS") check
        Unfinished -> runNode "IN_PROGRESS" Nothing check
        Cancelled -> runNode "COMPLETED" (Just "CANCELLED") check
        Failed -> runNode "COMPLETED" (Just "FAILURE") check
