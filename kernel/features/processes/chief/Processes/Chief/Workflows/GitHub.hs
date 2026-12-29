-- | GitHub as chief asks it: where its PRs stand, which are open, one PR as shown.
module Processes.Chief.Workflows.GitHub (
    gitHubAsked,
    openPulls,
    prShown,
    gitHubTells,
) where

import Data.Bifunctor qualified as Bifunctor
import Data.Functor ((<&>))
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Effectful (Eff, (:>))
import Effectful.Exception (try)
import Processes.Chief.Logic.ChiefStart qualified as ChiefStart
import Processes.Chief.Logic.Lineage (HeldPr, Lineage)
import Processes.Chief.Logic.Open qualified as Open
import Processes.Chief.Logic.Pull.OpenPrs (openPrsQuery)
import Processes.Chief.Logic.Pull.Query (PullsQuery (..))
import Processes.Chief.Logic.Pull.Reads (Pace)
import Processes.Chief.Logic.Pull.Reads qualified as Reads
import Processes.Chief.View.ChiefStart qualified as ChiefStart (
    parsePullRequest,
 )
import Processes.Chief.View.Pull.OpenPrs (parseOpenPrs)
import Processes.Chief.View.Pull.Query (ReplyParser, parsePulls)
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.Clock (Clock)
import Shared.Effects.Clock qualified as Clock
import Shared.Effects.Github (Gh)
import Shared.Effects.Github qualified as Gh
import Shared.Github.GraphQl qualified as Gather (GraphQl)
import Shared.Stored.StepArtifact (PrAddress (..), Repo, urlText)
import Shared.Stored.StepArtifact qualified as Artifact

-- | The one call to GitHub that is due, if any, and what it told.
gitHubAsked ::
    (Clock :> es, Gh :> es) => UTCTime -> [(Lineage, HeldPr)] -> Pace -> Eff es Pace
gitHubAsked at prs pace = case Reads.nextCall at prs pace of
    Nothing -> pure pace
    Just (Reads.AskPulls key _ query) -> do
        told <- gitHubTells query.request (parsePulls query.numbers)
        done <- Clock.now
        pure (Reads.answered done key told pace)
    Just Reads.AskLimit -> do
        limit <- Gh.rateLimit
        done <- Clock.now
        pure $ case limit of
            Right spent | spent.remaining == 0 -> Reads.limitTold done (Just spent.resetsAt) pace
            _ -> Reads.limitTold done Nothing pace

-- | What GitHub tells of the open PRs of these repositories.
openPulls :: (Gh :> es) => NonEmpty Repo -> Eff es Open.Pulls
openPulls repos =
    either Open.NoAnswer Open.PullsAnswered
        <$> gitHubTells (openPrsQuery repos) (parseOpenPrs repos)

-- | The PR as GitHub shows it, if it does; or that GitHub gave no answer that reads.
prShown ::
    (Gh :> es) =>
    PrAddress -> Eff es (Either Failure (Maybe ChiefStart.PullRequest))
prShown pr =
    Bifunctor.first outage
        <$> gitHubTells (ChiefStart.prQuery pr) ChiefStart.parsePullRequest
  where
    outage why =
        Failure
            Outage
            ("--pr " <> urlText (Artifact.prUrl pr))
            why
            (pure "run the same command again once GitHub and gh work")

-- | GitHub's answer to this query as it parses, or why there is none.
gitHubTells ::
    (Gh :> es) =>
    Gather.GraphQl ->
    ReplyParser answer ->
    Eff es (Either Text answer)
gitHubTells query parse =
    try (Gh.graphql query) <&> \answer ->
        Bifunctor.first Text.strip $
            Bifunctor.first (\(Gh.GhOutage why) -> why) answer
                >>= Bifunctor.first Text.pack . parse
