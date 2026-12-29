-- | GitHub as chief asks it: which PRs are open, one PR as shown.
module Processes.Chief.Workflows.GitHub (
    openPulls,
    prShown,
    gitHubTells,
) where

import Data.Bifunctor qualified as Bifunctor
import Data.Functor ((<&>))
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, (:>))
import Effectful.Exception (try)
import Processes.Chief.Logic.ChiefStart qualified as ChiefStart
import Processes.Chief.Logic.Open qualified as Open
import Processes.Chief.Logic.Pull.OpenPrs (openPrsQuery)
import Processes.Chief.View.ChiefStart qualified as ChiefStart (
    parsePullRequest,
 )
import Processes.Chief.View.Pull.OpenPrs (parseOpenPrs)
import Processes.Chief.View.Pull.Query (ReplyParser)
import Processes.Chief.View.StartRefusal (prUnread)
import Shared.Console (Failure)
import Shared.Effects.Github (Gh)
import Shared.Effects.Github qualified as Gh
import Shared.Github.GraphQl qualified as Gather (GraphQl)
import Shared.Stored.StepArtifact (PrAddress, Repo)

-- | What GitHub tells of the open PRs of these repositories.
openPulls :: (Gh :> es) => NonEmpty Repo -> Eff es Open.Pulls
openPulls repos =
    either Open.NoAnswer Open.PullsAnswered
        <$> gitHubTells (openPrsQuery repos) (parseOpenPrs repos)

-- | The PR as GitHub shows it, if it does; or that GitHub gave no answer that reads.
prShown ::
    (Gh :> es) =>
    Text -> PrAddress -> Eff es (Either Failure (Maybe ChiefStart.PullRequest))
prShown subject pr =
    Bifunctor.first (prUnread subject)
        <$> gitHubTells (ChiefStart.prQuery pr) ChiefStart.parsePullRequest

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
