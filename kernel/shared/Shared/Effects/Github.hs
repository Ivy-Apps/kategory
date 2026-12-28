{- | GitHub, read with @gh@ in the directory 'Shared.Effects.FileSystem.inDirectory'
scopes, under a timeout. The run's PR: the branch's, or the one a URL names; the effect
hands back what @gh@ did, unread, and
'App.Next.pullRequestOf' reads it. And a GraphQL query's
reply, which a review cannot do without: a failure throws 'GhOutage', a
partial reply comes back. And GitHub's REST API, a POST or a paginated
list: a POST's HTTP response comes back whatever its status, a list's
pages, or gh's error; a timeout is a result too. And the merge of a PR,
and what the account's rate limit leaves.
-}
module Shared.Effects.Github (
    Gh (..),
    GhOutage (..),
    prView,
    graphql,
    restPost,
    restList,
    prMerge,
    RateLimit (..),
    rateLimit,
) where

import Data.Aeson (Value)
import Data.Text (Text)
import Data.Time (UTCTime)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, (:>))
import Effectful.Dispatch.Dynamic (send)
import Effectful.Exception (Exception)
import Numeric.Natural (Natural)
import Shared.Github.GraphQl (GraphQl (..))
import Shared.Github.PrView (PrRef (..), PrView (..))
import Shared.Github.Rest (ApiPath, ListResult, RestResult)
import Shared.Stored.StepArtifact (Sha, Url)

data Gh :: Effect where
    PrView :: PrRef -> Gh m PrView
    GraphQlQuery :: GraphQl -> Gh m Value
    RestPost :: ApiPath -> Value -> Gh m RestResult
    RestList :: ApiPath -> Gh m ListResult
    PrMerge :: Url -> Sha -> Gh m Text
    ReadRateLimit :: Gh m (Either Text RateLimit)

type instance DispatchOf Gh = Dynamic

{- | Why GitHub gave no answer: gh's stderr, a timeout, or a reply that is
no JSON (GraphQL); gh's stderr with no HTTP response (REST).
-}
newtype GhOutage = GhOutage Text
    deriving stock (Show)

instance Exception GhOutage

-- | What @gh pr view@ did for this PR.
prView :: (Gh :> es) => PrRef -> Eff es PrView
prView = send . PrView

{- | The reply of @gh api graphql@, or 'GhOutage' thrown. A partial reply,
@data@ beside @errors@, is a reply: its parser decides which errors it
can do without.
-}
graphql :: (Gh :> es) => GraphQl -> Eff es Value
graphql = send . GraphQlQuery

{- | POST this JSON to the path: the response whatever its status,
'RestTimeout', or 'RestFailed' with gh's error when gh got no HTTP
response at all: the poster retries it as it retries a timeout.
-}
restPost :: (Gh :> es) => ApiPath -> Value -> Eff es RestResult
restPost path = send . RestPost path

{- | Every page of the list at the path, slurped into one JSON array of
pages, 'ListTimeout', or 'ListFailed' with gh's error: the poster retries
a list as it retries a write.
-}
restList :: (Gh :> es) => ApiPath -> Eff es ListResult
restList = send . RestList

{- | Ask GitHub to squash the PR while its head is this commit: the first
line gh said. It proves nothing: gh exits 0 on a PR merged before at another
head, and a merge can land without a reply. Read the PR again.
-}
prMerge :: (Gh :> es) => Url -> Sha -> Eff es Text
prMerge url = send . PrMerge url

-- | GraphQL points left in this window, and when the next one starts.
data RateLimit = RateLimit {remaining :: Natural, resetsAt :: UTCTime}
    deriving stock (Eq, Show)

-- | The account's GraphQL limit, or why it is not known. The read counts against no limit.
rateLimit :: (Gh :> es) => Eff es (Either Text RateLimit)
rateLimit = send ReadRateLimit
