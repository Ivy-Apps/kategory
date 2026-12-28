-- | Three items by hand, and the events of the lower one.
module Facts.Roadmap.Testlib.Fixtures (
    -- * Items
    lower,
    upper,
    other,
    itemOf,
    itemWith,

    -- * Events of the lower item
    added,
    prSet,
    seenAs,
    leftOpenThere,
    needsUser,
    failed,
    userDid,
    changed,

    -- * What they carry
    userStep,
    failure,
    url,
    otherUrl,
    sha,
    otherSha,
    at,
    runId,
) where

import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Facts.Roadmap.Api
import Numeric.Natural (Natural)
import Shared.Stored.Id (EventRef (..), RunId, parseRunId)
import Shared.Stored.StepArtifact (Sha (..), Url (..), knownNonBlank)
import Shared.Stored.Text (parseVerbatim)

lower, upper, other :: ItemId
lower = itemId "lower"
upper = itemId "upper"
other = itemId "other"

itemOf :: ItemId -> Item
itemOf = itemWith Engineer []

itemWith :: Role -> [ItemId] -> ItemId -> Item
itemWith role needs name =
    Item
        { id = name
        , issues = []
        , brief = at 0
        , role
        , after = Set.fromList needs
        , until = UntilLive
        , pr = Nothing
        , source = AddedHere
        }

itemId :: Text -> ItemId
itemId = either (error . show) id . newItemId

added, prSet, leftOpenThere, needsUser, failed, userDid, changed :: RoadmapEvent
added = ItemAdded (itemOf lower)
prSet = ItemPrSet lower url
leftOpenThere = PrLeftOpen lower sha (knownNonBlank "a flaky check")
needsUser = ItemParked lower userStep
failed = ItemParked lower failure
userDid =
    ItemReleased
        lower
        (UserDid (fromMaybe (error "verbatim") (parseVerbatim "done")))
changed = ItemReleased lower (Changed (knownNonBlank "a new brief"))

seenAs :: Seen -> RoadmapEvent
seenAs = PrSeen lower url sha

userStep, failure :: Park
userStep = NeedsUser (knownNonBlank "log in")
failure = Failed (knownNonBlank "the build broke")

url, otherUrl :: Url
url = Url "https://github.com/acme/widgets/pull/1"
otherUrl = Url "https://github.com/acme/widgets/pull/2"

sha, otherSha :: Sha
sha = Sha "0123456789abcdef0123456789abcdef01234567"
otherSha = Sha "89abcdef0123456789abcdef0123456789abcdef"

-- | A line of this run.
at :: Natural -> EventRef
at = EventRef (runId "20261228-000000-aaaa")

runId :: Text -> RunId
runId = fromMaybe (error "a run id") . parseRunId
