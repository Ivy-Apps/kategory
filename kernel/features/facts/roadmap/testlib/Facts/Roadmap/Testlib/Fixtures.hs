-- | Three items by hand, their events, and the roadmap those make.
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
    seenMerged,
    leftOpenThere,
    needsUser,
    failed,
    userDid,
    changed,

    -- * The upper item, on the branch of the lower one
    addedUpper,
    stacked,
    takenOut,

    -- * Events of any item
    building,
    needing,
    endsAtMerge,

    -- * The roadmap of events
    decided,
    replayed,

    -- * What they carry
    userStep,
    failure,
    loggingIn,
    buildBroke,
    flakyCheck,
    draft,
    lacksLower,
    url,
    otherUrl,
    thirdUrl,
    sha,
    otherSha,
    at,
    runId,
) where

import Control.Monad (foldM)
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Facts.Roadmap.Api
import Numeric.Natural (Natural)
import Shared.Stored.Id (EventRef (..), RunId, SessionId (..), parseRunId)
import Shared.Stored.StepArtifact (NonBlank, Sha (..), Url (..), knownNonBlank)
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
leftOpenThere = PrLeftOpen lower sha flakyCheck
needsUser = ItemParked lower userStep
failed = ItemParked lower failure
userDid =
    ItemReleased
        lower
        (UserDid (fromMaybe (error "verbatim") (parseVerbatim "done")))
changed = ItemReleased lower (Changed (knownNonBlank "a new brief"))

seenAs :: UnmergedPr -> RoadmapEvent
seenAs = PrSeen lower url sha . SeenUnmerged

seenMerged :: RoadmapEvent
seenMerged = PrSeen lower url sha Merged

addedUpper, takenOut :: RoadmapEvent
addedUpper = ItemAdded (itemWith Engineer [lower] upper)
takenOut = CodeTakenOut upper lower (knownNonBlank "rebased")

-- | The upper item started on the branch of the lower one, which has a pull request.
stacked :: [RoadmapEvent]
stacked = [added, prSet, addedUpper, building "one" upper [lower]]

-- | The session starts the item on the branches of these.
building :: Text -> ItemId -> [ItemId] -> RoadmapEvent
building session item = ItemBuilding item (SessionId session) . Set.fromList

needing :: [ItemId] -> ItemId -> RoadmapEvent
needing needs item =
    ItemChanged
        item
        (Change Nothing Nothing Nothing (Just (Set.fromList needs)) Nothing)

endsAtMerge :: ItemId -> RoadmapEvent
endsAtMerge item = ItemChanged item (Change Nothing Nothing Nothing Nothing (Just UntilMerged))

-- | The roadmap of these events, each at its place in the list, or the first refusal.
decided :: [RoadmapEvent] -> Either Refusal Roadmap
decided = replayed decide at

-- | The same by this step, each event at the line this gives its place.
replayed ::
    (EventRef -> RoadmapEvent -> Roadmap -> Either refusal Roadmap) ->
    (Natural -> EventRef) ->
    [RoadmapEvent] ->
    Either refusal Roadmap
replayed step line =
    foldM (\roadmap (n, event) -> step (line n) event roadmap) emptyRoadmap
        . zip [0 ..]

userStep, failure :: Park
userStep = NeedsUser loggingIn
failure = Failed buildBroke

loggingIn, buildBroke, flakyCheck :: NonBlank
loggingIn = knownNonBlank "log in"
buildBroke = knownNonBlank "the build broke"
flakyCheck = knownNonBlank "a flaky check"

draft, lacksLower :: UnmergedPr
draft = Unfinished NeedsWork
lacksLower = Cannot (LacksHeadOf (pure lower))

url, otherUrl, thirdUrl :: Url
url = Url "https://github.com/acme/widgets/pull/1"
otherUrl = Url "https://github.com/acme/widgets/pull/2"
thirdUrl = Url "https://github.com/acme/widgets/pull/3"

sha, otherSha :: Sha
sha = Sha "0123456789abcdef0123456789abcdef01234567"
otherSha = Sha "89abcdef0123456789abcdef0123456789abcdef"

-- | A line of this run.
at :: Natural -> EventRef
at = EventRef (runId "20261228-000000-aaaa")

runId :: Text -> RunId
runId = fromMaybe (error "a run id") . parseRunId
