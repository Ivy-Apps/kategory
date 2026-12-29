-- | A few items by hand, their events, and the roadmap those make.
module Facts.Roadmap.Testlib.Fixtures (
    -- * Items
    lower,
    upper,
    other,
    fourth,
    itemId,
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

    -- * The upper item on the other one, itself on the lower one
    chained,
    otherMerged,
    takenOutOf,

    -- * Events of any item
    building,
    needing,
    endsAtMerge,

    -- * The roadmap of events
    roadmapOf,
    decided,
    replayed,
    standsAs,
    allStartsOf,

    -- * What they carry
    userStep,
    failure,
    loggingIn,
    buildBroke,
    flakyCheck,
    draft,
    lacksLower,
    onePr,
    onePrInCapitals,
    onePrInOtherRepo,
    otherPr,
    thirdPr,
    sha,
    otherSha,
    at,
) where

import Control.Monad (foldM)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Facts.Roadmap.Api
import Numeric.Natural (Natural)
import Shared.Stored.Id (EventRef (..), SessionId (..))
import Shared.Stored.StepArtifact (
    NonBlank,
    PrAddress (..),
    Repo (..),
    Sha (..),
    knownNonBlank,
 )
import Shared.Testlib.Spelled (runId, verbatim)

lower, upper, other, fourth :: ItemId
lower = itemId "lower"
upper = itemId "upper"
other = itemId "other"
fourth = itemId "fourth"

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
prSet = ItemPrSet lower onePr
leftOpenThere = PrLeftOpen lower sha flakyCheck
needsUser = ItemParked lower userStep
failed = ItemParked lower failure
userDid = ItemReleased lower (UserDid (verbatim "done"))
changed = ItemReleased lower (Changed (knownNonBlank "a new brief"))

seenAs :: UnmergedPr -> RoadmapEvent
seenAs = PrSeen lower onePr sha . SeenUnmerged

seenMerged :: RoadmapEvent
seenMerged = PrSeen lower onePr sha Merged

addedUpper, takenOut :: RoadmapEvent
addedUpper = ItemAdded (itemWith Engineer [lower] upper)
takenOut = takenOutOf upper

-- | The upper item started on the branch of the lower one, which has a pull request.
stacked :: [RoadmapEvent]
stacked = [added, prSet, addedUpper, building "one" upper [lower]]

-- | Each has a pull request and is done once merged. The upper item needs only the other one.
chained :: [RoadmapEvent]
chained =
    [ added
    , prSet
    , ItemAdded (itemWith Engineer [lower] other)
    , ItemPrSet other otherPr
    , building "two" other [lower]
    , ItemAdded (itemWith Engineer [other] upper)
    , ItemPrSet upper thirdPr
    , building "three" upper [other]
    ]
        <> map endsAtMerge [lower, other, upper]

otherMerged :: RoadmapEvent
otherMerged = PrSeen other otherPr sha Merged

-- | The code of the lower item is out of this one's branch.
takenOutOf :: ItemId -> RoadmapEvent
takenOutOf item = CodeTakenOut item lower (knownNonBlank "rebased")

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

-- | The roadmap of events that are all accepted.
roadmapOf :: [RoadmapEvent] -> Roadmap
roadmapOf = either (error . show) id . decided

-- | The roadmap of these events, each at its place in the list, or the first refusal.
decided :: [RoadmapEvent] -> Either Refusal Roadmap
decided = replayed decide at emptyRoadmap

-- | This roadmap after the events by this step, each at the line this gives its place.
replayed ::
    (EventRef -> RoadmapEvent -> Roadmap -> Either refusal Roadmap) ->
    (Natural -> EventRef) ->
    Roadmap ->
    [RoadmapEvent] ->
    Either refusal Roadmap
replayed step line begin =
    foldM (\roadmap (n, event) -> step (line n) event roadmap) begin
        . zip [0 ..]

-- | Where the item stands after these events, the named sessions ended so.
standsAs ::
    ItemId -> [(Text, Ended)] -> [RoadmapEvent] -> Either Refusal (Maybe Standing)
standsAs item ends events = (\roadmap -> standing ended roadmap item) <$> decided events
  where
    ended = Map.fromList [(SessionId name, end) | (name, end) <- ends]

allStartsOf :: Roadmap -> ItemId -> [Start]
allStartsOf roadmap item = case progressOf roadmap item of
    Unmerged underway -> allStarts underway.starts
    Landed _ -> []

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

onePr, onePrInCapitals, onePrInOtherRepo, otherPr, thirdPr :: PrAddress
onePr = PrAddress (Repo "acme" "widgets") 1
onePrInCapitals = onePr {repo = Repo "ACME" "Widgets"}
onePrInOtherRepo = onePr {repo = Repo "acme" "gadgets"}
otherPr = onePr {number = 2}
thirdPr = onePr {number = 3}

sha, otherSha :: Sha
sha = Sha "0123456789abcdef0123456789abcdef01234567"
otherSha = Sha "89abcdef0123456789abcdef0123456789abcdef"

-- | A line of this run.
at :: Natural -> EventRef
at = EventRef (runId "20261228-000000-aaaa")
