{- | Where each item stands, in words: chief's hub with the next step of each
item, the list any run shows its user, and the one line the watch prints of an
item. One function words them all.
-}
module Processes.RoadmapCommands.View.Standing (
    MergeGo (..),
    hubLines,
    listLines,
    nextStepOf,
    stoppedText,
    retryText,
) where

import Data.List.NonEmpty (NonEmpty (..), groupAllWith)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Api
import Numeric.Natural (Natural)
import Processes.RoadmapCommands.Logic.Ended
import Processes.RoadmapCommands.View.Command
import Processes.RoadmapCommands.View.Taken (parkText)
import Shared.Show (onOneLine)
import Shared.Stored.Id (SessionId)
import Shared.Stored.StepArtifact (nonBlankText, prUrl, shaText, urlText)
import Shared.Stored.Words (tshow)

-- | Who gives a ready pull request its go to merge.
data MergeGo
    = -- | The approver, on GitHub.
      ByApprover
    | -- | The user, by their word to chief: no approver is set up.
      ByUsersWord
    deriving stock (Bounded, Enum, Eq, Show)

{- | Chief's hub: the mode, how many items stand where, and each item that is
not done with its next step. Beside the roadmap it takes what is known of the
sessions of its starts, and the line that switched the autonomous mode on, if it
is on.
-}
hubLines ::
    MergeGo -> Roadmap -> Map SessionId StartSession -> Maybe Natural -> [Text]
hubLines go roadmap starts mode =
    foldMap (const ["mode: autonomous", "  read references/autonomous.md"]) mode
        <> [ "roadmap: " <> Text.intercalate ", " (map counted (reverse groups))
           | not (null groups)
           ]
        <> foldMap (foldMap itemLines) groups
  where
    groups = groupAllWith ((.status) . snd) (wordedItems go roadmap starts)
    counted group =
        tshow (length group) <> " " <> statusText (snd (NonEmpty.head group)).status
    itemLines (item, words') = case words'.status of
        Finished -> []
        ToMerge -> shown
        DeployAsked -> shown
        ToDeploy -> shown
        ToStart -> shown
        ToRestart -> shown
        NoRunYet -> shown
        ToDraft -> shown
        OnHold -> shown
        Stuck -> shown
        UnderReview -> shown
        InWork -> shown
        NotYet -> shown
      where
        shown =
            (statusText words'.status <> ": " <> itemIdText item.id)
                : map indented (words'.facts <> words'.next)

-- | The roadmap in its order, for a user to read: no command, as only chief acts on them.
listLines :: Roadmap -> Map SessionId StartSession -> [Text]
-- 'ByApprover' changes nothing here: only a next step tells it, and none is shown.
listLines roadmap starts = case wordedItems ByApprover roadmap starts of
    [] -> ["the roadmap has no items"]
    worded' -> foldMap itemLines worded'
  where
    itemLines (item, words') =
        (itemIdText item.id <> ": " <> statusText words'.status)
            : map
                indented
                ( words'.facts
                    <> ["needs: " <> names item.after | not (Set.null item.after)]
                    <> foldMap (pure . ("pull request: " <>) . urlText . prUrl) item.pr
                )

-- | What the hub says of this item and what chief does next, on one line. Empty for one the roadmap does not have.
nextStepOf :: MergeGo -> Roadmap -> Map SessionId StartSession -> ItemId -> Text
nextStepOf go roadmap starts item =
    Text.replace ":; " ": " . Text.intercalate "; " $
        foldMap
            (\(_, words') -> words'.facts <> words'.next)
            (filter ((== item) . (.id) . fst) (wordedItems go roadmap starts))

wordedItems ::
    MergeGo -> Roadmap -> Map SessionId StartSession -> [(Item, Words)]
wordedItems go roadmap starts =
    [ ( item
      , worded
            go
            roadmap
            (unproven ended (withNoRun starts) (progressOf roadmap item.id))
            item
            stands
      )
    | (item, stands) <- standings ended roadmap
    ]
  where
    ended = endedStarts starts

{- | The sessions that may have died unseen, where no other one is at work: none
opened a run, and none is proven dead.
-}
unproven :: Map SessionId Ended -> Set SessionId -> Progress -> [SessionId]
unproven ended noRun = \case
    Landed _ -> []
    Unmerged underway ->
        let goingOn =
                [ start.session
                | start <- allStarts underway.starts
                , start.session `Map.notMember` ended
                ]
         in if all (`Set.member` noRun) goingOn then goingOn else []

data Words = Words
    { status :: Status
    , facts :: [Text]
    , next :: [Text]
    -- ^ What chief does now, for its hub alone.
    }

-- | The groups of the hub, in its order: a merge comes before any start, as it can change what a start builds on.
data Status
    = ToMerge
    | DeployAsked
    | ToDeploy
    | ToStart
    | ToRestart
    | NoRunYet
    | ToDraft
    | OnHold
    | Stuck
    | UnderReview
    | InWork
    | NotYet
    | Finished
    deriving stock (Eq, Ord)

statusText :: Status -> Text
statusText = \case
    ToMerge -> "merge first"
    DeployAsked -> "deploying"
    ToDeploy -> "deploy due"
    ToStart -> "ready"
    ToRestart -> "stopped"
    NoRunYet -> "started"
    ToDraft -> "no draft PR"
    OnHold -> "held"
    Stuck -> "parked"
    UnderReview -> "in review"
    InWork -> "building"
    NotYet -> "waiting"
    Finished -> "merged"

-- | The sessions are those of the item that may have died unseen.
worded :: MergeGo -> Roadmap -> [SessionId] -> Item -> Standing -> Words
worded go roadmap sessions item = \case
    Done -> Words Finished ["it is live" | item.until == UntilLive] []
    Deploying ->
        Words
            DeployAsked
            ["its deploy was asked for already"]
            [ "look at the result, never ask again"
            , "it is live: " <> onRoadmap (DeployIsLive item.id)
            , "it failed: " <> onRoadmap (ParkAsFailed item.id)
            ]
    DeployDue ->
        Words
            ToDeploy
            ["it merged, and is not live yet"]
            ["log it before you deploy: " <> onRoadmap (RequestDeploy item.id)]
    Parked stopped -> parkedWords roadmap item stopped
    Held (BaseClosed closed) worker ->
        Words OnHold (map closedText (NonEmpty.toList closed) <> idle worker) $
            waysOut roadmap item closed
    Held (MergeHeld why) worker ->
        let (fact, next) = heldWords roadmap item why
         in Words OnHold (fact : idle worker) [next]
    InReview review worker -> reviewWords go review worker
    MergeFirst ->
        -- Only a sighting of its pull request leads here, so it has one.
        Words ToMerge [] (foldMap (pure . chiefText . MergePr) item.pr)
    NoDraftPr ->
        Words
            ToDraft
            []
            [ onRoadmap (OpenDraft item.id)
            , thenAsk
            ]
    Building (Idle base) ->
        Words ToRestart ["its agent ended, and the work is not finished"] $ case base of
            OnBranchesOf lowers ->
                "start it again, " <> baseText lowers <> ":" : [chiefText (StartItem item.id)]
            WaitsFor lowers -> ["no start yet: it starts again after " <> names lowers]
    Building AtWork
        | null sessions -> Words InWork [] [nothingNow]
        | otherwise ->
            Words
                NoRunYet
                ["its agent opened no run yet"]
                ( map (("is it alive: " <>) . chiefText . AskAlive) sessions
                    <> ["only if exit 1 proves it dead: " <> chiefText (StartItem item.id)]
                )
    Waiting needed -> Words NotYet ["waits for " <> names needed] [nothingNow]
    Ready lowers -> Words ToStart [baseText lowers] [chiefText (StartItem item.id)]

baseText :: Set ItemId -> Text
baseText lowers
    | Set.null lowers = "on main"
    | otherwise = "on the branches of " <> names lowers

{- | Never that it needs a start: a round or a revive is no start of the
roadmap, so one may be at work even here.
-}
idle :: Worker -> [Text]
idle = \case
    AtWork -> []
    Idle _ -> ["no agent started for it is at work"]

parkedWords :: Roadmap -> Item -> Stopped -> Words
parkedWords roadmap item stopped = Words Stuck [stoppedText stopped] $ case stopped of
    ByUserStep _ ->
        [deployFirst | deployOpen]
            <> ["once the user says it is done: " <> retryText item.id stopped]
    ByFailure _ -> case progress of
        Unmerged underway ->
            retry : startAnew (isNothing item.pr || seenClosed underway) item.id
        Landed landing -> case landing.deploy of
            Live ->
                ["it is live, only the park is left: " <> retryText item.id stopped]
            NotRequested -> deployAgain
            Requested -> deployAgain
  where
    progress = progressOf roadmap item.id
    -- A park voids a deploy request, so no fact tells whether one runs.
    deployOpen = case progress of
        Unmerged _ -> False
        Landed landing -> landing.deploy /= Live
    deployFirst = "it merged: look at the result of its deploy first"
    retry = "once what stopped it changed: " <> retryText item.id stopped
    deployAgain =
        [ deployFirst
        , retry
        , "then deploy again, logged before: " <> onRoadmap (RequestDeploy item.id)
        ]

-- | What parks an item, on one line.
stoppedText :: Stopped -> Text
stoppedText = \case
    ByUserStep step -> onOneLine (parkText (NeedsUser step))
    ByFailure (SaidFailed why) -> onOneLine (parkText (Failed why))
    ByFailure ClosedUnmerged -> "failed: its pull request was closed without a merge"
    ByFailure OutOfStarts ->
        "failed: too many starts ended with no finished pull request, a change gives one more"

-- | The command that ends this park of the item, once its cause is gone.
retryText :: ItemId -> Stopped -> Text
retryText item =
    onRoadmap . \case
        ByUserStep _ -> RetryAsUserDid item
        ByFailure _ -> RetryAsChanged item

-- | After a retry. One that also takes the item off its closed pull request leaves it without a draft.
startAnew :: Bool -> ItemId -> [Text]
startAnew needsDraft item =
    ["then open a new draft: " <> onRoadmap (OpenDraft item) | needsDraft]
        <> [thenAsk]

-- | Never the start itself: the item may be at work, wait, or merge first.
thenAsk :: Text
thenAsk = "then state next says whether it can start"

heldWords :: Roadmap -> Item -> HeldWhy -> (Text, Text)
heldWords roadmap item = \case
    NeedsNotMerged lowers -> ("merges after " <> names lowers, nothingNow)
    LacksHeads lowers ->
        ( "its branch lacks the final head of " <> names lowers
        , "its agent merges in "
            <> Text.intercalate ", " (map headOf (NonEmpty.toList lowers))
            <> ", then main"
        )
  where
    headOf lower =
        itemIdText lower
            <> foldMap ((" at " <>) . shaText) (Map.lookup lower (finalHeads roadmap item.id))

closedText :: ClosedBase -> Text
closedText = \case
    DirectBase lower -> itemIdText lower <> " was closed without a merge" <> inBranch
    InheritedBase lower -> itemIdText lower <> " was closed or dropped without a merge" <> inBranch
  where
    inBranch = ", and its code is in the branch"

{- | A link to a closed base leaves with its code. So the needs that stay are
without each closed base before too: run in order, no command puts one back.
-}
waysOut :: Roadmap -> Item -> NonEmpty ClosedBase -> [Text]
waysOut roadmap item closed =
    concat (zipWith wayOut (NonEmpty.toList closed) needsLeft)
        <> ["take code out in this order" | length closed > 1]
  where
    needsLeft = NonEmpty.tail (NonEmpty.scanl without item.after closed)
    without needs = \case
        DirectBase lower -> Set.delete lower needs
        InheritedBase _ -> needs
    wayOut base needs = case base of
        DirectBase lower ->
            ( "build "
                <> itemIdText lower
                <> " again: "
                <> onRoadmap (NonEmpty.head (retries lower))
            )
                : map (("then " <>) . onRoadmap) (NonEmpty.tail (retries lower))
                    <> startAnew True lower
                    <> ["or " <> codeOut lower [AfterAll (Known needs)]]
        InheritedBase lower -> [codeOut lower []]
    codeOut lower flags =
        "its agent takes the code of "
            <> itemIdText lower
            <> " out, then: "
            <> onRoadmap (ChangeItem item.id (TookOut lower :| flags))
    -- No change is taken while a step of the user is open.
    retries lower = case openPark (progressOf roadmap lower) of
        Just (NeedsUser _) -> RetryAsUserDid lower :| [RetryAsChanged lower]
        Just (Failed _) -> pure (RetryAsChanged lower)
        Nothing -> pure (RetryAsChanged lower)

reviewWords :: MergeGo -> Review -> Worker -> Words
reviewWords go review worker = case review of
    Checking -> said "its checks run" nothingNow
    OpenAsLeft why ->
        said ("left open at this head: " <> onOneLine (nonBlankText why)) nothingNow
    MergeBlocked obstacle -> case obstacle of
        NotApproved -> said "it is not approved" $ case go of
            ByApprover -> "leave it open"
            ByUsersWord ->
                "no approver is set up: merge it as references/pull-requests.md, No approver, says"
        Blocked -> said "GitHub blocks its merge" "leave it open"
        ChangesRequested -> said "a review asks for changes" "its agent answers the review"
        Commented -> said "a review has comments" "its agent answers the review"
        Conflicting -> said "it conflicts with main" "its agent merges main in"
        OtherBase -> said "its base is not main" "it cannot merge until its base is main"
        -- That agent may be one of a round: no word that none is at work.
        AgentAtWork -> Words UnderReview ["an agent is at work on it"] ["wait for that agent"]
  where
    said fact next = Words UnderReview (fact : idle worker) [next]

nothingNow :: Text
nothingNow = "nothing to do now"

onRoadmap :: RoadmapCommand -> Text
onRoadmap = chiefText . OnRoadmap

indented :: Text -> Text
indented = ("  " <>)
