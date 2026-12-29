-- | What a start tells its agent, and what a write that GitHub did not do tells chief.
module Processes.RoadmapStart.View.Words (
    startLines,
    StartBrief (..),
    itemNames,
    notDoneText,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Time (NominalDiffTime, UTCTime)
import Facts.Roadmap.Api (
    ClosedBase (..),
    HeldWhy (..),
    Hold (..),
    ItemId,
    Obstacle (..),
    itemIdText,
 )
import Processes.RoadmapStart.Logic.Gate (Cause (..), Lead (..))
import Shared.Github.Answer (
    NoWord (..),
    NotDone (..),
    hintOf,
    leastWait,
    serverWait,
 )
import Shared.Github.Rest (RestResponse (..))
import Shared.Show (onOneLine, spanText)
import Shared.Stored.HttpStatus (HttpStatus (statusCode))
import Shared.Stored.StepArtifact (
    Branch,
    PrAddress,
    Sha,
    branchText,
    epicNameText,
    nonBlankText,
    prUrl,
    shaText,
    shellWord,
    urlText,
 )
import Shared.Stored.Words (tshow)

-- | What the start prompt says beside its command, its notes and its stored brief.
data StartBrief = StartBrief
    { conflicts :: [Sha]
    -- ^ The heads GitHub did not merge in, in order: the first conflicts.
    , pr :: PrAddress
    , branch :: Branch
    -- ^ The pull request's own.
    , cause :: Cause
    , lead :: Lead
    }

-- | The prompt's lines, in order. A conflict comes first.
startLines :: StartBrief -> [Text]
startLines brief =
    conflictLine brief.conflicts
        <> [pullLine brief.branch]
        <> causeLine brief.cause
        <> ruleLines
        <> leadLines brief.pr brief.branch brief.lead
        <> ["Once the work is done, mark the PR ready and stop there, chief merges it."]

conflictLine :: [Sha] -> [Text]
conflictLine = \case
    [] -> []
    heads@(first : _) ->
        [ "GitHub could not merge "
            <> shaText first
            <> " into your branch: it conflicts. After the pull below, merge these in yourself, in this order: "
            <> commaed (map shaText heads)
            <> ". For each: git fetch origin <sha>, then git merge <sha>."
        ]

-- | It names the branch, as a clone that fetches main alone pulls nothing without it, and still exits 0.
pullLine :: Branch -> Text
pullLine branch =
    "Commit what is here, then git pull --no-rebase origin "
        <> shellWord (branchText branch)
        <> ". Never reset, rebase or force push."

-- | Why an item that was started before gets an agent again.
causeLine :: Cause -> [Text]
causeLine = \case
    FirstStart -> []
    EndedEarly ->
        [ "You take over: an earlier agent ended before the PR was finished. Go on from what the branch holds."
        ]
    HeldBack (BaseClosed lowers) ->
        [ again $
            "your branch holds the code of items that were closed or dropped: "
                <> itemNames (closedItem <$> lowers)
                <> ". Take that code out."
        ]
    HeldBack (MergeHeld (NeedsNotMerged lowers)) ->
        [ again $
            "the PR waits for these items to merge: "
                <> itemNames lowers
                <> ". See on the PR what is left to do."
        ]
    HeldBack (MergeHeld (LacksHeads lowers)) ->
        [ again $
            "the branch lacked the last commits of these merged items: "
                <> itemNames lowers
                <> ". Check that your work still fits them."
        ]
    KeptOpen why -> [again $ "chief left the finished PR open: " <> nonBlankText why]
    Obstructed obstacle -> [again (obstacleText obstacle)]
  where
    again why = "This item was started before. Why again: " <> why
    closedItem = \case
        DirectBase item -> item
        InheritedBase item -> item

obstacleText :: Obstacle -> Text
obstacleText = \case
    NotApproved -> "the PR is not approved. See on the PR what is left to do."
    ChangesRequested -> "a review asks for changes on the PR."
    Commented -> "the PR has review comments to answer."
    Conflicting -> "the PR conflicted with main."
    Blocked -> "GitHub blocks the PR's merge. Find out why."
    OtherBase -> "the PR was not to the default branch."
    AgentAtWork ->
        "an agent was at work on the PR, and it ended. Go on from what the branch holds."

-- | The Rules lines of the chief skill's @references/launch.md@, word for word.
ruleLines :: [Text]
ruleLines =
    [ "The user runs this work through chief, another session. Answers recorded in your run count: one marked as the user's is the user's own, given to chief; one marked as chief's is allowed by the user. An answer marked as the user's confirms your plan. So does one marked as chief's: it rests on a permission of the user's. When chief messages you that an answer is recorded, run state show, act on it, then state next."
    , "Log every question, the plan confirmation included, with state ask."
    , "Keep both changes. Where only one can stay, follow the user's intent. Where that is unclear, ask with state ask --kind Design."
    ]

leadLines :: PrAddress -> Branch -> Lead -> [Text]
leadLines pr branch = \case
    LeadsPr -> []
    LeadsEpic epic ->
        [ "This work is the epic "
            <> epicNameText epic
            <> ". It has its branch, "
            <> branchText branch
            <> ", and its draft PR, "
            <> urlText (prUrl pr)
            <> ": keep both and make no others."
        ]

itemNames :: NonEmpty ItemId -> Text
itemNames = commaed . map itemIdText . toList

-- | Why GitHub did not do a write, as of now, and when to run the command again.
notDoneText :: UTCTime -> NotDone -> Text
notDoneText now = \case
    RateLimited hint ->
        "GitHub limits how fast we write. "
            <> waitThenRerun (fromMaybe leastWait (serverWait now hint))
    Unknown noWord ->
        "GitHub did not say whether the write is done. "
            <> maybe
                "Run the same command again."
                waitThenRerun
                (serverWait now (hintOf noWord))
            <> " Why: "
            <> noWordText noWord
    Failed response ->
        "GitHub refused the write: " <> responseText response

noWordText :: NoWord -> Text
noWordText = \case
    TimedOut -> "no reply in time"
    GhFailed why -> onOneLine why
    ServerFailed response -> responseText response

-- | The status, and the body on one line where there is one.
responseText :: RestResponse -> Text
responseText response =
    Text.intercalate ": " . filter (not . Text.null) $
        [ "HTTP " <> tshow response.status.statusCode
        , onOneLine (decodeUtf8Lenient response.body)
        ]

-- | The wait in whole minutes, rounded up: a rerun that comes early is refused again.
waitThenRerun :: NominalDiffTime -> Text
waitThenRerun wait =
    "Wait at least "
        <> spanText (60 * fromInteger minutes)
        <> ", then run the same command again."
  where
    minutes = max 1 (ceiling (wait / 60))

commaed :: [Text] -> Text
commaed = Text.intercalate ", "
