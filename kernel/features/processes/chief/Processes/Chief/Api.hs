{- | The door of chief: what waits for the user, the pull requests, the agents it
starts, revives and ends, the issues it closes, and the answers it relays.

A name two of its modules share is of one of them here, if others use only that
one: 'leadOf' and 'Revive' are those of a start, 'Ending' and 'Ended' those of an
archive, 'Row' is a row of the open list and 'Sessions' are those the inbox reads.

Left out, as others use it from more than one owner. Import these from their module:

* 'Ask' (ChiefAdmin, ChiefStart), 'Refusal' (ChiefAdmin, ChiefArchive,
  ProvenAnswer), 'Check' (ChiefArchive, Pull) and 'Verdict' (ChiefMerge, Pull)
* the 'Outcome' of DeadRuns: the one here is that of a pull request's check
* types that share a constructor: 'Mergeable' and 'Mergeability', 'Pulls' and
  'SplitFault', 'PrState' and 'PrClaim', and 'Unusable', as the 'Member' here is
  that of Lineage
* 'help' and 'row' of the views

The effects and the workflows are left out too, as a door is pure, and the
saved types, which have their own library.
-}
module Processes.Chief.Api (
    -- * Live sessions
    Listing (..),
    LiveSessions (..),
    LiveSession (..),
    Activity (..),

    -- * Acts
    isRepeat,
    toldByCommand,
    isSendOf,
    answerGiven,

    -- * Chief admin
    parseOpening,
    startJson,
    deploySentence,
    admitted,

    -- * Chief archive
    target,
    endedTarget,
    leadingSession,
    Scope,
    scopeOf,
    treeOf,
    sessionOf,
    closedRoots,
    prsToAsk,
    prStateQuery,
    parsePrState,
    Place (..),
    placesToCheck,
    LocalWork (..),
    Checkout (..),
    gate,
    worded,
    fixLines,
    passJson,
    endLogged,
    Lock (..),
    Use (..),
    sharers,
    unlocks,
    Kept (..),
    Ending (..),
    Ended (..),
    outputLine,

    -- * Chief merge
    Judged (..),
    Commits (..),
    Refused (..),
    verdict,
    verdictOnceLogged,
    Going (..),
    going,
    changedFrom,
    underConflicts,
    worktreesOf,
    changeFile,
    judgedNote,
    Landed (..),
    landed,

    -- * Chief start
    Starting (..),
    Case (..),
    startingJson,
    Building (..),
    buildingEvent,
    buildingOf,
    ItemStart (..),
    StartOn (..),
    NewAgent (..),
    Round (..),
    Role (..),
    roleName,
    Lead,
    leadOf,
    chiefWorktree,
    BranchFound (..),
    Launched (..),
    Placing (..),
    NewRefusal (..),
    placeNew,
    leftoverAt,
    maybeLive,
    launchedTo,
    PullRequest (..),
    prQuery,
    parsePullRequest,
    RoundRefusal (..),
    ofRepository,
    takesRound,
    notHeld,
    epicOpenOn,
    mayHold,
    AtPath (..),
    RoundPlacing (..),
    placeRound,
    Revive (..),
    RevivedFrom (..),
    ReviveRefusal (..),
    revivable,
    unchangedSince,
    reviveRepo,
    dropsHolder,
    Prompt,
    promptText,
    PromptTooLong (..),
    maxPromptBytes,
    newPrompt,
    itemPrompt,
    roundPrompt,
    revivePrompt,

    -- * Close issue
    Closing (issue, reason, why),
    closing,
    Reason (..),
    targetlessName,
    IssueRef (..),
    parseIssueRef,
    issueRefText,
    issueUrl,
    namedIn,
    issueQuery,
    Issue (..),
    IssueId,
    Standing (..),
    parseIssue,
    closeMutation,
    CloseReply (..),
    parseCloseReply,
    commentText,

    -- * Dead runs
    DeadRun (named, session),
    deadRuns,
    leadSessions,
    leadsToTell,
    graceText,
    asJudged,
    closeWhy,
    canRevive,
    outcomeLine,

    -- * Inbox
    Facts (..),
    Sessions (..),
    GitHub (..),
    PullNow (..),
    RoadmapNow (..),
    itemsToldTwice,
    runShownFor,
    shownForPr,
    Kind (..),
    kindText,
    shownAs,
    Showing (..),
    openAt,
    lastRoadmapEvent,
    plansIn,
    printsForChief,
    answerKeys,
    pullKeys,
    runKeys,
    revivedKeys,
    Unresolved (..),
    resolved,

    -- * Lineage
    Lineage (..),
    Member (..),
    HeldPr (..),
    prKey,
    endClosedIn,
    leaderOf,
    keptLines,

    -- * Open
    reposAsked,
    openRows,
    Row (..),

    -- * Proven answer
    Claim (..),
    ClaimedSource (..),
    Picked,
    parsePicked,
    pickedText,
    Evidence (..),
    Searched (..),
    planPath,
    prove,
    launchedBy,

    -- * Pull
    RepoFacts (..),
    PullFacts (..),
    Stage (..),
    OpenFacts (..),
    Mergeability (Conflicted),
    Outcome (Failed, Unfinished),
    Block (..),
    Opinion (..),
    Said (..),
    lastTouched,
    Reported (..),
    Approver (..),
    parseApprover,
    gatesBehindConflict,
    Gated (..),
    Approvable (branch),
    OwnerAtWork (..),
    Hold (..),
    settle,
    seenAs,

    -- * Pull: the open ones
    openPrsQuery,
    parseOpenPrs,

    -- * Pull: the query
    PullsQuery (..),
    pullsQueries,
    PullsReply (..),
    PullAnswer (Told),
    ItemAnswer (..),
    parseItemPulls,
    parsePulls,

    -- * Pull: the reads
    pullsAsked,
    Replied (..),
    Stands (..),
    replied,
    Paces,
    freshPaces,
    pollGap,
    ofRuns,
    ofItems,
    PullList (..),
    TickCall (..),
    tickCall,
    Heard (..),
    listAnswered,
    limitToldBoth,
    ancestryFailed,
    ancestryAnswered,
    ancestryTold,
    nowAndBefore,
    askedSince,
    failingSince,
    holdersOf,
    holdInLogs,
    leadsOf,
    UnreadRoot (run, leads),
    unreadRoot,
    namesPr,
    unloggedOn,

    -- * Relayed answer
    Decided (..),
    newestDecided,
    replacedBefore,
    askingOf,
    askerBelow,
    toLog,
    logWith,
    forwardDue,

    -- * Snapshot
    PullRead (..),
    Found (..),

    -- * Waiting
    Typed (..),
    typedText,
    splitAnswers,
    wholeAnswer,
    leadingQuestion,
    usersPrs,
    readyPrs,
    usersRoots,

    -- * Command
    ChiefStep (..),
    chiefInfo,

    -- * Command: an answer
    Relayed (..),
    AnswerMode (..),
    relayedAnswers,
    provenAnswer,
    provenUsage,

    -- * Text of the acts shown
    actsDone,

    -- * Text of the inbox
    wake,
    handleText,
    answerMessage,

    -- * Text beside an answer
    LaterWords (..),
    laterWords,
    replacedNote,

    -- * Text of the open list
    fixes,

    -- * Text of a PR
    pullStateText,

    -- * Where a PR stands now, given who may be at work on it
    HandedPr (..),
    HandedBy (..),
    foundIn,
    settledBy,
    stateBy,
    stateUnder,

    -- * Chief merge: a change since the approval
    Change (..),

    -- * Chief start: a named repository, and the launches logged
    NamedRepo (..),
    launchesIn,

    -- * What a merge prints, and why it is refused
    mergedLine,
    wordsText,
    mergeRefusedText,
    mergeRefused,
    mergeRefusedWith,
    mergeHeld,
    notHandedOver,
    mergeFailed,
    mergeUnexplained,

    -- * Why git placed no worktree, and the command that does by hand
    branchUnnamed,
    commitUnnamed,
    worktreeFailed,
    gitFailed,

    -- * Why chief starts, revives or logs no agent
    startRefused,
    adminRefused,
    newRefused,
    roundRefused,
    promptTooLong,
    overLimit,
    prUnread,
    maybeHeldText,
    launchedItself,
    launchedOtherwise,
    roundHelp,
    reviveHelp,
    reviveOnceDead,
    revivedText,

    -- * Text of a start
    launchText,
    startText,

    -- * Why a session is not chief, and how it can be
    notChief,

    -- * Text of an archive refused
    archiveRefused,

    -- * Text of an issue refused
    repoNotNamed,

    -- * Text of an item and a message
    itemNamed,
    messageText,
) where

import Processes.Chief.Data.Derived.LiveSessions (
    Activity (..),
    Listing (..),
    LiveSession (..),
    LiveSessions (..),
 )
import Processes.Chief.Logic.Acts (
    answerGiven,
    isRepeat,
    isSendOf,
    toldByCommand,
 )
import Processes.Chief.Logic.ChiefAdmin (
    admitted,
    parseOpening,
 )
import Processes.Chief.Logic.ChiefArchive (
    Checkout (..),
    Ended (..),
    Ending (..),
    Kept (..),
    LocalWork (..),
    Lock (..),
    Place (..),
    Scope,
    Use (..),
    closedRoots,
    endLogged,
    endedTarget,
    fixLines,
    gate,
    leadingSession,
    outputLine,
    placesToCheck,
    prStateQuery,
    prsToAsk,
    scopeOf,
    sessionOf,
    sharers,
    target,
    treeOf,
    unlocks,
    worded,
 )
import Processes.Chief.Logic.ChiefMerge (
    Change (..),
    Commits (..),
    Going (..),
    Judged (..),
    Landed (..),
    Refused (..),
    changeFile,
    changedFrom,
    going,
    judgedNote,
    landed,
    underConflicts,
    verdict,
    verdictOnceLogged,
    worktreesOf,
 )
import Processes.Chief.Logic.ChiefStart (
    AtPath (..),
    BranchFound (..),
    Building (..),
    Case (..),
    ItemStart (..),
    Launched (..),
    Lead,
    NamedRepo (..),
    NewAgent (..),
    NewRefusal (..),
    Placing (..),
    Prompt,
    PromptTooLong (..),
    PullRequest (..),
    Revive (..),
    ReviveRefusal (..),
    RevivedFrom (..),
    Role (..),
    Round (..),
    RoundPlacing (..),
    RoundRefusal (..),
    StartOn (..),
    Starting (..),
    buildingEvent,
    buildingOf,
    chiefWorktree,
    dropsHolder,
    epicOpenOn,
    itemPrompt,
    launchedTo,
    launchesIn,
    leadOf,
    leftoverAt,
    maxPromptBytes,
    mayHold,
    maybeLive,
    newPrompt,
    notHeld,
    ofRepository,
    placeNew,
    placeRound,
    prQuery,
    promptText,
    revivable,
    revivePrompt,
    reviveRepo,
    roleName,
    roundPrompt,
    takesRound,
    unchangedSince,
 )
import Processes.Chief.Logic.CloseIssue (
    CloseReply (..),
    Closing (issue, reason, why),
    Issue (..),
    IssueId,
    IssueRef (..),
    Reason (..),
    Standing (..),
    closeMutation,
    closing,
    commentText,
    issueQuery,
    issueRefText,
    issueUrl,
    namedIn,
    parseIssueRef,
    targetlessName,
 )
import Processes.Chief.Logic.DeadRuns (
    DeadRun (named, session),
    asJudged,
    canRevive,
    closeWhy,
    deadRuns,
    graceText,
    leadSessions,
    leadsToTell,
    outcomeLine,
 )
import Processes.Chief.Logic.Inbox (
    Facts (..),
    GitHub (..),
    Kind (..),
    PullNow (..),
    RoadmapNow (..),
    Sessions (..),
    Showing (..),
    Unresolved (..),
    answerKeys,
    itemsToldTwice,
    kindText,
    lastRoadmapEvent,
    openAt,
    plansIn,
    printsForChief,
    pullKeys,
    resolved,
    revivedKeys,
    runKeys,
    runShownFor,
    shownAs,
    shownForPr,
 )
import Processes.Chief.Logic.Lineage (
    HeldPr (..),
    Lineage (..),
    Member (..),
    endClosedIn,
    keptLines,
    leaderOf,
    prKey,
 )
import Processes.Chief.Logic.Open (
    Row (..),
    openRows,
    reposAsked,
 )
import Processes.Chief.Logic.ProvenAnswer (
    Claim (..),
    ClaimedSource (..),
    Evidence (..),
    Picked,
    Searched (..),
    launchedBy,
    parsePicked,
    pickedText,
    planPath,
    prove,
 )
import Processes.Chief.Logic.Pull (
    Approvable (branch),
    Approver (..),
    Block (..),
    Gated (..),
    Hold (..),
    Mergeability (Conflicted),
    OpenFacts (..),
    Opinion (..),
    Outcome (Failed, Unfinished),
    OwnerAtWork (..),
    PullFacts (..),
    RepoFacts (..),
    Reported (..),
    Said (..),
    Stage (..),
    gatesBehindConflict,
    lastTouched,
    parseApprover,
    seenAs,
    settle,
 )
import Processes.Chief.Logic.Pull.OpenPrs (
    openPrsQuery,
 )
import Processes.Chief.Logic.Pull.Query (
    ItemAnswer (..),
    PullAnswer (Told),
    PullsQuery (..),
    PullsReply (..),
    pullsQueries,
 )
import Processes.Chief.Logic.Pull.Reads (
    Heard (..),
    Paces,
    PullList (..),
    Replied (..),
    Stands (..),
    TickCall (..),
    UnreadRoot (leads, run),
    ancestryAnswered,
    ancestryFailed,
    ancestryTold,
    askedSince,
    failingSince,
    freshPaces,
    holdInLogs,
    holdersOf,
    leadsOf,
    limitToldBoth,
    listAnswered,
    namesPr,
    nowAndBefore,
    ofItems,
    ofRuns,
    pollGap,
    pullsAsked,
    replied,
    tickCall,
    unloggedOn,
 )
import Processes.Chief.Logic.PullNow (
    HandedBy (..),
    HandedPr (..),
    foundIn,
    settledBy,
    stateBy,
    stateUnder,
 )
import Processes.Chief.Logic.RelayedAnswer (
    Decided (..),
    askerBelow,
    askingOf,
    forwardDue,
    logWith,
    newestDecided,
    replacedBefore,
    toLog,
 )
import Processes.Chief.Logic.Snapshot (
    Found (..),
    PullRead (..),
 )
import Processes.Chief.Logic.Waiting (
    Typed (..),
    leadingQuestion,
    readyPrs,
    splitAnswers,
    typedText,
    usersPrs,
    usersRoots,
    wholeAnswer,
 )
import Processes.Chief.View.Acts (
    actsDone,
 )
import Processes.Chief.View.ChiefAdmin (
    deploySentence,
    startJson,
 )
import Processes.Chief.View.ChiefArchive (
    archiveRefused,
    parsePrState,
    passJson,
 )
import Processes.Chief.View.ChiefStart (
    launchText,
    parsePullRequest,
    startText,
    startingJson,
 )
import Processes.Chief.View.CloseIssue (
    parseCloseReply,
    parseIssue,
    repoNotNamed,
 )
import Processes.Chief.View.Command (
    ChiefStep (..),
    chiefInfo,
 )
import Processes.Chief.View.Command.Answer (
    AnswerMode (..),
    Relayed (..),
    provenAnswer,
    provenUsage,
    relayedAnswers,
 )
import Processes.Chief.View.GitRefusal (
    branchUnnamed,
    commitUnnamed,
    gitFailed,
    worktreeFailed,
 )
import Processes.Chief.View.Inbox (
    answerMessage,
    handleText,
    itemNamed,
    messageText,
    wake,
 )
import Processes.Chief.View.LaterWords (
    LaterWords (..),
    laterWords,
    replacedNote,
 )
import Processes.Chief.View.MergeText (
    mergeFailed,
    mergeHeld,
    mergeRefused,
    mergeRefusedText,
    mergeRefusedWith,
    mergeUnexplained,
    mergedLine,
    notHandedOver,
    wordsText,
 )
import Processes.Chief.View.NotChief (notChief)
import Processes.Chief.View.Open (
    fixes,
 )
import Processes.Chief.View.Pull.OpenPrs (
    parseOpenPrs,
 )
import Processes.Chief.View.Pull.Query (
    parseItemPulls,
    parsePulls,
 )
import Processes.Chief.View.Pull.Reads (
    unreadRoot,
 )
import Processes.Chief.View.PullState (
    pullStateText,
 )
import Processes.Chief.View.StartRefusal (
    adminRefused,
    launchedItself,
    launchedOtherwise,
    maybeHeldText,
    newRefused,
    overLimit,
    prUnread,
    promptTooLong,
    reviveHelp,
    reviveOnceDead,
    revivedText,
    roundHelp,
    roundRefused,
    startRefused,
 )
