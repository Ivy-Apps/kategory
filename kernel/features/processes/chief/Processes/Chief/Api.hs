{- | The door of chief: what waits for the user, the pull requests, the agents it
starts, revives and ends, the issues it closes, and the answers it relays.

A name two of its modules share is of one of them here, the only one others use:
'leadOf', 'Revive' and 'Ask' are those of a start, 'Ending' and 'Ended' those of an
archive, 'Row' and 'row' are of the open list, 'Sessions' are those the inbox reads,
'Outcome' is of a pull request, 'ReviewVerdict' of a review of one, 'Verdict' of a
merge and 'Refusal' of a proven answer.

The effects and the workflows are left out, as a door is pure. So are 'Check',
'SplitFault', 'Unusable' and the 'help' of each view, as no one else
uses them.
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
    AdminAsk (..),
    parseOpening,
    startJson,
    admitted,

    -- * Chief archive
    Unlocks (kept, unlock),
    PrState (..),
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
    Mergeable (..),
    Refused (..),
    Verdict (..),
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
    Revival (flow, from, leader, place, successors),
    Ask (..),
    Starting (..),
    Case (..),
    startingJson,
    NewAgent (..),
    Round (..),
    Role (..),
    roleName,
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
    RoundBranches (..),
    takesRound,
    notHeld,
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
    DeadRuns (closable, young),
    DeadOutcome (..),
    DeadRun (named, session),
    deadRuns,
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
    itemsToldTwice,
    runShownFor,
    shownForPr,
    Kind (..),
    kindText,
    shownAs,
    Showing (..),
    openAt,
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
    HeldPr (..),
    Member (..),
    PrClaim (..),
    prKey,
    endClosedIn,
    leaderOf,
    keptLines,

    -- * Open
    Pulls (..),
    reposAsked,
    openRows,
    Row (..),

    -- * Proven answer
    Proven (line, proof),
    Claim (..),
    ClaimedSource (..),
    Picked,
    Refusal (..),
    parsePicked,
    pickedText,
    Evidence (..),
    Searched (..),
    planPath,
    prove,
    launchedBy,

    -- * Pull
    ReviewVerdict (..),
    Mergeability (..),
    Outcome (..),
    RepoFacts (..),
    PullFacts (..),
    Stage (..),
    OpenFacts (..),
    Block (..),
    Opinion (..),
    Said (..),
    lastTouched,
    Reported (..),
    Approver (..),
    parseApprover,
    Gated (..),
    Approvable (branch),
    OwnerAtWork (..),
    Hold (..),
    settle,

    -- * Pull: the open ones
    openPrsQuery,
    parseOpenPrs,

    -- * Pull: the query
    PullsQuery (..),
    pullsQueries,
    parsePulls,

    -- * Pull: the reads
    pullsAsked,
    Replied (..),
    Stands (..),
    replied,
    Pace,
    freshPace,
    pollGap,
    Call (..),
    nextCall,
    answered,
    limitTold,
    nowAndBefore,
    failingSince,
    holdInLogs,
    leadsOf,
    UnreadRoot (run, leads),
    unreadRoot,
    unloggedOn,

    -- * Relayed answer
    Decided (..),
    newestDecided,
    replacedBefore,
    askingOf,
    askerBelow,
    toLog,
    logWith,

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
    actRow,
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
    row,

    -- * Text of a PR
    pullStateText,

    -- * Where a PR stands now, given who may be at work on it
    foundIn,
    settledBy,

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

    -- * Saved events
    Act (..),
    ActCase (..),
    Address (..),
    AnswerBy (..),
    AnswerGiven (..),
    ChiefEvent (..),
    Deed (..),
    Handle (..),
    ItemKey (..),
    Mark (..),
    Receiver (..),
    Recipient (..),
    Shown (..),
    actCase,
    actItems,
    markText,
) where

import Processes.Chief.Data.Derived.LiveSessions (
    Activity (..),
    Listing (..),
    LiveSession (..),
    LiveSessions (..),
 )
import Processes.Chief.Data.Stored.Event (
    Act (..),
    ActCase (..),
    Address (..),
    AnswerBy (..),
    AnswerGiven (..),
    ChiefEvent (..),
    Deed (..),
    Handle (..),
    ItemKey (..),
    Mark (..),
    Receiver (..),
    Recipient (..),
    Shown (..),
    actCase,
    actItems,
    markText,
 )
import Processes.Chief.Logic.Acts (
    answerGiven,
    isRepeat,
    isSendOf,
    toldByCommand,
 )
import Processes.Chief.Logic.ChiefAdmin (
    AdminAsk (..),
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
    PrState (..),
    Scope,
    Unlocks (kept, unlock),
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
    Mergeable (..),
    Refused (..),
    Verdict (..),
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
    Ask (..),
    AtPath (..),
    BranchFound (..),
    Case (..),
    Launched (..),
    NamedRepo (..),
    NewAgent (..),
    NewRefusal (..),
    Placing (..),
    Prompt,
    PromptTooLong (..),
    PullRequest (..),
    Revival (flow, from, leader, place, successors),
    Revive (..),
    ReviveRefusal (..),
    RevivedFrom (..),
    Role (..),
    Round (..),
    RoundBranches (..),
    RoundPlacing (..),
    RoundRefusal (..),
    Starting (..),
    chiefWorktree,
    dropsHolder,
    launchedTo,
    launchesIn,
    leadOf,
    leftoverAt,
    maxPromptBytes,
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
    DeadOutcome (..),
    DeadRun (named, session),
    DeadRuns (closable, young),
    asJudged,
    canRevive,
    closeWhy,
    deadRuns,
    graceText,
    leadsToTell,
    outcomeLine,
 )
import Processes.Chief.Logic.Inbox (
    Facts (..),
    GitHub (..),
    Kind (..),
    PullNow (..),
    Sessions (..),
    Showing (..),
    Unresolved (..),
    answerKeys,
    itemsToldTwice,
    kindText,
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
    PrClaim (..),
    endClosedIn,
    keptLines,
    leaderOf,
    prKey,
 )
import Processes.Chief.Logic.Open (
    Pulls (..),
    Row (..),
    openRows,
    reposAsked,
 )
import Processes.Chief.Logic.ProvenAnswer (
    Claim (..),
    ClaimedSource (..),
    Evidence (..),
    Picked,
    Proven (line, proof),
    Refusal (..),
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
    Mergeability (..),
    OpenFacts (..),
    Opinion (..),
    Outcome (..),
    OwnerAtWork (..),
    PullFacts (..),
    RepoFacts (..),
    Reported (..),
    ReviewVerdict (..),
    Said (..),
    Stage (..),
    lastTouched,
    parseApprover,
    settle,
 )
import Processes.Chief.Logic.Pull.OpenPrs (
    openPrsQuery,
 )
import Processes.Chief.Logic.Pull.Query (
    PullsQuery (..),
    pullsQueries,
 )
import Processes.Chief.Logic.Pull.Reads (
    Call (..),
    Pace,
    Replied (..),
    Stands (..),
    UnreadRoot (leads, run),
    answered,
    failingSince,
    freshPace,
    holdInLogs,
    leadsOf,
    limitTold,
    nextCall,
    nowAndBefore,
    pollGap,
    pullsAsked,
    replied,
    unloggedOn,
 )
import Processes.Chief.Logic.PullNow (foundIn, settledBy)
import Processes.Chief.Logic.RelayedAnswer (
    Decided (..),
    askerBelow,
    askingOf,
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
    mergeRefused,
    mergeRefusedText,
    mergeUnexplained,
    mergedLine,
    wordsText,
 )
import Processes.Chief.View.NotChief (notChief)
import Processes.Chief.View.Open (
    fixes,
    row,
 )
import Processes.Chief.View.Pull.OpenPrs (
    parseOpenPrs,
 )
import Processes.Chief.View.Pull.Query (
    parsePulls,
 )
import Processes.Chief.View.Pull.Reads (
    unreadRoot,
 )
import Processes.Chief.View.PullState (
    pullStateText,
 )
import Processes.Chief.View.RenderActs (actRow)
import Processes.Chief.View.StartRefusal (
    adminRefused,
    launchedItself,
    launchedOtherwise,
    newRefused,
    promptTooLong,
    reviveHelp,
    reviveOnceDead,
    revivedText,
    roundHelp,
    roundRefused,
    startRefused,
 )
