{- | The door of the handover: when a lead hands its run on, what it must finish
first, what it may move out of the core, how its successor starts, and the
packet that successor reads, page by page.
-}
module Processes.Handover.Api (
    -- * Handover
    Handover (..),

    -- * Self-resume
    SelfResume (..),
    SpawnRefusal (..),
    selfResumeLine,
    selfResumeType,
    Tokens (..),
    Successor (..),
    Launch (..),

    -- * Relay
    Relay (..),
    relay,
    Ending (..),
    launchLine,
    endingCommand,
    relayLogged,
    predecessorEnded,
    EndWait (..),
    endWaitName,
    endWaitHolds,
    origin,
    restarts,
    maxRestarts,
    handoverCommand,

    -- * Session title
    Title,
    parseTitle,
    titleRule,
    titleText,
    sessionTitle,
    engineerDir,

    -- * Drain
    Drain (..),
    AtWork (..),
    draining,
    Mode (..),
    Handing (..),
    modeOf,
    DrainPace (..),
    drainPace,
    paceOf,
    spawnMode,
    Owing (..),
    owing,
    Held (..),
    heldRefusal,
    spawnRefusal,
    spawnsInHandover,
    spawnHeldText,
    unadmittedText,
    drainRule,
    drainFact,
    drainFix,

    -- * Child leads
    childLeadsAtWork,
    childLeadTasks,
    childLeadRoom,

    -- * Context limits
    Limits (..),
    ContextLimits (..),
    limitsFor,
    flowLimits,
    Crossing (..),
    crossings,
    reached,
    crossedStep,
    crossingText,
    contextLine,

    -- * Packet
    Item (..),
    Cost (..),
    Digest (..),
    Freshness (..),
    cost,
    textCost,
    fileCost,
    costTokens,
    bigCutoff,
    big,
    tokensText,
    index,
    fixedBy,
    Words (..),
    Rank (..),
    standsIn,
    coreTokens,
    digestLabel,
    coreItems,
    unsortedItems,
    mergedRows,
    usefulTier,
    archiveTier,
    loadingRule,
    handover,
    itemName,
    shortName,
    costText,

    -- * The list before a handover
    Leaving (..),
    LeavingRow (..),
    LastCommand (..),
    leavingList,
    newestOnes,

    -- * What loads an item
    ItemRef (..),
    Note (..),
    Span (..),
    itemSeq,
    itemLoad,
    fileLoad,

    -- * Pages
    Page (..),
    PageNo (..),
    Bytes (..),
    pageLimit,
    widest,
    pages,
    pageAt,
    pageText,
    Place (..),
    placeOf,
    Cursor (..),
    LogPoint (..),
    cursorText,
    parseCursor,
    atCursor,
    resumeCommand,
    pagedBy,
    resumePages,

    -- * Takeover
    Handout (..),
    Takeover (..),
    PageDue (..),
    Taking (..),
    takeoverOf,
    taking,
    lastTaker,
    due,
    Around (..),
    takeoverPages,
    pageNumbered,
    handoutOf,
    initText,
    readText,
    nextText,

    -- * A session's start
    sessionStartLines,

    -- * Commands
    HandingOver (..),
    Review (..),
    handoverInfo,
    RelayAsk (..),
    LaunchSite (..),
    relayInfo,

    -- * A tasked child's handover on its way to its parent
    GoneUp (..),

    -- * How often a relay polls
    relayPoll,

    -- * What a relay prints
    relayOutcome,

    -- * Why a handover is refused, with its fix
    stillAtWork,
) where

import Processes.Handover.Data.Derived.Drain (
    AtWork (..),
    Drain (..),
    DrainPace (..),
    Handing (..),
    Held (..),
    Mode (..),
    Owing (..),
 )
import Processes.Handover.Data.Derived.GoneUp (GoneUp (..))
import Processes.Handover.Data.Derived.Packet (
    Cost (..),
    Digest (..),
    Freshness (..),
    Item (..),
    ItemRef (..),
    Note (..),
    Span (..),
    costTokens,
    itemSeq,
 )
import Processes.Handover.Data.Derived.Relay (
    EndWait (..),
    Ending (..),
    Relay (..),
    endWaitName,
 )
import Processes.Handover.Data.Derived.Takeover (
    PageDue (..),
    Takeover (..),
    Taking (..),
 )
import Processes.Handover.Data.Stored.Handout (Handout (..))
import Processes.Handover.Data.Stored.Handover (Handover (..))
import Processes.Handover.Data.Stored.SelfResume (
    Launch (..),
    SelfResume (..),
    SpawnRefusal (..),
    Successor (..),
    Tokens (..),
    selfResumeLine,
    selfResumeType,
 )
import Processes.Handover.Logic.Context (
    Crossing (..),
    Limits (..),
    crossedStep,
    crossings,
    reached,
 )
import Processes.Handover.Logic.Drain (drainPace, modeOf, paceOf, spawnMode)
import Processes.Handover.Logic.Handout (due, lastTaker, takeoverOf, taking)
import Processes.Handover.Logic.Marks (draining, restarts)
import Processes.Handover.Logic.Packet (
    big,
    bigCutoff,
    coreTokens,
    cost,
    digestLabel,
    fileCost,
    fixedBy,
    index,
    textCost,
 )
import Processes.Handover.Logic.Relay (
    endWaitHolds,
    maxRestarts,
    origin,
    predecessorEnded,
    relay,
    relayLogged,
    relayPoll,
 )
import Processes.Handover.Logic.Repeated (Rank (..), Words (..), standsIn)
import Processes.Handover.Logic.Spawn (
    childLeadRoom,
    childLeadTasks,
    childLeadsAtWork,
    heldRefusal,
    owing,
    spawnRefusal,
    spawnsInHandover,
 )
import Processes.Handover.Logic.Title (
    Title,
    engineerDir,
    parseTitle,
    sessionTitle,
    titleRule,
    titleText,
 )
import Processes.Handover.View.Command (
    HandingOver (..),
    LaunchSite (..),
    RelayAsk (..),
    Review (..),
    handoverInfo,
    relayInfo,
 )
import Processes.Handover.View.Context (
    ContextLimits (..),
    contextLine,
    flowLimits,
    limitsFor,
    tokensText,
 )
import Processes.Handover.View.Drain (
    crossingText,
    drainFact,
    drainFix,
    drainRule,
    handoverCommand,
    spawnHeldText,
    unadmittedText,
 )
import Processes.Handover.View.Leaving (
    LastCommand (..),
    Leaving (..),
    LeavingRow (..),
    leavingList,
    newestOnes,
 )
import Processes.Handover.View.Load (fileLoad, itemLoad)
import Processes.Handover.View.Packet (
    archiveTier,
    coreItems,
    costText,
    handover,
    itemName,
    loadingRule,
    mergedRows,
    shortName,
    unsortedItems,
    usefulTier,
 )
import Processes.Handover.View.Page (
    Bytes (..),
    Cursor (..),
    LogPoint (..),
    Page (..),
    PageNo (..),
    Place (..),
    atCursor,
    cursorText,
    pageAt,
    pageLimit,
    pageText,
    pagedBy,
    pages,
    parseCursor,
    placeOf,
    resumeCommand,
    resumePages,
    widest,
 )
import Processes.Handover.View.Refusal (stillAtWork)
import Processes.Handover.View.Relay (endingCommand, launchLine, relayOutcome)
import Processes.Handover.View.SessionStart (sessionStartLines)
import Processes.Handover.View.Takeover (
    Around (..),
    handoutOf,
    initText,
    nextText,
    pageNumbered,
    readText,
    takeoverPages,
 )
