{- | The door of the handover: when a lead hands its run on, what it must finish
first, how its successor starts, and the packet that successor reads.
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
    relayBase,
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
    ItemRef (..),
    Note (..),
    Span (..),
    Cost (..),
    Digest (..),
    Freshness (..),
    itemSeq,
    cost,
    textCost,
    fileCost,
    utf8Bytes,
    costTokens,
    bigCutoff,
    coreBudget,
    big,
    tokensText,
    index,
    coreTokens,
    overBudget,
    digestLabel,
    coreTier,
    usefulTier,
    archiveTier,
    loadingRule,
    itemLoad,
    handover,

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
    unreviewed,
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
import Processes.Handover.Logic.Marks (draining, restarts)
import Processes.Handover.Logic.Packet (
    big,
    bigCutoff,
    coreBudget,
    coreTokens,
    cost,
    digestLabel,
    fileCost,
    index,
    overBudget,
    textCost,
    utf8Bytes,
 )
import Processes.Handover.Logic.Relay (
    endWaitHolds,
    maxRestarts,
    origin,
    predecessorEnded,
    relay,
    relayBase,
    relayLogged,
    relayPoll,
 )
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
import Processes.Handover.View.Packet (
    archiveTier,
    coreTier,
    handover,
    itemLoad,
    loadingRule,
    usefulTier,
 )
import Processes.Handover.View.Refusal (stillAtWork, unreviewed)
import Processes.Handover.View.Relay (endingCommand, launchLine, relayOutcome)
