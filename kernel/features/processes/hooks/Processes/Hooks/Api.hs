{- | The door of the hooks: what a hook call says, what it asks the kernel to do,
the binding that ties a session to its run, the reply, and the listener's port.
-}
module Processes.Hooks.Api (
    -- * Hook
    HookName (..),
    hookName,
    hookPurpose,
    HookEvent (..),
    parseHookEvent,
    hookSources,

    -- * Call
    Call (..),
    Caller (..),
    callOf,
    ToolCallId (..),
    Origin (..),
    Earlier (..),
    Spawn (..),
    Agent (..),
    Opened (..),
    sessionOf,
    initSession,
    awaitsTakeOver,

    -- * Blocked call
    Bound (..),
    denialRun,
    isLead,
    Denial (..),
    DeniedCall (..),
    Denier (..),
    GuardName (..),
    RuleName (..),
    ToolName (..),
    Verdict (..),

    -- * Want
    Job (..),
    Want (..),
    Called (..),
    Bind (..),
    Begin (..),
    End (..),
    Send (..),
    Requests (..),
    wants,
    keyOf,
    spawnedBegin,
    wantRun,
    aboutRun,
    aboutKnown,

    -- * Lead skill
    LeadSkill (..),
    Typed (..),
    typedOf,
    leadSkill,
    leadSkillName,
    flowSkill,
    resumePrompt,

    -- * Gate
    Gate (..),
    HandbackVerdict (..),
    handbackVerdict,
    silent,
    offAdvice,

    -- * Run
    Delivery (..),
    delivery,
    ParentChild (..),
    followedAt,
    runsNoStep,
    atWork,
    spawnedAt,
    opensChild,
    spanOfCall,
    spanStartOf,
    restartOf,
    restartAtBind,
    drainOf,
    loggedAlready,
    messageSource,

    -- * Event source
    lineSource,
    factSource,
    unheldLines,
    spanStartedSource,
    spanContinuedSource,
    spanEndedSource,
    spanReplacedSource,
    spanBoundSource,
    sliceSentSource,
    sliceStoppedSource,
    selfResumeSource,
    elsewhere,
    unsaved,
    plannedSource,
    observedSource,
    observedInputSources,
    archivedInput,
    chiefSentSource,
    handbackRefusedSource,
    agentEndedSource,
    agentReturnedSource,
    goneSource,
    handedUpSources,
    answeredDownSource,
    parkedDownSource,
    childSpawnedSource,
    childReopenedSource,

    -- * Reply
    Reply (..),
    replyOf,
    toldOf,
    encodeReply,

    -- * Answer
    Answer (..),
    answerText,
    mapSaid,

    -- * What the hooks record, as text
    hookLines,

    -- * Binding
    runLines,
    bindingIn,
    Slot,
    slotOf,
    SpanLink (..),
    spanLinkIn,
    renderSpanLink,
    renderModel,
    modelIn,
    slottedAgents,
    Lookup (..),
    resolve,

    -- * Binding file
    storeRoot,
    sessionDir,
    bindingFile,
    stashFile,
    stopFile,
    spanFile,
    leadFile,
    ledFile,
    goalFile,
    modelFile,
    savedFile,

    -- * Listener port
    Port,
    portText,
    defaultPort,
    parsePort,
    portRangeText,

    -- * Commands
    hookInfo,
    listenerInfo,

    -- * What a hook told
    HookSpawn (..),
    GrownContext (..),
    HookHandback (..),

    -- * What a spawn asks and logs
    spawnCallOf,
    verifierUnbriefed,
    reviewerSlot,
    reviewerUnplanned,
    reviewerSpent,
    spanStarted,
    spanIn,

    -- * A slice's worker sent or stopped
    sliceSent,
    sliceHalted,

    -- * A stop and its hand-back
    HandbackSpan (..),
    spanEnd,
    handbackAsked,
    stopTold,

    -- * Spans bound to others
    boundToOthers,

    -- * Observation
    ErrorKind (..),
    FlagName (..),
    InputRepair (..),
    Observation (..),
    Quiet (..),
    SessionEndReason (..),
    WakeDecision (..),
    observationLine,
    observationType,
) where

import Processes.Hooks.Data.Derived.Call (
    Agent (..),
    Call (..),
    Caller (..),
    Earlier (..),
    Opened (..),
    Origin (..),
 )
import Processes.Hooks.Data.Derived.Event (
    HookEvent (..),
    Requests (..),
    callOf,
 )
import Processes.Hooks.Data.Derived.HookName (
    HookName (..),
    hookName,
    hookPurpose,
 )
import Processes.Hooks.Data.Derived.Job (
    Begin (..),
    Bind (..),
    Called (..),
    End (..),
    Gate (..),
    GrownContext (..),
    HookHandback (..),
    HookSpawn (..),
    Job (..),
    LeadSkill (..),
    Send (..),
    Spawn (..),
    Typed (..),
    Want (..),
 )
import Processes.Hooks.Data.Derived.Port (
    Port,
    defaultPort,
    parsePort,
    portRangeText,
    portText,
 )
import Processes.Hooks.Data.Stored.Denial (
    Denial (..),
    DeniedCall (..),
    Denier (..),
    GuardName (..),
    RuleName (..),
    ToolCallId (..),
    ToolName (..),
    Verdict (..),
 )
import Processes.Hooks.Data.Stored.Observation (
    ErrorKind (..),
    FlagName (..),
    InputRepair (..),
    Observation (..),
    Quiet (..),
    SessionEndReason (..),
    WakeDecision (..),
    observationLine,
    observationType,
 )
import Processes.Hooks.Logic.Binding (
    Lookup (..),
    Slot,
    SpanLink (..),
    bindingFile,
    bindingIn,
    boundToOthers,
    goalFile,
    keyOf,
    leadFile,
    ledFile,
    modelFile,
    renderSpanLink,
    resolve,
    runLines,
    savedFile,
    sessionDir,
    slotOf,
    slottedAgents,
    spanFile,
    spanLinkIn,
    stashFile,
    stopFile,
    storeRoot,
 )
import Processes.Hooks.Logic.Denied (Bound (..), denialRun)
import Processes.Hooks.Logic.Handback (
    Delivery (..),
    HandbackSpan (..),
    HandbackVerdict (..),
    delivery,
    followedAt,
    handbackAsked,
    handbackVerdict,
    spanEnd,
    stopTold,
    wantRun,
 )
import Processes.Hooks.Logic.Hook (wants)
import Processes.Hooks.Logic.LeadSkill (
    flowSkill,
    leadSkill,
    leadSkillName,
    resumePrompt,
    typedOf,
 )
import Processes.Hooks.Logic.Role (
    isLead,
    runsNoStep,
    spawnedBegin,
 )
import Processes.Hooks.Logic.Said (elsewhere, unsaved)
import Processes.Hooks.Logic.Session (
    atWork,
    awaitsTakeOver,
    drainOf,
    initSession,
    restartAtBind,
    restartOf,
    sessionOf,
    silent,
 )
import Processes.Hooks.Logic.Slice (sliceHalted, sliceSent)
import Processes.Hooks.Logic.Source (
    ParentChild (..),
    agentEndedSource,
    agentReturnedSource,
    answeredDownSource,
    archivedInput,
    chiefSentSource,
    childReopenedSource,
    childSpawnedSource,
    factSource,
    goneSource,
    handbackRefusedSource,
    handedUpSources,
    hookSources,
    lineSource,
    loggedAlready,
    messageSource,
    observedInputSources,
    observedSource,
    parkedDownSource,
    plannedSource,
    selfResumeSource,
    sliceSentSource,
    sliceStoppedSource,
    spanBoundSource,
    spanContinuedSource,
    spanEndedSource,
    spanOfCall,
    spanReplacedSource,
    spanStartedSource,
    unheldLines,
 )
import Processes.Hooks.Logic.Spawn (
    offAdvice,
    opensChild,
    reviewerSlot,
    reviewerSpent,
    reviewerUnplanned,
    spanIn,
    spanStartOf,
    spanStarted,
    spawnCallOf,
    spawnedAt,
    verifierUnbriefed,
 )
import Processes.Hooks.View.Command (hookInfo, listenerInfo)
import Processes.Hooks.View.Event (modelIn, parseHookEvent, renderModel)
import Processes.Hooks.View.Recorded (hookLines)
import Processes.Hooks.View.Reply (
    Answer (..),
    Reply (..),
    aboutKnown,
    aboutRun,
    answerText,
    encodeReply,
    mapSaid,
    replyOf,
    toldOf,
 )
