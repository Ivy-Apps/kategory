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
    ToolCallId,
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
    drainOf,
    loggedAlready,

    -- * Event source
    lineSource,
    unheldLines,
    spanStartedSource,
    spanContinuedSource,
    spanEndedSource,
    spanReplacedSource,
    spanBoundSource,
    sliceSentSource,
    sliceStoppedSource,
    selfResumeSource,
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

    -- * Binding
    renderBinding,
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

    -- * Listener port
    Port,
    portText,
    defaultPort,
    parsePort,
    portRangeText,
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
import Processes.Hooks.Data.Stored.Denial (ToolCallId)
import Processes.Hooks.Logic.Binding (
    Lookup (..),
    Slot,
    SpanLink (..),
    bindingFile,
    bindingIn,
    goalFile,
    keyOf,
    leadFile,
    ledFile,
    modelFile,
    renderBinding,
    renderSpanLink,
    resolve,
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
    HandbackVerdict (..),
    delivery,
    followedAt,
    handbackVerdict,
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
import Processes.Hooks.Logic.Session (
    atWork,
    awaitsTakeOver,
    drainOf,
    initSession,
    restartOf,
    sessionOf,
    silent,
 )
import Processes.Hooks.Logic.Source (
    ParentChild (..),
    agentEndedSource,
    agentReturnedSource,
    answeredDownSource,
    archivedInput,
    chiefSentSource,
    childReopenedSource,
    childSpawnedSource,
    goneSource,
    handbackRefusedSource,
    handedUpSources,
    hookSources,
    lineSource,
    loggedAlready,
    observedInputSources,
    observedSource,
    parkedDownSource,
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
    spanStartOf,
    spawnedAt,
 )
import Processes.Hooks.View.Event (modelIn, parseHookEvent, renderModel)
import Processes.Hooks.View.Reply (
    Reply (..),
    aboutKnown,
    aboutRun,
    encodeReply,
    replyOf,
    toldOf,
 )
