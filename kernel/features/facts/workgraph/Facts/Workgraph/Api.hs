{- | The door of the work graph: the tasks, the slices, the epics and the child
runs, where each stands, and the steps that build them.

A name two of its modules share is of one of them here: 'kind', 'Refusal' and
the constructor 'Merged' are the task's, so 'Epic' comes without its constructors.
-}
module Facts.Workgraph.Api (
    -- * Events
    WorkgraphEvent (..),
    workgraphEventType,
    prStates,
    sliceEndingText,
    taskStateArgs,
    taskStateKind,
    taskStateName,
    workgraphEventData,
    workgraphEventReaders,

    -- * EpicMove
    EpicMove (..),

    -- * Slice
    Slice (..),
    SliceEnding (..),
    SliceJob (..),
    SliceMove (..),

    -- * Build
    BuildStep (..),
    Outcome (..),
    Sing (..),

    -- * Fan
    Awaited (..),
    FanStep,
    awaitedNamed,
    awaitsSlices,
    breakdownName,
    engineers,
    fanNamed,
    fanOf,
    fanOuts,
    fixer,
    fixers,
    implementer,
    implementers,
    mergeName,
    researcher,
    reviewAgents,
    reviewLead,
    verifiers,

    -- * Evolve
    basesOf,
    built,
    drawsSlices,
    endsWork,
    fanOutcome,
    startsRound,

    -- * TaskState
    DepsEdit (..),
    TaskState (..),

    -- * Epic
    Epic,
    OpenEpic (..),
    ReadyEpic (..),
    allMerged,
    epicBranch,
    epicMoved,
    epicPr,
    epicRepo,
    opened,
    stageName,

    -- * Slice
    Count (..),
    Sending (..),
    SliceWork,
    Spent (..),
    Standing (..),
    briefHead,
    briefLine,
    briefSlice,
    briefVersion,
    briefedAt,
    dropCommand,
    handbackMissing,
    liveFixes,
    liveVersion,
    parseVersion,
    revisionsIn,
    roleOf,
    sliceAdded,
    sliceChanged,
    sliceDropped,
    sliceHolds,
    sliceKind,
    sliceMoved,
    sliceText,
    sliceWorked,
    standing,
    worktreeOf,

    -- * Slices, as text
    atSlicesLine,
    capSpentText,
    closedOn,
    drawnSliceLine,
    sliceLine,

    -- * A task, as text
    agentLost,
    orphanedText,
    recordTask,
    taskLine,

    -- * The run's work, as text
    briefWith,
    sliceHead,
    childRuns,
    epicRow,
    epics,
    heldWakes,
    owedMerges,
    tasks,

    -- * Task
    Adding (..),
    Notes (..),
    Refusal (..),
    TaskWork,
    actedOn,
    added,
    addedTo,
    agreed,
    allParked,
    broken,
    changed,
    childRef,
    childTask,
    childTaskId,
    ciAwaited,
    closed,
    dropped,
    finishedPrs,
    gone,
    handedBack,
    headed,
    held,
    holds,
    importantLines,
    kind,
    lookupTask,
    mergesAwaited,
    moved,
    prWord,
    pullRequest,
    rebased,
    resumed,
    rounds,
    saidPr,
    spawned,
    spawning,
    statePr,
    taskRef,
    unmerged,
    unnamed,

    -- * Commands
    EpicEdit (..),
    Retrial (..),
    Retrying (..),
    SliceEdit (..),
    TaskEdit (..),
    epicInfo,
    fixSliceAddUsage,
    goneCommand,
    recordGone,
    retryInfo,
    sliceAddUsage,
    sliceInfo,
    taskInfo,
    taskNamed,

    -- * Refusals
    explainEpic,
    explainSlice,
    explainTask,
    noSlice,

    -- * A slice's move, as text
    sliceMoveText,
) where

import Facts.Workgraph.Data.Derived.Epic (Epic, OpenEpic (..), ReadyEpic (..))
import Facts.Workgraph.Data.Derived.SliceWork (
    Count (..),
    Sending (..),
    SliceWork,
    Spent (..),
    Standing (..),
 )
import Facts.Workgraph.Data.Derived.TaskWork (Notes (..), TaskWork)
import Facts.Workgraph.Data.Stored.Codec (
    prStates,
    sliceEndingText,
    taskStateArgs,
    taskStateKind,
    taskStateName,
    workgraphEventData,
    workgraphEventReaders,
 )
import Facts.Workgraph.Data.Stored.EpicMove (EpicMove (..))
import Facts.Workgraph.Data.Stored.Event (
    WorkgraphEvent (..),
    workgraphEventType,
 )
import Facts.Workgraph.Data.Stored.Slice (
    Slice (..),
    SliceEnding (..),
    SliceJob (..),
    SliceMove (..),
 )
import Facts.Workgraph.Data.Stored.Step.Build (
    BuildStep (..),
    Outcome (..),
    Sing (..),
 )
import Facts.Workgraph.Data.Stored.Step.Fan (
    Awaited (..),
    FanStep,
    Outcome (..),
    Sing (..),
    awaitedNamed,
    awaitsSlices,
    breakdownName,
    engineers,
    fanNamed,
    fanOf,
    fanOuts,
    fixer,
    fixers,
    implementer,
    implementers,
    mergeName,
    researcher,
    reviewAgents,
    reviewLead,
    verifiers,
 )
import Facts.Workgraph.Data.Stored.TaskState (DepsEdit (..), TaskState (..))
import Facts.Workgraph.Logic.Epic (
    allMerged,
    epicBranch,
    epicMoved,
    epicPr,
    epicRepo,
    opened,
    stageName,
 )
import Facts.Workgraph.Logic.Evolve (
    basesOf,
    built,
    drawsSlices,
    endsWork,
    fanOutcome,
    startsRound,
 )
import Facts.Workgraph.Logic.Slice (
    briefHead,
    briefLine,
    briefSlice,
    briefVersion,
    briefedAt,
    dropCommand,
    handbackMissing,
    liveFixes,
    liveVersion,
    parseVersion,
    revisionsIn,
    roleOf,
    sliceAdded,
    sliceChanged,
    sliceDropped,
    sliceHolds,
    sliceKind,
    sliceMoved,
    sliceText,
    sliceWorked,
    standing,
    worktreeOf,
 )
import Facts.Workgraph.Logic.Task (
    Adding (..),
    Refusal (..),
    actedOn,
    added,
    addedTo,
    agreed,
    allParked,
    broken,
    changed,
    childRef,
    childTask,
    childTaskId,
    ciAwaited,
    closed,
    dropped,
    finishedPrs,
    gone,
    handedBack,
    headed,
    held,
    holds,
    importantLines,
    kind,
    lookupTask,
    mergesAwaited,
    moved,
    prWord,
    pullRequest,
    rebased,
    resumed,
    rounds,
    saidPr,
    spawned,
    spawning,
    statePr,
    taskRef,
    unmerged,
    unnamed,
 )
import Facts.Workgraph.View.Brief (briefWith, sliceHead)
import Facts.Workgraph.View.Command (
    EpicEdit (..),
    Retrial (..),
    Retrying (..),
    SliceEdit (..),
    TaskEdit (..),
    epicInfo,
    retryInfo,
    sliceInfo,
    taskInfo,
    taskNamed,
 )
import Facts.Workgraph.View.FixLines (
    fixSliceAddUsage,
    goneCommand,
    recordGone,
    sliceAddUsage,
 )
import Facts.Workgraph.View.Lines (
    childRuns,
    epicRow,
    epics,
    heldWakes,
    owedMerges,
    tasks,
 )
import Facts.Workgraph.View.Refusal (
    explainEpic,
    explainSlice,
    explainTask,
    noSlice,
 )
import Facts.Workgraph.View.Slices (
    atSlicesLine,
    capSpentText,
    closedOn,
    drawnSliceLine,
    sliceLine,
    sliceMoveText,
 )
import Facts.Workgraph.View.Tasks (
    agentLost,
    orphanedText,
    recordTask,
    taskLine,
 )
