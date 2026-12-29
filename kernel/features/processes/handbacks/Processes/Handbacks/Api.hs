{- | The door of the hand-backs: a worker's message read, what the run records
of it, and how a review reviewer's attempt settles.
-}
module Processes.Handbacks.Api (
    -- * Hand-back
    Handback (..),
    Token (..),
    Need (..),
    parseHandback,
    handoverHandback,
    touchesText,
    messageGaps,
    messageGapLines,

    -- * Line 1
    lineOneWord,
    tokenPayload,
    tokenLine,
    stopLine,
    handbackEnding,
    handbackWord,

    -- * Refusal
    Refusal (..),
    RefusalCase (..),
    refusalCase,
    refusalCaseText,
    refusalText,
    areaNames,
    tokenWords,

    -- * What the run records
    Typed (..),
    typeHandback,
    typeDirectHandback,
    childOver,
    childGone,
    stepHere,
    awaitedStep,
    stepArea,

    -- * A reviewer's attempt
    AttemptCtx,
    attemptCtx,
    Settled (..),
    settleAttempt,
    citedPlaces,
    kernelDrop,
    Checked (..),
    settleVerdicts,
    verdictsOf,

    -- * Who reads the files left unread
    Cover (..),
    Continuing,
    continuing,
    cover,

    -- * Commands
    HandedBack (..),
    Worked (..),
    handbackInfo,
    failedPipe,
) where

import Processes.Handbacks.Data.Derived.Attempt (
    AttemptCtx,
    Checked (..),
    Continuing,
    Cover (..),
    Settled (..),
 )
import Processes.Handbacks.Data.Derived.Handback (
    Handback (..),
    Need (..),
    Token (..),
    Typed (..),
 )
import Processes.Handbacks.Data.Stored.Refusal (
    Refusal (..),
    RefusalCase (..),
    refusalCase,
    refusalCaseText,
 )
import Processes.Handbacks.Logic.Attempt (
    attemptCtx,
    citedPlaces,
    continuing,
    cover,
    kernelDrop,
    settleAttempt,
    settleVerdicts,
    verdictsOf,
 )
import Processes.Handbacks.Logic.Child (
    childGone,
    childOver,
    typeDirectHandback,
 )
import Processes.Handbacks.Logic.Handback (
    handoverHandback,
    lineOneWord,
    messageGapLines,
    messageGaps,
    parseHandback,
    tokenPayload,
    touchesText,
 )
import Processes.Handbacks.Logic.Refusal (areaNames, refusalText, tokenWords)
import Processes.Handbacks.Logic.Step (awaitedStep, stepArea, stepHere)
import Processes.Handbacks.Logic.TokenLine (
    handbackEnding,
    handbackWord,
    stopLine,
    tokenLine,
 )
import Processes.Handbacks.Logic.Typing (typeHandback)
import Processes.Handbacks.View.Command (
    HandedBack (..),
    Worked (..),
    handbackInfo,
 )
import Processes.Handbacks.View.Lines (failedPipe)
