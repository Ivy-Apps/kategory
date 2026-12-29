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
    LoggedLine (..),
    loggedLines,
    lineEvent,
    UnloggedLine (..),
    unloggedLines,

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

    -- * What a hand-back needs read ahead
    ReadAhead (..),

    -- * What was read ahead, and what a verifier tells
    sectionsAhead,
    verifierTold,

    -- * How a hand-back ends its agent's span
    endingOf,
    tokenOf,
    endedWithHandback,

    -- * A hand-back piped in
    PipedIn (..),

    -- * Why a hand-back records nothing or a line of it logs nothing, with the fix
    unloggedText,
    handbackFailure,

    -- * A child run's hand-back on its way up
    Up (..),
) where

import Processes.Handbacks.Data.Derived.Attempt (
    AttemptCtx,
    Checked (..),
    Continuing,
    Cover (..),
    ReadAhead (..),
    Settled (..),
 )
import Processes.Handbacks.Data.Derived.Handback (
    Handback (..),
    LoggedLine (..),
    Need (..),
    Token (..),
    Typed (..),
    UnloggedLine (..),
 )
import Processes.Handbacks.Data.Derived.Up (Up (..))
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
    sectionsAhead,
    settleAttempt,
    settleVerdicts,
    verdictsOf,
    verifierTold,
 )
import Processes.Handbacks.Logic.Child (
    childGone,
    childOver,
    typeDirectHandback,
 )
import Processes.Handbacks.Logic.Ending (endedWithHandback, endingOf, tokenOf)
import Processes.Handbacks.Logic.Handback (
    handoverHandback,
    lineEvent,
    lineOneWord,
    loggedLines,
    parseHandback,
    tokenPayload,
    touchesText,
    unloggedLines,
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
    PipedIn (..),
    Worked (..),
    handbackInfo,
 )
import Processes.Handbacks.View.FixLines (failedPipe)
import Processes.Handbacks.View.Refusal (handbackFailure, unloggedText)
