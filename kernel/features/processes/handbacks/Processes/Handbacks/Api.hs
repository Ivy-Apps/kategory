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
    LoggedLine (..),
    Need (..),
    Token (..),
    Typed (..),
    UnloggedLine (..),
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
