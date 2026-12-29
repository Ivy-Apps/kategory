{- | The door of the notes: what a run keeps in mind beside its work, namely its
notes, its artifacts, its stopgaps and what the user told it to keep to.
-}
module Facts.Notes.Api (
    -- * Events
    NoteEvent (..),
    noteEventType,
    noteEventData,
    noteEventReaders,

    -- * Instruction
    About (..),
    Instruction (..),
    InstructionKind (..),
    instructionKindText,
    instructionLine,
    instructions,

    -- * Stopgap
    Stopgap (..),
    StopgapAt (..),
    parseStopgapKey,
    stopgapKeyRule,
    stopgapKeyText,
    stopgaps,

    -- * The run's notes
    Notes (..),
    Refusal (..),
    decide,
    evolve,
    autonomousNow,
    besidesMode,

    -- * Refusal
    ijsonRefusalText,
    noActiveInstruction,

    -- * Artifact
    locatedArtifact,
    artifactLine,

    -- * Commands
    NewNote (..),
    noteInfo,
    retierInfo,
    ArtifactAsk (..),
    Location (..),
    artifactInfo,
) where

import Facts.Notes.Data.Derived.State (
    Notes (..),
    Refusal (..),
    Stopgap (..),
 )
import Facts.Notes.Data.Stored.Codec (noteEventData, noteEventReaders)
import Facts.Notes.Data.Stored.Event (NoteEvent (..), noteEventType)
import Facts.Notes.Data.Stored.Instruction (
    About (..),
    Instruction (..),
    InstructionKind (..),
    instructionKindText,
 )
import Facts.Notes.Data.Stored.Stopgap (
    StopgapAt (..),
    parseStopgapKey,
    stopgapKeyRule,
    stopgapKeyText,
 )
import Facts.Notes.Logic.Decide (decide)
import Facts.Notes.Logic.Evolve (evolve)
import Facts.Notes.Logic.Mode (autonomousNow, besidesMode)
import Facts.Notes.View.Command (
    ArtifactAsk (..),
    Location (..),
    NewNote (..),
    artifactInfo,
    locatedArtifact,
    noteInfo,
    retierInfo,
 )
import Facts.Notes.View.Lines (
    artifactLine,
    instructionLine,
    instructions,
    stopgaps,
 )
import Facts.Notes.View.Refusal (ijsonRefusalText, noActiveInstruction)
