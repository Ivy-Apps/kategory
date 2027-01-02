{- | The door of the notes: what a run keeps in mind beside its work, namely its
notes, its artifacts, its stopgaps and what the user told it to keep to.
-}
module Facts.Notes.Api (
    -- * Events
    NoteEvent (..),
    Retier (..),
    RankedBy (..),
    Message (..),
    MessageId (..),
    Fact (..),
    Origin (..),
    Piece (..),
    pieceText,
    Cited (..),
    LineSpan,
    lineSpan,
    firstLine,
    lastLine,
    noteEventType,
    noteEventData,
    noteEventReaders,

    -- * Report
    reportFacts,

    -- * Instruction
    About (..),
    Instruction (..),
    InstructionKind (..),
    instructionKindText,
    aboutText,
    instructionLine,
    editLine,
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
    Memory (..),
    Item (..),
    Captured (..),
    Place (..),
    tiers,
    tierAt,
    standingUnder,
    unsorted,
    Reading (..),
    reading,
    readText,
    standing,
    linked,
    rest,
    Movable (..),
    Bound (..),
    Refusal (..),
    NoMerge (..),
    tiersFor,
    itemBound,
    movable,
    onReplay,
    decide,
    evolve,
    decided,
    autonomousNow,
    besidesMode,

    -- * Refusal
    ijsonRefusalText,
    noActiveInstruction,
    tierRefused,
    mergeRefused,

    -- * Artifact
    locatedArtifact,
    artifactLine,

    -- * Commands
    NewNote (..),
    noteInfo,
    retierInfo,
    RegisterAt (..),
    Location (..),
    artifactInfo,

    -- * Tidy
    Choice (..),
    BadLine (..),
    Tidied (..),
    parseTidy,
    parseArguments,
    choiceText,
    hereDocument,
) where

import Facts.Notes.Data.Derived.State (
    Bound (..),
    Captured (..),
    Item (..),
    Memory (..),
    Movable (..),
    NoMerge (..),
    Notes (..),
    Place (..),
    Refusal (..),
    Stopgap (..),
 )
import Facts.Notes.Data.Derived.Tidy (
    BadLine (..),
    Choice (..),
    Tidied (..),
 )
import Facts.Notes.Data.Stored.Codec (noteEventData, noteEventReaders)
import Facts.Notes.Data.Stored.Event (NoteEvent (..), noteEventType)
import Facts.Notes.Data.Stored.Fact (
    Cited (..),
    Fact (..),
    LineSpan,
    Origin (..),
    Piece (..),
    firstLine,
    lastLine,
    lineSpan,
    pieceText,
 )
import Facts.Notes.Data.Stored.Instruction (
    About (..),
    Instruction (..),
    InstructionKind (..),
    instructionKindText,
 )
import Facts.Notes.Data.Stored.Message (Message (..), MessageId (..))
import Facts.Notes.Data.Stored.Retier (RankedBy (..), Retier (..))
import Facts.Notes.Data.Stored.Stopgap (
    StopgapAt (..),
    parseStopgapKey,
    stopgapKeyRule,
    stopgapKeyText,
 )
import Facts.Notes.Logic.Decide (decide)
import Facts.Notes.Logic.Evolve (decided, evolve)
import Facts.Notes.Logic.Mode (autonomousNow, besidesMode)
import Facts.Notes.Logic.Places (
    linked,
    rest,
    standingUnder,
    tierAt,
    tiers,
    unsorted,
 )
import Facts.Notes.Logic.Reading (Reading (..), readText, reading, standing)
import Facts.Notes.Logic.Report (reportFacts)
import Facts.Notes.Logic.Tiers (itemBound, movable, onReplay, tiersFor)
import Facts.Notes.View.Command (
    Location (..),
    NewNote (..),
    RegisterAt (..),
    artifactInfo,
    locatedArtifact,
    noteInfo,
    retierInfo,
 )
import Facts.Notes.View.Lines (
    aboutText,
    artifactLine,
    editLine,
    instructionLine,
    instructions,
    stopgaps,
 )
import Facts.Notes.View.Refusal (
    ijsonRefusalText,
    mergeRefused,
    noActiveInstruction,
    tierRefused,
 )
import Facts.Notes.View.Tidy (
    choiceText,
    hereDocument,
    parseArguments,
    parseTidy,
 )
