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

    -- * Stopgap
    Stopgap (..),
    StopgapAt (..),
    parseStopgapKey,
    stopgapKeyRule,
    stopgapKeyText,
) where

import Facts.Notes.Data.Stored.Codec (noteEventData, noteEventReaders)
import Facts.Notes.Data.Stored.Event (NoteEvent (..), noteEventType)
import Facts.Notes.Data.Stored.Instruction (
    About (..),
    Instruction (..),
    InstructionKind (..),
    instructionKindText,
 )
import Facts.Notes.Data.Stored.Stopgap (
    Stopgap (..),
    StopgapAt (..),
    parseStopgapKey,
    stopgapKeyRule,
    stopgapKeyText,
 )
