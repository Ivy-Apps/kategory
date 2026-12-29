-- | The door of the notes: their events, and what an instruction holds.
module Facts.Notes.Api (
    NoteEvent (..),
    noteEventType,
    About (..),
    Instruction (..),
    InstructionKind (..),
    instructionKindText,
) where

import Facts.Notes.Data.Stored.Event (NoteEvent (..), noteEventType)
import Facts.Notes.Data.Stored.Instruction (
    About (..),
    Instruction (..),
    InstructionKind (..),
    instructionKindText,
 )
