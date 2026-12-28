-- | The door of the notes: their events, and the instructions they hold.
module Facts.Notes.Api (
    NoteEvent (..),
    noteEventType,
    Instruction (..),
    InstructionKind (..),
) where

import Facts.Notes.Data.Stored.Event (NoteEvent (..), noteEventType)
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (..),
 )
