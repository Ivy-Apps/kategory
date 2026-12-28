-- | The door of the notes: their events, and how the log holds them.
module Facts.Notes.Api (
    NoteEvent (..),
    noteEventType,
    noteEventData,
    noteEventReaders,
) where

import Facts.Notes.Data.Stored.Codec (noteEventData, noteEventReaders)
import Facts.Notes.Data.Stored.Event (NoteEvent (..), noteEventType)
