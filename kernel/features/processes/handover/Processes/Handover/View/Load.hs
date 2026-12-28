{- | The items a run's resume packet lists, and the command that loads each:
the one place that spells it.
-}
module Processes.Handover.View.Load (
    ItemRef (..),
    Note (..),
    Span (..),
    itemSeq,
    itemLoad,
    fileLoad,
    storedLoad,
) where

import Data.Text (Text)
import Engine.Graph.Flow (AgentRole)
import Facts.Notes.Api (Instruction)
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (
    FileArtifact (..),
    FileRef (..),
    Uri,
    UrlKind,
    absPathText,
    snapshotted,
    uriText,
 )
import Shared.Stored.Id (EventRef (..), RunId, SpanId (..), eventRefText)
import Shared.Stored.StepArtifact (pathWord)

{- | An item, by the line that names it, with what the packet prints of it.
A file is one item per path: its newest snapshot, so a re-snapshot never
adds a second.
-}
data ItemRef
    = NoteItem Natural Note
    | FileItem Natural FileArtifact
    | UrlItem Natural UrlKind Uri
    | InstructionItem Natural Instruction
    | SpanItem Span
    deriving stock (Eq, Show)

data Note = Note {topic :: Text, text :: Text}
    deriving stock (Eq, Show)

-- | A subagent's span: its role, the seq of the last line that ended it, and its brief and hand-back bytes.
data Span = Span
    {spanId :: SpanId, role :: AgentRole, ended :: Maybe Natural, bytes :: Natural}
    deriving stock (Eq, Show)

-- | The line an item is named by: a span's start.
itemSeq :: ItemRef -> Natural
itemSeq = \case
    NoteItem n _ -> n
    FileItem n _ -> n
    UrlItem n _ _ -> n
    InstructionItem n _ -> n
    SpanItem s -> s.spanId.spanSeq

{- | The command that loads an item: a file whose bytes the run never stored
is read at its path, a URL fetched.
-}
itemLoad :: RunId -> ItemRef -> Text
itemLoad runId = \case
    NoteItem n _ -> storedLoad (EventRef runId n)
    FileItem n file -> fileLoad runId n file
    UrlItem _ _ uri -> uriText uri
    InstructionItem n _ -> storedLoad (EventRef runId n)
    SpanItem s -> storedLoad (EventRef runId s.spanId.spanSeq)

-- | The command that loads a file: its stored bytes, else its path.
fileLoad :: RunId -> Natural -> FileArtifact -> Text
fileLoad runId n file
    | snapshotted file.kind file.ref.size =
        storedLoad (EventRef runId n)
    | otherwise = "read " <> pathWord (absPathText file.ref.path)

-- | The command that prints a stored line or file in full: the one place that spells it.
storedLoad :: EventRef -> Text
storedLoad ref = "state show " <> eventRefText ref
