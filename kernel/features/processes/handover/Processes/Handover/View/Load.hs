-- | The command that loads each item of a run's resume packet: the one place that spells it.
module Processes.Handover.View.Load (
    itemLoad,
    fileLoad,
    storedLoad,
) where

import Data.Text (Text)
import Numeric.Natural (Natural)
import Processes.Handover.Data.Derived.Packet (ItemRef (..), Span (..))
import Shared.Stored.Artifact (
    FileArtifact (..),
    FileRef (..),
    absPathText,
    snapshotted,
    uriText,
 )
import Shared.Stored.Id (EventRef (..), RunId, SpanId (..), eventRefText)
import Shared.Stored.StepArtifact (pathWord)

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
