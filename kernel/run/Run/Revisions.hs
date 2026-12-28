-- | The commits a slice's work lies between, read from the run's log.
module Run.Revisions (revisionsIn) where

import Data.Foldable (toList)
import Facts.Workgraph.Logic.Slice qualified as Slice
import Run.Edits (spanHeads)
import Run.Event (Envelope (..), spansOf)
import Shared.Stored.Id (SliceId)
import Shared.Stored.StepArtifact (Sha)

-- | 'Slice.revisionsIn' of these lines.
revisionsIn :: (Foldable t) => SliceId -> t Envelope -> Maybe (Sha, Sha)
revisionsIn slice logged =
    Slice.revisionsIn
        slice
        (spansOf logged)
        (spanHeads . map (.event) . toList $ logged)
