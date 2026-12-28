-- | What a run logs of its requirements.
module Facts.Requirements.Data.Stored.Event (
    RequirementEvent (..),
    requirementEventType,
) where

import Data.Text (Text)
import Facts.Requirements.Data.Stored.Requirement (Requirement)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.StepArtifact (NonBlank)

data RequirementEvent
    = {- | A requirement joins the run under the id the kernel allocated it
      (@state requirement add@), at its first version.
      -}
      RequirementAdded RequirementId Requirement
    | -- | A live requirement's text from here on, its next version (@state requirement change@).
      RequirementChanged RequirementId NonBlank
    | -- | The requirement leaves the run: a tombstone, its id never used again.
      RequirementDropped RequirementId
    deriving stock (Eq, Show)

-- | An event's type, as the log names it.
requirementEventType :: RequirementEvent -> Text
requirementEventType = \case
    RequirementAdded _ _ -> "requirement_added"
    RequirementChanged _ _ -> "requirement_changed"
    RequirementDropped _ -> "requirement_dropped"
