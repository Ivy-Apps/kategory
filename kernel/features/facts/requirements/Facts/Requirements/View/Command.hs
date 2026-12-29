-- | The arguments that name requirements, read.
module Facts.Requirements.View.Command (
    requirementGroup,
    requirementVerdict,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Shared.ArgumentText (known)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.RequirementId qualified as Requirement (parseRequirementId)
import Shared.Stored.StepArtifact (Judgement, judgementText)

-- | A group's requirement ids, joined by commas.
requirementGroup :: Text -> Either Text (NonEmpty RequirementId)
requirementGroup raw =
    traverse
        (known "requirement id" Requirement.parseRequirementId)
        (Text.splitOn "," raw)
        >>= maybe (Left "a requirement group names one id at least") Right
            . NonEmpty.nonEmpty

-- | @R1=met@, as @--verdict@ takes it.
requirementVerdict :: Text -> Either Text (RequirementId, Judgement)
requirementVerdict raw = case Text.breakOn "=" raw of
    (requirement, judgement)
        | Just rid <- Requirement.parseRequirementId requirement
        , Just j <- Text.stripPrefix "=" judgement ->
            (rid,) <$> known "verdict" (parseByName judgementText) j
    _ -> Left (raw <> " is not R<number>=<verdict>")
