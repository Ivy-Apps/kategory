-- | How the log writes the requirements' events and reads them back.
module Facts.Requirements.Data.Stored.Codec (
    requirementEventData,
    requirementEventReaders,
) where

import Data.Aeson (Object, (.:), (.=))
import Data.Aeson.Types (Parser, Series)
import Data.Text (Text)
import Facts.Requirements.Data.Stored.Event (RequirementEvent (..))
import Facts.Requirements.Data.Stored.Requirement qualified as Requirement
import Shared.Stored.Codec (nonBlankAt, requirementIdAt, requirementIdData)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.StepArtifact (named)
import Shared.Stored.StepArtifact qualified as Artifact

requirementEventData :: RequirementEvent -> Series
requirementEventData = \case
    RequirementAdded rid requirement ->
        requirementIdData rid
            <> "source" .= Requirement.sourceText requirement.source
            <> "text" .= Artifact.nonBlankText requirement.text
    RequirementChanged rid text ->
        requirementIdData rid <> "text" .= Artifact.nonBlankText text
    RequirementDropped rid -> requirementIdData rid

requirementEventReaders :: [(Text, Object -> Parser RequirementEvent)]
requirementEventReaders =
    [
        ( "requirement_added"
        , \obj ->
            RequirementAdded
                <$> requirementIdAt obj
                <*> ( Requirement.Requirement
                        <$> ( obj .: "source"
                                >>= named "requirement source" (parseByName Requirement.sourceText)
                            )
                        <*> nonBlankAt "text" obj
                    )
        )
    ,
        ( "requirement_changed"
        , \obj ->
            RequirementChanged
                <$> requirementIdAt obj
                <*> nonBlankAt "text" obj
        )
    ,
        ( "requirement_dropped"
        , fmap RequirementDropped . requirementIdAt
        )
    ]
