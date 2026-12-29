-- | The commands on the run's requirements, their arguments and help, and the arguments that name requirements.
module Facts.Requirements.View.Command (
    RequirementEdit (..),
    requirementInfo,
    requirementsInfo,
    requirementGroup,
    requirementVerdict,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Requirements.Data.Stored.Requirement (
    Requirement (Requirement),
    sourceText,
 )
import Options.Applicative (ParserInfo)
import Options.Applicative qualified as Optparse
import Shared.ArgumentText (known)
import Shared.Arguments (
    freeText,
    parsedOr,
    requirementIdOf,
    sentence,
    sub,
    textArgument,
    textOption,
 )
import Shared.Console (Failure)
import Shared.Stored.Fuel (choices, parseByName)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.RequirementId qualified as Requirement (parseRequirementId)
import Shared.Stored.StepArtifact (
    Judgement,
    NonBlank,
    judgementText,
    parseNonBlank,
 )

-- | A requirement added, changed to this text, or dropped.
data RequirementEdit
    = AddRequirement Requirement
    | ChangeRequirement RequirementId NonBlank
    | DropRequirement RequirementId

requirementInfo :: ParserInfo (Either Failure RequirementEdit)
requirementInfo =
    Optparse.info
        (Optparse.hsubparser (requirementAdd <> requirementChange <> requirementDrop))
        (Optparse.progDesc "Add, change or drop a requirement, by its id R<number>")

requirementAdd ::
    Optparse.Mod Optparse.CommandFields (Either Failure RequirementEdit)
requirementAdd =
    freeText
        "add"
        "Add a requirement at any step, under the next id the run never used"
        $ ( \source text ->
                AddRequirement
                    <$> ( Requirement
                            <$> parsedOr
                                ("--source " <> source)
                                ("a source is " <> choices sourceText)
                                (parseByName sourceText source)
                            <*> requirementTextOf text
                        )
          )
            <$> textOption
                "source"
                (choices sourceText)
                "where it comes from: the plan, a decision, a security topic, or the reviewed PR's body or linked issue"
            <*> sentence "<text>"

requirementChange ::
    Optparse.Mod Optparse.CommandFields (Either Failure RequirementEdit)
requirementChange =
    freeText "change" "Change a live requirement's text: its next version" $
        ( \raw text ->
            ChangeRequirement
                <$> requirementIdOf raw
                <*> requirementTextOf text
        )
            <$> textArgument "<id>"
            <*> sentence "<text>"

requirementDrop ::
    Optparse.Mod Optparse.CommandFields (Either Failure RequirementEdit)
requirementDrop =
    sub "drop" "Drop a live requirement: its id is never used again" $
        fmap DropRequirement
            . requirementIdOf
            <$> textArgument "<id>"

requirementTextOf :: Text -> Either Failure NonBlank
requirementTextOf raw =
    parsedOr
        ("text " <> raw)
        "a requirement is one line, not blank"
        (parseNonBlank raw)

requirementsInfo :: ParserInfo (Either Failure ())
requirementsInfo =
    Optparse.info
        (pure (Right ()))
        (Optparse.progDesc "Print the run's requirements (a review child: its parent's)")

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
