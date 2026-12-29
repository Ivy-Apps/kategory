-- | Why a requirement, its verdicts or its groups are refused, in words, and the commands that fix it.
module Facts.Requirements.View.Refusal (
    explainRequirement,
    requirementAddFix,
    explainUnjudged,
    explainGrouping,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Requirements.Data.Derived.State (Refusal (..))
import Facts.Requirements.Logic.Grouping (GroupingRefusal (..))
import Shared.Console (Failure, refused)
import Shared.FixLine (Slot (..), commented, slot)
import Shared.Stored.RequirementId (RequirementId, requirementIdText)
import Shared.Stored.Words (tshow)

-- | A refused change of a requirement.
explainRequirement :: Refusal -> Failure
explainRequirement = \case
    Unknown rid ->
        refused
            (requirementIdText rid)
            "the run has no requirement of this id"
            ( requirementAddFix
                `commented` ( "only if "
                                <> requirementIdText rid
                                <> " was meant as a new requirement"
                            )
            )
    Dropped rid ->
        refused
            (requirementIdText rid)
            "it was dropped: a dropped requirement takes no change and no verdict"
            (requirementAddFix `commented` "a new requirement in its place")
    Taken rid ->
        refused
            (requirementIdText rid)
            "a requirement of the run has this id already, live or dropped: an id is taken once"
            (requirementAddFix `commented` "it takes the next free id")

-- | A fix line adding a requirement the plan states.
requirementAddFix :: Text
requirementAddFix = "state requirement add --source plan " <> slot TextSlot

{- | Verdicts recorded by this event that leave live requirements unjudged.
The command that judges them varies by step: the requirements file names each to judge.
-}
explainUnjudged :: Text -> NonEmpty RequirementId -> Failure
explainUnjudged event missing =
    refused
        "the verdicts recorded"
        ( "live requirements lack a verdict at their version now: "
            <> Text.unwords (map requirementIdText (toList missing))
        )
        ( Text.unwords
            ( "state record"
                : event
                : [ "--verdict " <> requirementIdText rid <> "=" <> slot VerdictSlot
                  | rid <- toList missing
                  ]
            )
            `commented` "with the other flags it had"
        )

-- | Requirement groups refused, with this fix, the run holding this many live requirements.
explainGrouping :: Text -> Int -> GroupingRefusal RequirementId -> Failure
explainGrouping fix live = \case
    NotLive ids ->
        refused
            "the requirement groups"
            ("no live requirement has " <> requirementIds ids <> ": unknown or dropped")
            fix
    Overlapping ids ->
        refused
            "the requirement groups"
            (requirementIds ids <> " sit in more than one group: each sits in exactly one")
            fix
    Ungrouped ids ->
        refused
            "the requirement groups"
            (requirementIds ids <> " sit in no group: each live requirement sits in one")
            fix
    TooManyGroups count cap ->
        refused
            "the requirement groups"
            ( tshow count
                <> " groups, past the cap of "
                <> tshow cap
                <> " for "
                <> tshow live
                <> " live requirements at the run's Fuel"
            )
            fix
  where
    requirementIds = Text.unwords . map requirementIdText . toList
