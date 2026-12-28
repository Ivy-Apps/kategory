-- | Generators of requirements and of their events.
module Facts.Requirements.Testlib.RequirementGen (
    genRequirement,
    genRequirementEvent,
    genLowId,
    eventId,
) where

import Facts.Requirements.Data.Stored.Event (RequirementEvent (..))
import Facts.Requirements.Data.Stored.Requirement qualified as Requirement
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.RequirementId (RequirementId)
import Shared.Testlib.Spelled (requirementId)
import Shared.Testlib.TextGen (genNonBlank)

-- | A requirement from any source, its text one line.
genRequirement :: Gen Requirement.Requirement
genRequirement = Requirement.Requirement <$> Gen.enumBounded <*> genNonBlank

-- | An event on R1 to R6, as a log may hold it: its id may be taken, dropped or neither.
genRequirementEvent :: Gen RequirementEvent
genRequirementEvent =
    Gen.choice
        [ RequirementAdded <$> genLowId <*> genRequirement
        , RequirementChanged <$> genLowId <*> genNonBlank
        , RequirementDropped <$> genLowId
        ]

-- | One of R1 to R6: few enough that edits and events often meet on one.
genLowId :: Gen RequirementId
genLowId = requirementId <$> Gen.integral (Range.constant 1 6)

-- | The requirement an event is about.
eventId :: RequirementEvent -> RequirementId
eventId = \case
    RequirementAdded rid _ -> rid
    RequirementChanged rid _ -> rid
    RequirementDropped rid -> rid
