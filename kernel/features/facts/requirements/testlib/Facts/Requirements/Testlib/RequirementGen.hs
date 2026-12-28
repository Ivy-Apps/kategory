-- | Generators of requirements.
module Facts.Requirements.Testlib.RequirementGen (
    genRequirement,
) where

import Facts.Requirements.Data.Stored.Requirement qualified as Requirement
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Shared.Testlib.TextGen (genNonBlank)

-- | A requirement from any source, its text one line.
genRequirement :: Gen Requirement.Requirement
genRequirement = Requirement.Requirement <$> Gen.enumBounded <*> genNonBlank
