-- | The ids: the kernel allocates them and never takes one again.
module Facts.Requirements.Data.Derived.StateSpec (spec) where

import Data.Containers.ListUtils (nubOrd)
import Facts.Requirements.Data.Derived.State (empty, nextId)
import Facts.Requirements.Testlib.Edits (
    Edit (..),
    add,
    drop',
    edited,
    genEdit,
    taken,
 )
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.RequirementId (RequirementId, parseRequirementId)
import Shared.Testlib.Spelled (requirementId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "requirements" $ do
    describe "ids" $ do
        it "allocates R1 first, then one past the highest taken" $
            map
                nextId
                [empty, edited [add "a"], edited [add "a", add "b", drop' 2]]
                `shouldBe` [r 1, r 2, r 3]

        it "reads an id back as it spells it, and no other spelling" $
            map parseRequirementId ["R1", "R12", "R0", "R01", "r1", "R", "R1x"]
                `shouldBe` [Just (r 1), Just (r 12), Nothing, Nothing, Nothing, Nothing, Nothing]

    describe "laws" $ do
        it "ids: no add takes an id taken before, whatever was dropped" . hedgehog $ do
            edits <- forAll (Gen.list (Range.linear 1 30) genEdit)
            let ids = addedIds edits
            cover 20 "an add after a drop" (addsAfterDrop edits)
            nubOrd ids === ids
  where
    r = requirementId

-- | The id each add took, in order, its refused edits skipped.
addedIds :: [Edit] -> [RequirementId]
addedIds edits = [next | (Add _, next) <- taken edits]

-- | Whether an add follows a drop that was taken.
addsAfterDrop :: [Edit] -> Bool
addsAfterDrop edits = or [True | Add _ <- dropWhile (not . isDrop) (map fst (taken edits))]
  where
    isDrop = \case
        Drop _ -> True
        Add _ -> False
        Change _ _ -> False
