-- | How many requirement groups a review draws, and what makes groups a partition.
module Facts.Requirements.Logic.GroupingSpec (spec) where

import Data.Either (isRight)
import Data.Foldable (for_, toList)
import Data.List (genericLength, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as Set
import Facts.Requirements.Data.Derived.State (live)
import Facts.Requirements.Logic.Grouping (
    cappedPartition,
    partition,
    requirementGroups,
 )
import Facts.Requirements.Testlib.Edits (genEdit, lenient)
import Hedgehog (Gen, PropertyT, cover, forAll, (===))
import Hedgehog qualified
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Stored.Fuel (PerFuel (..), atFuel, monotone)
import Shared.Stored.Problem (Problem (..))
import Shared.Stored.StepArtifact (Label (..))
import Shared.Testlib.IdGen (genVerdictKey)
import Shared.Testlib.Spelled (requirementId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "requirements" $ do
    describe "laws" $ do
        describe
            "partition: groups are accepted iff each element sits in exactly one, no other member in any, and by cappedPartition iff within the cap too"
            $ do
                it "of the live requirements, by their ids" . hedgehog $
                    partitionLaw
                        ( map fst . live . lenient
                            <$> Gen.list (Range.linear 0 12) genEdit
                        )
                        (r <$> Gen.integral (Range.linear 1 14))
                it "of a pick's problems, by fix slice" . hedgehog $
                    partitionLaw (Gen.list (Range.linear 0 8) genProblem) genProblem

        it "the requirement-groups cap allows each Fuel level at least the one below"
            . hedgehog
            $ do
                n <- forAll genCount
                Hedgehog.assert (monotone (<=) (requirementGroups n))

        it "the requirement-groups cap never shrinks as requirements are added"
            . hedgehog
            $ do
                n <- forAll genCount
                fuel <- forAll Gen.enumBounded
                Hedgehog.assert
                    ( atFuel fuel (requirementGroups n)
                        <= atFuel fuel (requirementGroups (n + 1))
                    )

        it "the requirement-groups cap allows at least one group" . hedgehog $ do
            n <- forAll genCount
            fuel <- forAll Gen.enumBounded
            Hedgehog.assert (atFuel fuel (requirementGroups n) >= 1)

    describe "the requirement-groups cap"
        $ for_
            [ (0, PerFuel {low = 1, balanced = 1, max = 1})
            , (1, PerFuel {low = 1, balanced = 1, max = 1})
            , (5, PerFuel {low = 1, balanced = 1, max = 1})
            , (6, PerFuel {low = 1, balanced = 2, max = 2})
            , (21, PerFuel {low = 1, balanced = 4, max = 5})
            ]
        $ \(n, caps) ->
            it ("for " <> show n <> " live requirements") $
                requirementGroups n `shouldBe` caps
  where
    r = requirementId
    -- Counts past a few groups at Max, so Balanced's ceiling binds.
    genCount = Gen.integral (Range.linear 0 40) :: Gen Natural

{- | The partition law, written once for any key: the set is drawn by the
first generator, a stray group's members by the second.
-}
partitionLaw :: (Ord k, Show k) => Gen [k] -> Gen k -> PropertyT IO ()
partitionLaw genWhole genMember = do
    whole <- Set.fromList <$> forAll genWhole
    groups <-
        forAll (Gen.choice [chunks =<< Gen.shuffle (Set.toList whole), strayGroups])
    cap <- forAll (Gen.integral (Range.linear 0 5))
    let exact = sort (foldMap toList groups) == Set.toAscList whole
        fits = genericLength groups <= cap
    cover 10 "a partition within the cap" (exact && fits)
    cover 5 "a partition past the cap" (exact && not fits)
    cover 10 "no partition" (not exact)
    isRight (cappedPartition cap whole groups) === (exact && fits)
    isRight (partition whole groups) === exact
  where
    strayGroups = Gen.list (Range.linear 0 4) (Gen.nonEmpty (Range.linear 1 3) genMember)
    -- The members split, in order, into non-empty groups of any size.
    chunks = \case
        [] -> pure []
        k : rest -> do
            n <- Gen.int (Range.linear 0 (length rest))
            let (more, after) = splitAt n rest
            ((k :| more) :) <$> chunks after

-- | A problem a fix slice fixes: a review row or an unmet requirement.
genProblem :: Gen Problem
genProblem =
    Gen.choice
        [Row . Label <$> Gen.element ["A", "B", "C"], Unmet <$> genVerdictKey]
