module Facts.Review.Data.Derived.WorkSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Facts.Review.Data.Derived.Work (VerifierNotes (..))
import Facts.Review.Data.Stored.Verification (VerifierGroup (..))
import Facts.Review.Testlib.FindingGen (genFindingId)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Testlib.Merge (leftWins)
import Shared.Testlib.TextGen (genNonBlank)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Review.Data.Derived.Work"
    $ it
        "the verifiers' notes: the capped findings add up, the left rejection of a group wins, and the empty notes change nothing"
        . hedgehog
    $ do
        one <- forAll genVerifierNotes
        other <- forAll genVerifierNotes
        third <- forAll genVerifierNotes
        let both = one <> other
            none = mempty
            shared = Map.intersectionWith (,) one.rejected other.rejected
        cover 10 "a group rejected twice" (any (uncurry (/=)) shared)
        both.pastCap === Set.union one.pastCap other.pastCap
        leftWins one.rejected other.rejected both.rejected
        both <> third === one <> (other <> third)
        (none <> one, one <> none) === (one, one)

-- | Notes over a few ids, so two of them often share a group.
genVerifierNotes :: Gen VerifierNotes
genVerifierNotes =
    VerifierNotes
        <$> Gen.set (Range.linear 0 4) genFindingId
        <*> Gen.map (Range.linear 0 4) ((,) <$> genGroup <*> genNonBlank)
  where
    genGroup = VerifierGroup <$> Gen.element [1 .. 6]
