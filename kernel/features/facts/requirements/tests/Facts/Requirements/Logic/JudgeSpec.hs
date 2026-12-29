-- | Which live requirements a review's verdicts judge.
module Facts.Requirements.Logic.JudgeSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Facts.Requirements.Data.Derived.Judged (Judged (..))
import Facts.Requirements.Data.Derived.State (Versioned (..))
import Facts.Requirements.Data.Derived.State qualified as Requirement
import Facts.Requirements.Logic.Judge (judgedAgainst, totality)
import Facts.Requirements.Testlib.Edits (
    add,
    change,
    drop',
    edited,
    genEdit,
    lenient,
 )
import Hedgehog (cover, forAll, (===))
import Hedgehog qualified
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.RequirementId (Version (..))
import Shared.Stored.StepArtifact (
    Judgement (..),
    Label (..),
    Picks (..),
    VerdictKey (..),
 )
import Shared.Testlib.Spelled (requirementId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "requirements" $ do
    describe "a review's judgement read against the requirements" $ do
        it "keeps its rows and the verdict on each live requirement at its version now" $
            judgedAgainst
                (edited [add "a", add "b", change 2 "b2", add "c", drop' 3])
                ( Picks
                    (Set.singleton (Label "B1"))
                    ( Map.fromList
                        [ (Keyed (r 1) (Version 1), Met)
                        , (Keyed (r 2) (Version 1), Met)
                        , (Keyed (r 2) (Version 2), NotMet)
                        , (Keyed (r 3) (Version 1), Met)
                        ]
                    )
                )
                `shouldBe` Right
                    ( Judged
                        (Set.singleton (Label "B1"))
                        (Map.fromList [(r 1, Met), (r 2, NotMet)])
                    )

        it
            "refuses one lacking a verdict on a live requirement, or judging it at an older version"
            $ judgedAgainst
                (edited [add "a", add "b", add "c", change 3 "c2"])
                ( Picks
                    Set.empty
                    ( Map.fromList
                        [(Keyed (r 1) (Version 1), Met), (Keyed (r 3) (Version 1), Met)]
                    )
                )
                `shouldBe` Left (r 2 :| [r 3])

    describe "laws" $ do
        it
            "totality: a pick lacks exactly the live requirements it judges at no version now; stale and legacy verdicts never count"
            . hedgehog
            $ do
                requirements <- lenient <$> forAll (Gen.list (Range.linear 0 20) genEdit)
                let live = Requirement.live requirements
                judged <- forAll (Gen.subsequence (map fst live))
                legacy <-
                    forAll
                        (Gen.list (Range.linear 0 2) (Legacy <$> Gen.element ["R1", "tests pass"]))
                let current = [Keyed rid versioned.version | (rid, versioned) <- live, rid `elem` judged]
                    stale =
                        [ Keyed rid (Version older)
                        | (rid, Versioned (Version n) _) <- live
                        , older <- [1 .. n - 1]
                        ]
                cover 10 "total" (length judged == length live)
                cover 10 "a live requirement unjudged" (length judged < length live)
                cover 10 "a stale verdict" (not (null stale))
                totality requirements (Set.fromList (current <> stale <> legacy))
                    === [rid | (rid, _) <- live, rid `notElem` judged]

        it
            "judgement: read against the requirements, it judges exactly the live ones, or names those it lacks"
            . hedgehog
            $ do
                requirements <- lenient <$> forAll (Gen.list (Range.linear 0 20) genEdit)
                let live = Requirement.live requirements
                judged <- forAll (Gen.subsequence live)
                verdicts <-
                    forAll
                        ( traverse
                            (\(rid, versioned) -> (Keyed rid versioned.version,) <$> Gen.enumBounded)
                            judged
                        )
                let total = length judged == length live
                cover 10 "total" total
                cover 10 "a live requirement unjudged" (not total)
                case judgedAgainst requirements (Picks Set.empty (Map.fromList verdicts)) of
                    Right result -> do
                        Hedgehog.assert total
                        Map.keys result.verdicts === map fst live
                    Left unjudged ->
                        toList unjudged === [rid | (rid, _) <- live, rid `notElem` map fst judged]
  where
    r = requirementId
