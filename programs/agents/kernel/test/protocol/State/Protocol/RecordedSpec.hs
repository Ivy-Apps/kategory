module State.Protocol.RecordedSpec (spec) where

import Data.List (mapAccumL)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog qualified
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Category.Step (StateName (..))
import State.Protocol.Recorded
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Protocol.Recorded" $ do
    it "prints a lone event as its number, its name and where it left the run" $
        recordedText [Moved 3 "research.spawned" (StateName "gather")]
            `shouldBe` "recorded 3 research.spawned -> gather\n"

    it "prints events alike in a row as one line over their first and last numbers" $
        recordedText
            [ Moved 14 "risk/notes.done" (StateName "review_plan")
            , Moved 15 "reviewer_planted" (StateName "review_plan")
            , Moved 16 "reviewer_planted" (StateName "review_plan")
            , Moved 17 "reviewer_planted" (StateName "review_plan")
            ]
            `shouldBe` "recorded 14 risk/notes.done -> review_plan\nrecorded 15-17 reviewer_planted -> review_plan\n"

    it "keeps events alike apart when a number between them is not written" $
        map
            (\f -> (f.first, f.final))
            (folded [Moved 3 "slice_added" slice, Moved 5 "slice_added" slice])
            `shouldBe` [(3, 3), (5, 5)]

    describe "folded" $ do
        it "names each number written, in order, once" . hedgehog $ do
            written <- forAll genWritten
            concatMap (\f -> [f.first .. f.final]) (folded written) === map (.seq) written

        it "leaves no two neighbours a range could join" . hedgehog $ do
            written <- forAll genWritten
            let lines' = folded written
                joinable =
                    [ (a.event, a.reached)
                    | (a, b) <- zip lines' (drop 1 lines')
                    , b.first == a.final + 1
                    , (a.event, a.reached) == (b.event, b.reached)
                    ]
            cover 10 "a range of several" (any (\f -> f.first < f.final) lines')
            joinable === []

    it "prints a write with no neighbours alike as before: a line per event"
        . hedgehog
        $ do
            written <- forAll (Gen.filterT (not . hasAlike) genWritten)
            cover 10 "several lines" (length written > 1)
            recordedText written === foldMap (recordedText . pure) written
            Hedgehog.assert (length (folded written) == length written)
  where
    slice = StateName "slice"
    hasAlike written =
        or
            [ (a.event, a.reached) == (b.event, b.reached)
            | (a, b) <- zip written (drop 1 written)
            ]

{- | Events numbered upward from a start, mostly one apart, from a few names
and states so neighbours often match.
-}
genWritten :: Gen [Moved]
genWritten = do
    start <- Gen.integral (Range.linear 1 100)
    steps <- Gen.list (Range.linear 0 30) genStep
    pure (snd (mapAccumL place start steps))
  where
    place :: Natural -> (Natural, Natural -> Moved) -> (Natural, Moved)
    place at (gap, movedAt) = (at + gap, movedAt at)
    genStep = do
        gap <- Gen.frequency [(5, pure 1), (1, Gen.integral (Range.linear 2 4))]
        event <- Gen.element ["reviewer_planted", "slice_added"]
        reached <- Gen.element (map StateName ["review_plan", "slice"])
        pure (gap, \n -> Moved n event reached)
