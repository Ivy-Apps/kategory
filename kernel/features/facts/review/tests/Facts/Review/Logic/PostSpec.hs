module Facts.Review.Logic.PostSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Facts.Review.Data.Derived.PostPlan (Body, PostPart, PostPlan (..))
import Facts.Review.Data.Stored.Finding (
    Marker (..),
    PartComments (..),
    partNumber,
    partTotal,
 )
import Facts.Review.Logic.Post (partMarkers)
import Facts.Review.Testlib.Fixtures (round')
import Facts.Review.Testlib.PostPlanGen (
    anInline,
    body,
    completePlan,
    genPostPlan,
    inlineOf,
    onFlake,
    part,
 )
import Hedgehog (forAll, (===))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Review.Logic.Post" $ do
    describe "partMarkers"
        $ it "marks part i of n with the plan's head, round and progress, in order"
            . hedgehog
        $ do
            plan <- forAll genPostPlan
            let marked = toList (partMarkers plan)
                total = fromIntegral (length plan.parts)
            map snd marked === toList plan.parts
            [ (sha, posted, progress, partNumber index, partTotal index)
              | (PartMarker sha posted progress index _, _) <- marked
              ]
                === [ (plan.headSha, plan.round, plan.progress, number, total)
                    | number <- [1 .. total]
                    ]

    describe "partMarkers' comment counts" $ do
        it
            "counts each part's comments that end with a finding's marker of the plan's round"
            $ map partCount (toList (partMarkers countedPlan))
                `shouldBe` [Just (Counted 2), Just (Counted 0)]
        it "counts a finding once, on the first part that names it" $
            map partCount (toList (partMarkers repeatedPlan))
                `shouldBe` [Just (Counted 1), Just (Counted 1)]
        it "counts no comment whose marker names another round" $
            map partCount (toList (partMarkers countedPlan {round = round' 3}))
                `shouldBe` [Just (Counted 0), Just (Counted 0)]

-- | The comments a part's marker counts, when it is a part marker.
partCount :: (Marker, PostPart) -> Maybe PartComments
partCount = \case
    (PartMarker _ _ _ _ comments, _) -> Just comments
    (FindingMarker {}, _) -> Nothing
    (SummaryMarker _, _) -> Nothing

{- | Round 2's plan of two parts: two comments with a finding's marker,
then one with none.
-}
countedPlan :: PostPlan
countedPlan =
    completePlan
        { parts =
            part "s" [inlineOf (markedBody "1")] [onFlake (markedBody "2")]
                :| [part "t" [anInline] []]
        }

{- | Round 2's plan of two parts: finding 1 on two comments of part 1 and
one of part 2, then finding 2 on part 2.
-}
repeatedPlan :: PostPlan
repeatedPlan =
    completePlan
        { parts =
            part "s" [onFinding1, onFinding1] []
                :| [part "t" [onFinding1] [onFlake (markedBody "2")]]
        }
  where
    onFinding1 = inlineOf (markedBody "1")

-- | A comment on round 2's blocker finding @n@, its marker as posted.
markedBody :: Text -> Body
markedBody n = body ("x\n\n<!-- review:F2.blockers." <> n <> " round:2 -->")
