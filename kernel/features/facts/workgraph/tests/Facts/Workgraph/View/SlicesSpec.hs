-- | The words no golden shows: @advice/slices.txt@ pins the others.
module Facts.Workgraph.View.SlicesSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text qualified as Text
import Engine.Plan.Work qualified as Work
import Facts.Workgraph.Data.Derived.SliceWork (Spent (..))
import Facts.Workgraph.View.Slices (atSlicesLine, capSpentText, closedOn)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Facts.Workgraph.View.Slices" $ do
    describe "a worker's closing message" $ do
        it "shows its first line with words, stripped" $
            closedOn (Just "\n  \n  READY the parser  \nmore")
                `shouldBe` "; it closed on: READY the parser" <> unlessWaiting
        it "is cut past 120 characters, with dots only then" $
            map (closedOn . Just . (`Text.replicate` "a")) [120, 121]
                `shouldBe` [ "; it closed on: " <> Text.replicate 120 "a" <> unlessWaiting
                           , "; it closed on: " <> Text.replicate 120 "a" <> "..." <> unlessWaiting
                           ]
        it "says nothing for a worker that left none" $
            closedOn Nothing `shouldBe` ""

    it "names each spent cap and how much it allowed" $
        map capSpentText [RetriesOut 2, SuccessorsOut 6, AttemptsOut 9]
            `shouldBe` [ "out of retries, all 2 used at this Fuel"
                       , "out of successors, all 6 used at this Fuel"
                       , "out of attempts, all 9 used"
                       ]

    it "at the await with no slice, counts several workers still running" $
        atSlicesLine ("at x: " <>) [] (<>) "implementer" "s1" 2 Work.empty
            `shouldBe` ("at x: no slice in the plan, 2 slice workers still running" :| [], Nothing)
  where
    unlessWaiting =
        "; if it waits there on a task of its own, leave it: it hands back once that ends"
