module Processes.Steps.Logic.PickSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Facts.Requirements.Api qualified as Requirement
import Facts.Review.Api (Outcome (..))
import Facts.Workgraph.Api (Slice (..), SliceJob (..), WorkgraphEvent (..))
import Processes.Steps.Logic.Pick
import Run.Event (Event (..), stepTook)
import Run.Testlib.LogLines (fuelSet)
import Run.Testlib.RunGen (g, runAt, toPick)
import Shared.Stored.Fuel (Fuel (..))
import Shared.Stored.Problem (Problem (..))
import Shared.Stored.RequirementId (Version (..))
import Shared.Stored.StepArtifact (
    Judgement (..),
    Label (..),
    Picks (..),
    VerdictKey (..),
 )
import Shared.Testlib.Spelled (requirementId, sliceId, titled)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "a review's pick" $ do
    describe "unmetWithReReviewLeft" $ do
        let final = picking PickFinal [] [(1, Met), (2, NotMet)]
        it "names what a final pick judges not met while a Re-review is left" $
            unmetWithReReviewLeft g (atPick []) final
                `shouldBe` [requirementId 2]
        it "names none in a pick that loops" $
            unmetWithReReviewLeft
                g
                (atPick [])
                (picking PickLoop [] [(2, NotMet)])
                `shouldBe` []
    describe "fixSlicing" $ do
        it "takes one fix slice for two picked rows" $
            fixSlicing g (atPick [("f1", "A" :| ["B"])]) (picking PickLoop ["A", "B"] [])
                `shouldBe` Nothing
        it "refuses a picked row no fix slice holds" $
            fixSlicing g (atPick [("f1", "A" :| [])]) (picking PickLoop ["A", "B"] [])
                `shouldBe` Just
                    ( Unsliced
                        [(sliceId "f1", row "A" :| [])]
                        (Requirement.Ungrouped (row "B" :| []))
                    )
        it "refuses two fix slices for two picked rows" $
            fixSlicing
                g
                (atPick [("f1", "A" :| []), ("f2", "B" :| [])])
                (picking PickLoop ["A", "B"] [])
                `shouldBe` Just
                    ( Unsliced
                        [(sliceId "f1", row "A" :| []), (sliceId "f2", row "B" :| [])]
                        (Requirement.TooManyGroups 2 1)
                    )
        it "refuses a final pick while a fix slice is live" $
            fixSlicing g (atPick [("f1", "A" :| [])]) (picking PickFinal [] [])
                `shouldBe` Just (FixSlicesLive (sliceId "f1" :| []))
  where
    row = Row . Label
    picking how rows verdicts =
        stepTook . how $
            Picks
                (Set.fromList (map Label rows))
                ( Map.fromList
                    [(Keyed (requirementId n) (Version 1), judged) | (n, judged) <- verdicts]
                )
    atPick fixes = runAt (fuelSet Balanced : toPick <> map drawn fixes)
    drawn (name, rows) =
        OfWorkgraph . SliceAdded $
            Slice (sliceId name) [] (titled "fix") (Fixes (row <$> rows))
