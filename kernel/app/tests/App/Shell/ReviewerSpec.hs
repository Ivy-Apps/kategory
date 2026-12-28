{- | A review run's reviewers over the test doubles: @state show@ and
@state tasks@ list each live one, by id, origin and lifecycle.
-}
module App.Shell.ReviewerSpec (spec) where

import App.Testlib.World
import Data.Foldable (traverse_)
import Data.IORef (IORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text qualified as Text
import Facts.Review.Api (ReviewEvent (ReviewerDropped, ReviewerPlanted))
import Facts.Review.Data.Stored.Reviewer (
    Depth (Deep),
    LockedReviewer (Blockers, Tests),
    Reviewer (..),
    ReviewerId (GroupId),
 )
import Facts.Review.Data.Stored.Slot (
    ShardRef (WholeDiff),
    Slot (..),
    wholeDiff,
 )
import Run.Event (Event (OfReview))
import Shared.Testlib.Spelled (requirementId)
import Test.Hspec (Spec, before, describe, it, shouldBe, shouldNotContain)

spec :: Spec
spec = describe "a run's reviewers over the doubles" $ before newWorld $ do
    it "state show lists each live reviewer under reviewers" $ \world -> do
        planted world
        shown <- called world ["show"]
        sectionOf "reviewers:" shown
            `shouldBe` [ "reviewers:"
                       , "  blockers (locked, deep): planned"
                       , "  tests (locked): planned"
                       , "  G2 (group of R2 R3): planned"
                       ]

    it "state tasks lists each live reviewer after the notes" $ \world -> do
        planted world
        listed <- called world ["tasks"]
        filter ("reviewer " `Text.isPrefixOf`) listed
            `shouldBe` [ "reviewer blockers (locked, deep): planned"
                       , "reviewer tests (locked): planned"
                       , "reviewer G2 (group of R2 R3): planned"
                       ]

    it "lists no reviewers for a run that has none" $ \world -> do
        _ <- startedRun world
        shown <- called world ["show"]
        shown `shouldNotContain` ["reviewers:"]

-- | A started run whose log planted two locked reviewers and two groups, then dropped G1.
planted :: IORef World -> IO ()
planted world = do
    _ <- startedRun world
    traverse_ (editLog world . appendEvent) $
        map
            (OfReview . ReviewerPlanted . wholeDiff)
            [ Locked (Blockers Deep)
            , Locked Tests
            , Grouped 1 (requirementId 1 :| [])
            , Grouped 2 (requirementId 2 :| [requirementId 3])
            ]
            <> [OfReview (ReviewerDropped (Slot (GroupId 1) WholeDiff))]
