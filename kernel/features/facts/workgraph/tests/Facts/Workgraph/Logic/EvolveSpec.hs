module Facts.Workgraph.Logic.EvolveSpec (spec) where

import Data.Either (isRight)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.String (fromString)
import Data.Text (Text)
import Engine.Graph.Flow (Name)
import Engine.Plan.Work qualified as Work
import Facts.Workgraph.Api
import Facts.Workgraph.Testlib.TaskWorks (fresh)
import Hedgehog (Gen, annotateShow, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.StepArtifact (
    Base (..),
    BreakdownTasks (..),
    Task (..),
    TaskId (..),
    Url (..),
 )
import Shared.Testlib.Spelled (epicNamed, fromRight', listedOf, tasksOf)
import Shared.Testlib.TaskFixtures (plainTask)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Workgraph.Logic.Evolve" $ do
    it "changes_no_fan_out_but_the_outcome's_own" . hedgehog $ do
        others <- forAll genFans
        scope <- forAll genScope
        let untouched = Map.delete (scope, engineers)
        for_ [Lists, Closes, Ends, GoesRound] $ \end -> do
            let after = applied scope end others
            annotateShow (end, after)
            cover 5 (fromString (show end <> " beside another")) $
                isRight after && not (null (untouched others))
            fmap untouched after === (untouched others <$ after)

    it "sets a listed breakdown's tasks in the fan-out it names" $
        fmap (fmap (map (.id) . Work.nodesOf kind)) (applied 0 Lists Map.empty)
            `shouldBe` Right (Map.singleton (0, engineers) [TaskId "new"])

    it "refuses a listed task under an id another fan-out's breakdown names" $
        applied 1 Lists (Map.singleton (0, engineers) (breaking "new"))
            `shouldBe` Left (Taken (TaskId "new") 1)

    it "names the base of each task a breakdown lists, and none it only closes" $ do
        let epic = OnEpic (epicNamed "payments")
            onEpic = (plainTask "t2" []) {base = epic}
        basesOf (BreakdownDone engineers (listedOf (plainTask "t1" [] :| [onEpic])))
            `shouldBe` [OnDefault, epic]
        basesOf (BreakdownDone engineers TasksAdded) `shouldBe` []

    it "ends the work at the merge's done, and starts a round at its next one" $ do
        let done = MergeDone engineers (Url "pr")
            next = MergeNextRound engineers
        (endsWork done, startsRound done) `shouldBe` (True, False)
        (endsWork next, startsRound next) `shouldBe` (False, True)

    it "needs a drawn slice at slice.done alone" $ do
        drawsSlices SliceDone `shouldBe` True
        drawsSlices ImplementSliceDone `shouldBe` False

-- | How a fan-out step ends.
data End = Lists | Closes | Ends | GoesRound
    deriving stock (Show)

-- | The run's fan-outs, by the scope each is in and its name.
type Fans = Map (Int, Name) TaskWork

-- | The fan-outs once the scope's fan-out step ends so, at seq 9.
applied :: Int -> End -> Fans -> Either Refusal Fans
applied scope = \case
    Lists -> took (BreakdownDone engineers (listedOf (plainTask "new" [] :| [])))
    Closes -> took (BreakdownDone engineers TasksAdded)
    Ends -> took (MergeDone engineers (Url "pr"))
    GoesRound -> took (MergeNextRound engineers)
  where
    took :: Outcome (s :: FanStep) l -> Fans -> Either Refusal Fans
    took = fanOutcome 9 (scope,)

genScope :: Gen Int
genScope = Gen.int (Range.constant 0 3)

-- | Some fan-outs, each empty, at a closed breakdown of one task, or drafting one.
genFans :: Gen Fans
genFans =
    Map.fromList
        <$> Gen.list
            (Range.constant 0 8)
            ( (\scope fan -> ((scope, engineers), fan))
                <$> genScope
                <*> Gen.element [Work.empty, breaking "old", drafting "old"]
            )

-- | A fan-out whose breakdown, at seq 1, lists this one task.
breaking :: Text -> TaskWork
breaking name = fresh (tasksOf (plainTask name [] :| []))

-- | A fan-out drafting this one task since seq 1, its breakdown not yet done.
drafting :: Text -> TaskWork
drafting name = fromRight' $ added AtBreakdown 1 (plainTask name []) Work.empty
