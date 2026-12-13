module Data.Projection.GapsSpec (spec) where

import Data.Projection.Gaps (statusCells, storedStatus)
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Run.EventGen (genGapMove, genRunId)
import State.Run.Gap (GapMove (..), GapStatus (..))
import State.Run.Id (EventRef (..))
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Data.Projection.Gaps" $
    it "reads each status back from the cells its row spells" . hedgehog $ do
        status <-
            forAll $
                Gen.choice
                    [ pure Open
                    , ( \case
                            Propose pr -> FixProposed pr
                            Close closure -> Closed closure
                      )
                        <$> genGapMove
                    , Linked <$> (EventRef <$> genRunId <*> Gen.integral (Range.linear 1 1000))
                    ]
        storedStatus (statusCells status) === Just status
