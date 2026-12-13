module Data.Projection.GapsSpec (spec) where

import Data.Projection.Gaps (statusCells, storedStatus)
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import State.Run.EventGen (genEventRef, genGapMove)
import State.Run.Gap (GapMove (..), GapStatus (..))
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
                    , Linked <$> genEventRef
                    ]
        storedStatus (statusCells status) === Just status
