module Facts.Gaps.View.TableSpec (spec) where

import Facts.Gaps.Data.Stored.Gap (GapMove (..), GapStatus (..))
import Facts.Gaps.View.Table (statusCells, storedStatus)
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Run.Testlib.EventGen (genEventRef, genGapMove)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Gaps.View.Table" $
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
