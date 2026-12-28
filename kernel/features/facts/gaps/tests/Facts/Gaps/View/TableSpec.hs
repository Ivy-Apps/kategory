module Facts.Gaps.View.TableSpec (spec) where

import Facts.Gaps.Data.Derived.State (GapStatus (..))
import Facts.Gaps.Data.Stored.Gap (GapMove (..))
import Facts.Gaps.Testlib.GapGen (genGapMove)
import Facts.Gaps.View.Table (statusCells, storedStatus)
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Shared.Testlib.IdGen (genEventRef)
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
