{- | What an event leaves of a run's gaps: it writes its own gap, and no other.
It holds for a refused event too, as 'evolve' is total, so none is filtered out.
-}
module Facts.Gaps.Logic.EvolveSpec (spec) where

import Facts.Gaps.Data.Derived.State (GapStatus (..), Tracked (..))
import Facts.Gaps.Data.Stored.Event (GapEvent (..))
import Facts.Gaps.Data.Stored.Gap (Gap (..), GapMove (..))
import Facts.Gaps.Logic.Evolve (evolve)
import Facts.Gaps.Testlib.GapsGen (genGapEvent, genGaps)
import Hedgehog (cover, forAll, (===))
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the gaps after an event" $ do
    it "own gap: the event writes the gap it names, and only what it says of it"
        . hedgehog
        $ do
            before <- forAll genGaps
            event <- forAll genGapEvent
            let after = evolve before logged event
                statusSet n status = (\old -> old {status}) <$> lookup n before
            case event of
                Gapped gap -> lookup logged after === Just (Tracked gap Open)
                GapMoved n (Propose pr) -> lookup n after === statusSet n (FixProposed pr)
                GapMoved n (Close closure) -> lookup n after === statusSet n (Closed closure)
                GapSame n root -> lookup n after === statusSet n (Linked root)
                GapSourced n source -> do
                    fmap (.gap.source) (lookup n after) === (source <$ lookup n before)
                    fmap (.gap.text) (lookup n after) === fmap (.gap.text) (lookup n before)
                    fmap (.status) (lookup n after) === fmap (.status) (lookup n before)

    it
        "others: every gap the event does not name stays as it was, in the same order"
        . hedgehog
        $ do
            before <- forAll genGaps
            event <- forAll genGapEvent
            let named = case event of
                    Gapped _ -> logged
                    GapMoved n _ -> n
                    GapSourced n _ -> n
                    GapSame n _ -> n
                others = filter ((/= named) . fst)
            cover 30 "a gap of the run" (named `elem` map fst before)
            others (evolve before logged event) === others before
  where
    -- Past every seq the gaps hold.
    logged = 9
