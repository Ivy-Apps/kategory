-- | A gap's events over a whole run's log: its status, and each refusal as the run words it.
module Facts.Gaps.Data.Stored.GapSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust, isNothing, listToMaybe)
import Engine.Run.Stored.Child (Stop (..), StopCause (Gave), StopReason (..))
import Engine.Run.Stored.Event (EngineEvent (..))
import Facts.Gaps.Data.Derived.State (
    GapChange (..),
    GapStatus (..),
    Tracked (..),
 )
import Facts.Gaps.Data.Stored.Event (GapEvent (..))
import Facts.Gaps.Data.Stored.Gap
import Facts.Gaps.Testlib.GapGen (bareGap, genGap)
import Facts.Gaps.Testlib.GapsGen (
    genClosure,
    genMove,
    pr1,
    pr2,
    root1,
    root2,
 )
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Run.Event (Event (..))
import Run.Fold (Append (..), append, replay)
import Run.State (Refusal (..), RunState (..))
import Run.Testlib.LogLines (line, logOf, started)
import Run.Testlib.RunGen (g)
import Shared.Stored.Id (EventRef (..))
import Shared.Testlib.IdGen (genEventRef)
import Shared.Testlib.Spelled (run)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the fold" $ do
    it "keeps a closed gap closed, refusing any later move gap_closed" . hedgehog $ do
        closure <- forAll genClosure
        move <- forAll genMove
        cover 20 "fixed" (isFixed closure)
        cover 20 "won't fix" (not (isFixed closure))
        cover 20 "then proposed" (isPropose move)
        cover 20 "then closed" (not (isPropose move))
        replayed [OfGap (GapMoved 1 (Close closure)), OfGap (GapMoved 1 move)]
            === Left (GapClosed (EventRef run 1) Harness closure)

    it "gives a gap the status its last accepted event set" . hedgehog $ do
        proposals <- forAll (Gen.list (Range.linear 0 5) (Gen.element [pr1, pr2]))
        closing <- forAll (Gen.frequency [(1, pure Nothing), (1, Just <$> genClosure)])
        cover 20 "proposed again with the same PR" (repeats proposals)
        cover 20 "closed last" (isJust closing)
        cover 3 "still open" (null proposals && isNothing closing)
        let events =
                map (OfGap . GapMoved 1 . Propose) proposals
                    <> [OfGap (GapMoved 1 (Close c)) | Just c <- [closing]]
            expected = case closing of
                Just c -> Closed c
                Nothing -> maybe Open FixProposed (lastOf proposals)
        (statusOf <$> replayed events) === Right (Just expected)

    it "logs the PR proposed again no more: a retry appends no line" $
        retried (OfGap (GapMoved 1 (Propose pr1)))
            `shouldBe` Right (Right AlreadyLogged)

    it "refuses a move on a seq that is no gap unknown_gap" . hedgehog $ do
        -- Seq 1 is the gap: every other seq is the started line or no line.
        n <- forAll (Gen.filter (/= 1) (Gen.integral (Range.linear 0 (20 :: Natural))))
        move <- forAll genMove
        cover 5 "the started line" (n == 0)
        cover 50 "no line at all" (n > 1)
        replayed [OfGap (GapMoved n move)]
            === Left (UnknownGap n (Moves move) [EventRef run 1])

    it
        "gives a gap the source its last source event names, else the one it was logged with"
        . hedgehog
        $ do
            logged <- forAll genGap
            sources <- forAll (Gen.list (Range.linear 0 4) Gen.enumBounded)
            closing <- forAll (Gen.maybe genClosure)
            cover 10 "never resourced" (null sources)
            cover 30 "resourced" (not (null sources))
            cover 20 "resourced after it closed" (isJust closing && not (null sources))
            let events =
                    [OfGap (GapMoved 1 (Close c)) | Just c <- [closing]]
                        <> map (OfGap . GapSourced 1) sources
            ( fmap (\tracked -> tracked.gap.source) . lookup 1 . (.gaps)
                    <$> replay g (logOf (started :| OfGap (Gapped logged) : events))
                )
                === Right (Just (maybe logged.source NonEmpty.last (NonEmpty.nonEmpty sources)))

    it "refuses a source on a seq that is no gap unknown_gap" $
        replayed [OfGap (GapSourced 2 Code)]
            `shouldBe` Left (UnknownGap 2 (Sources Code) [EventRef run 1])

    it "takes a move on a run that stopped" $
        statusOf
            <$> replayed
                [ OfEngine (Stopped (Stop (Gave Blocked) "no access"))
                , OfGap (GapMoved 1 (Close (Fixed pr1)))
                ]
            `shouldBe` Right (Just (Closed (Fixed pr1)))

    it "links an open gap to the root it names, in any run" . hedgehog $ do
        root <- forAll genEventRef
        (statusOf <$> replayed [OfGap (GapSame 1 root)]) === Right (Just (Linked root))

    it "replays a linked gap's own move, which its root's run allowed when logged"
        . hedgehog
        $ do
            move <- forAll genMove
            cover 20 "proposed" (isPropose move)
            cover 20 "closed" (not (isPropose move))
            (statusOf <$> replayed [OfGap (GapSame 1 root1), OfGap (GapMoved 1 move)])
                === (statusOf <$> replayed [OfGap (GapMoved 1 move)])

    it
        "replays a linked gap's link to another root, which its root's run allowed when logged"
        $ (statusOf <$> replayed [OfGap (GapSame 1 root1), OfGap (GapSame 1 root2)])
            `shouldBe` Right (Just (Linked root2))

    it "logs the link made already no more: a retry appends no line" $
        retried (OfGap (GapSame 1 root1)) `shouldBe` Right (Right AlreadyLogged)

    it "refuses a link on a gap with a fix proposed gap_pending, naming its PR" $
        replayed [OfGap (GapMoved 1 (Propose pr1)), OfGap (GapSame 1 root1)]
            `shouldBe` Left (GapPending (EventRef run 1) pr1)

    it "refuses a link on a closed gap gap_closed" . hedgehog $ do
        closure <- forAll genClosure
        replayed [OfGap (GapMoved 1 (Close closure)), OfGap (GapSame 1 root1)]
            === Left (GapClosed (EventRef run 1) Harness closure)

    it "refuses a link on a seq that is no gap unknown_gap" $
        replayed [OfGap (GapSame 2 root1)]
            `shouldBe` Left (UnknownGap 2 (SameAs root1) [EventRef run 1])

    it "names a linked gap among the open gaps no more" $
        replayed [OfGap (GapSame 1 root1), OfGap (GapSourced 2 Code)]
            `shouldBe` Left (UnknownGap 2 (Sources Code) [])

    it "takes a linked gap's source, its link kept" $
        fmap (\tracked -> (tracked.gap.source, tracked.status))
            . lookup 1
            . (.gaps)
            <$> replayed [OfGap (GapSame 1 root1), OfGap (GapSourced 1 Code)]
            `shouldBe` Right (Just (Code, Linked root1))

    it "takes a link on a run that stopped" $
        statusOf
            <$> replayed
                [OfEngine (Stopped (Stop (Gave Blocked) "no access")), OfGap (GapSame 1 root1)]
            `shouldBe` Right (Just (Linked root1))
  where
    statusOf = fmap (.status) . lookup 1 . (.gaps)
    gap = bareGap "the hook drops a line"
    -- A run with a gap at seq 1, then these events.
    replayed events = replay g (logOf (started :| OfGap (Gapped gap) : events))
    -- This event appended to a run that logged it already.
    retried event = (\state -> append g state (line 3 event)) <$> replayed [event]
    repeats proposals = or (zipWith (==) proposals (drop 1 proposals))
    lastOf = listToMaybe . reverse
    isFixed = \case
        Fixed _ -> True
        WontFix _ -> False
    isPropose = \case
        Propose _ -> True
        Close _ -> False
