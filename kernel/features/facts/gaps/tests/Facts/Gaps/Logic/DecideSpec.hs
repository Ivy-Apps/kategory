-- | Which events of a gap are taken, and why one is refused, by Appendix B's gap table.
module Facts.Gaps.Logic.DecideSpec (spec) where

import Control.Monad (when)
import Data.Maybe (isJust)
import Facts.Gaps.Data.Derived.State (
    GapChange (..),
    GapStatus (..),
    Refusal (..),
    StatusChange (..),
    Tracked (..),
    Verdict (..),
 )
import Facts.Gaps.Data.Stored.Event (GapEvent (..))
import Facts.Gaps.Data.Stored.Gap (Closure (..), Gap (..), GapMove (..))
import Facts.Gaps.Logic.Decide (Transition (..), decide, transition)
import Facts.Gaps.Logic.Evolve (evolve)
import Facts.Gaps.Testlib.GapsGen (
    genGapEvent,
    genGaps,
    pr1,
    pr2,
    root1,
    root2,
    wontFix,
 )
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the gap table" $ do
        it "moves an open gap along every edge, a link too" $
            map
                (transition Open)
                [ Moving (Propose pr1)
                , Moving (Close (Fixed pr1))
                , Moving (Close wontFix)
                , Linking root1
                ]
                `shouldBe` [ To (FixProposed pr1)
                           , To (Closed (Fixed pr1))
                           , To (Closed wontFix)
                           , To (Linked root1)
                           ]

        it
            "moves a proposed gap to a new PR or closed, and takes the same PR again as a no-op"
            $ map
                (transition (FixProposed pr1) . Moving)
                [Propose pr2, Propose pr1, Close (Fixed pr2), Close wontFix]
                `shouldBe` [To (FixProposed pr2), Again, To (Closed (Fixed pr2)), To (Closed wontFix)]

        it "refuses a link on a proposed gap, naming its PR" $
            transition (FixProposed pr1) (Linking root1) `shouldBe` Pending pr1

        it "refuses every move and link on a fixed or won't-fix gap" $
            [ transition (Closed closure) change
            | closure <- [Fixed pr1, wontFix]
            , change <- changes
            ]
                `shouldBe` [Shut closure | closure <- [Fixed pr1, wontFix], _ <- changes]

        it
            "takes every move and a link elsewhere on a linked gap: its root's run judges them"
            $ map
                (transition (Linked root1))
                [Linking root2, Moving (Propose pr1), Moving (Close wontFix)]
                `shouldBe` [To (Linked root2), To (FixProposed pr1), To (Closed wontFix)]

        it "takes the link a linked gap has again as a no-op" $
            transition (Linked root1) (Linking root1) `shouldBe` Again

    describe "a gap's event" $ do
        it
            "refusal: only no gap, a closed gap's new status and a proposed gap's link are refused"
            . hedgehog
            $ do
                gaps <- forAll genGaps
                event <- forAll genGapEvent
                let refused = case event of
                        Gapped _ -> Nothing
                        GapMoved n move -> case lookup n gaps of
                            Nothing -> Just (UnknownGap n (Moves move))
                            Just (Tracked gap (Closed closure)) -> Just (GapClosed n gap.source closure)
                            Just _ -> Nothing
                        GapSourced n source -> case lookup n gaps of
                            Nothing -> Just (UnknownGap n (Sources source))
                            Just _ -> Nothing
                        GapSame n root -> case lookup n gaps of
                            Nothing -> Just (UnknownGap n (SameAs root))
                            Just (Tracked gap (Closed closure)) -> Just (GapClosed n gap.source closure)
                            Just (Tracked _ (FixProposed pr)) -> Just (GapPending n pr)
                            Just _ -> Nothing
                cover 20 "refused" (isJust refused)
                cover 20 "taken" (null refused)
                either Just (const Nothing) (decide gaps event) === refused

        it
            "repeat: an event that holds already changes nothing, and only a repeat holds"
            . hedgehog
            $ do
                gaps <- forAll genGaps
                let repeats =
                        [ again
                        | (n, tracked) <- gaps
                        , Just again <- [repeated n tracked.status]
                        ]
                event <- forAll (Gen.choice (genGapEvent : map pure repeats))
                let holds = decide gaps event == Right Holds
                cover 5 "the same PR proposed" (holds && isMove event)
                cover 5 "the same root linked" (holds && not (isMove event))
                cover 30 "no repeat" (not holds)
                holds === elem event repeats
                when holds $ evolve gaps 9 event === gaps
  where
    changes = Linking root1 : map Moving moves
    moves = [Propose pr1, Close (Fixed pr2), Close wontFix]
    repeated n = \case
        Open -> Nothing
        FixProposed pr -> Just (GapMoved n (Propose pr))
        Closed _ -> Nothing
        Linked root -> Just (GapSame n root)
    isMove = \case
        GapMoved _ _ -> True
        Gapped _ -> False
        GapSourced _ _ -> False
        GapSame _ _ -> False
