-- | A gap's hand-back line, and its status as Appendix B's gap table moves it.
module Facts.Gaps.Data.Stored.GapSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Text qualified as Text
import Engine.Graph.Flow (AgentRole (..))
import Engine.Run.Stored.Child (Stop (..), StopCause (Gave), StopReason (..))
import Engine.Run.Stored.Event (EngineEvent (..))
import Facts.Gaps.Data.Stored.Event (GapEvent (..))
import Facts.Gaps.Data.Stored.Gap
import Facts.Gaps.Testlib.GapGen (bareGap, gapText, genGap, genGapLine)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Run.Event (Event (..))
import Run.Fold (Append (..), append, replay)
import Run.State (Refusal (..), RunState (..))
import Run.Testlib.LogLines (line, logOf, started)
import Run.Testlib.RunGen (g)
import Shared.Stored.Artifact (Uri)
import Shared.Stored.Id (EventRef (..))
import Shared.Testlib.IdGen (genEventRef)
import Shared.Testlib.Spelled (oneLine, run, runId, uri)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Gaps.Data.Stored.Gap" $ do
    describe "a hand-back's Gap: line" $ do
        it "reads a source, a kind, a severity and the text" $
            parseGapLine "Gap: code kernel blocker the fold drops a line"
                `shouldBe` Just (WellFormed Code Kernel Blocker (gapText "the fold drops a line"))

        it "keeps a line with no source whole, as no source is assumed" $
            parseGapLine "Gap: kernel blocker the fold drops a line"
                `shouldBe` Just (Malformed (gapText "kernel blocker the fold drops a line"))

        it "keeps a line whose words after a source are no kind and severity whole" $
            parseGapLine "Gap: code is broken"
                `shouldBe` Just (Malformed (gapText "code is broken"))

        it "keeps a line with a source, kind and severity but no text whole" $
            parseGapLine "Gap: setup ci blocker"
                `shouldBe` Just (Malformed (gapText "setup ci blocker"))

        it "reads back every line it writes" . hedgehog $ do
            gapLine <- forAll genGapLine
            cover 30 "well-formed" (isWellFormed gapLine)
            cover 10 "malformed" (not (isWellFormed gapLine))
            parseGapLine ("Gap: " <> gapLineText gapLine) === Just gapLine

        it "keeps any line in the old form, no source, whole" . hedgehog $ do
            kind <- forAll Gen.enumBounded
            severity <- forAll Gen.enumBounded
            text <-
                forAll
                    ( gapText . Text.unwords
                        <$> Gen.list (Range.linear 1 4) (Gen.element ["slow", "grep", "code", "x"])
                    )
            let value = Text.unwords [gapKindText kind, severityText severity, gapTextText text]
            parseGapLine ("Gap: " <> value) === Just (Malformed (gapText value))

        it "keeps a line whose words are no kind and severity whole" $
            parseGapLine "Gap: core blocker a slip"
                `shouldBe` Just (Malformed (gapText "core blocker a slip"))

        it "keeps a line with a kind and severity but no text whole" $
            parseGapLine "Gap:kernel blocker"
                `shouldBe` Just (Malformed (gapText "kernel blocker"))

        it "reads a blank line as no gap" $
            parseGapLine "Gap:  " `shouldBe` Nothing

        it "reads a Gap: line indented, or as a - or * list item" $
            map
                parseGapLine
                [ "  Gap: harness tool papercut slow grep"
                , "- Gap: harness tool papercut slow grep"
                , "  *  Gap: harness tool papercut slow grep"
                ]
                `shouldBe` replicate 3 (Just (WellFormed Harness Tool Papercut (gapText "slow grep")))

        it "reads no gap from a line that only mentions Gap: or has another marker" $
            map
                parseGapLine
                [ "see Gap: harness tool papercut slow grep"
                , "+ Gap: harness tool papercut slow grep"
                , "-Gap: x"
                ]
                `shouldBe` [Nothing, Nothing, Nothing]

        it "logs no gap for a malformed line" $
            lineGap
                (GapArea (oneLine "fix"))
                fixer
                (Malformed (gapText "core blocker a slip"))
                `shouldBe` Nothing

        it
            "logs a well-formed line with its source, kind and severity, met where the hand-back closes"
            $ lineGap
                (GapArea (oneLine "fix"))
                fixer
                (WellFormed Setup Tool Papercut (gapText "slow grep"))
                `shouldBe` Just
                    (Gap Setup Tool Papercut (GapArea (oneLine "fix")) (gapText "slow grep") fixer [])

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

        it "holds a linked gap not open: its root counts for it" $
            isOpen (Linked root1) `shouldBe` False

    describe "the fold" $ do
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
    changes = Linking root1 : map Moving moves
    fixer = AgentRole "fixer"
    gap = bareGap "the hook drops a line"
    -- A run with a gap at seq 1, then these events.
    replayed events = replay g (logOf (started :| OfGap (Gapped gap) : events))
    -- This event appended to a run that logged it already.
    retried event = (\state -> append g state (line 3 event)) <$> replayed [event]
    moves = [Propose pr1, Close (Fixed pr2), Close wontFix]
    repeats proposals = or (zipWith (==) proposals (drop 1 proposals))
    lastOf = listToMaybe . reverse
    isFixed = \case
        Fixed _ -> True
        WontFix _ -> False
    isWellFormed = \case
        WellFormed {} -> True
        Malformed _ -> False
    isPropose = \case
        Propose _ -> True
        Close _ -> False

pr1, pr2 :: Uri
pr1 = uri "https://github.com/o/r/pull/1"
pr2 = uri "https://github.com/o/r/pull/2"

wontFix :: Closure
wontFix = WontFix (oneLine "out of scope")

genClosure :: Gen Closure
genClosure = Gen.choice [Fixed <$> Gen.element [pr1, pr2], pure wontFix]

-- | Roots in another run: a link names a gap anywhere.
root1, root2 :: EventRef
root1 = EventRef (runId "c1") 4
root2 = EventRef (runId "c2") 7

genMove :: Gen GapMove
genMove = Gen.choice [Propose <$> Gen.element [pr1, pr2], Close <$> genClosure]
