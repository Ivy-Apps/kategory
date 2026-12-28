-- | Gaps a run may hold, and events that often name one of them, or repeat what it holds.
module Facts.Gaps.Testlib.GapsGen (
    genGaps,
    genGapEvent,
    genClosure,
    genMove,
    pr1,
    pr2,
    wontFix,
    root1,
    root2,
) where

import Facts.Gaps.Data.Derived.State (GapStatus (..), Tracked (..))
import Facts.Gaps.Data.Stored.Event (GapEvent (..))
import Facts.Gaps.Data.Stored.Gap (Closure (..), GapMove (..))
import Facts.Gaps.Testlib.GapGen (genGap)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (Uri)
import Shared.Stored.Id (EventRef (..))
import Shared.Testlib.Spelled (oneLine, runId, uri)

-- | Each gap by the seq of its line, one of 1 to 4, in the log's order.
genGaps :: Gen [(Natural, Tracked)]
genGaps = do
    seqs <- Gen.subsequence [1 .. 4]
    traverse (\n -> (n,) <$> (Tracked <$> genGap <*> genStatus)) seqs

genStatus :: Gen GapStatus
genStatus =
    Gen.choice
        [ pure Open
        , FixProposed <$> genPr
        , Closed <$> genClosure
        , Linked <$> genRoot
        ]

-- | Any event, over the seqs, the PRs and the roots of 'genGaps'.
genGapEvent :: Gen GapEvent
genGapEvent =
    Gen.choice
        [ Gapped <$> genGap
        , GapMoved <$> genSeq <*> genMove
        , GapSourced <$> genSeq <*> Gen.enumBounded
        , GapSame <$> genSeq <*> genRoot
        ]

genSeq :: Gen Natural
genSeq = Gen.integral (Range.linear 1 5)

genPr :: Gen Uri
genPr = Gen.element [pr1, pr2]

genRoot :: Gen EventRef
genRoot = Gen.element [root1, root2]

pr1, pr2 :: Uri
pr1 = uri "https://github.com/o/r/pull/1"
pr2 = uri "https://github.com/o/r/pull/2"

wontFix :: Closure
wontFix = WontFix (oneLine "out of scope")

genClosure :: Gen Closure
genClosure = Gen.choice [Fixed <$> genPr, pure wontFix]

-- | Roots in another run: a link names a gap anywhere.
root1, root2 :: EventRef
root1 = EventRef (runId "c1") 4
root2 = EventRef (runId "c2") 7

genMove :: Gen GapMove
genMove = Gen.choice [Propose <$> genPr, Close <$> genClosure]
