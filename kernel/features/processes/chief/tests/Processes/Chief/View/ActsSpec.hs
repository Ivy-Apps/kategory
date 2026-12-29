-- | What chief did, from its log, through "Processes.Chief.View.Acts".
module Processes.Chief.View.ActsSpec (spec) where

import Engine.Run.Stored.Event (EngineEvent (Launched))
import Engine.Store.Upcast (shipped)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Chief.Data.Stored.Event (
    Act (..),
    ChiefEvent (Acted),
    Deed (Merged),
    MergeFacts (NotRecorded),
 )
import Processes.Chief.View.Acts
import Run.Codec (Decoded (..), decodeRow, eventRow)
import Run.Event (Envelope (..), Event (Chief, OfEngine))
import Run.Testlib.ChiefGen (genDeed, genMark)
import Run.Testlib.EventGen (genEvent)
import Run.Testlib.LogLines (lineOf)
import Run.Testlib.SessionGen (launchIn)
import Shared.Stored.Id (SessionId (..))
import Shared.Stored.StepArtifact (Url (..))
import Shared.Stored.Words (tshow)
import Shared.Testlib.ArtifactGen (genSha)
import Shared.Testlib.IdGen (genTime)
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Chief.View.Acts" $ do
    it "gives the same list for a log and for the same log stored and read back"
        . hedgehog
        $ do
            logged <- forAll (genLog 20 (Gen.choice [genDone, genOther]))
            cover 50 "acts" (not (null (actsDone logged)))
            fmap actsDone (traverse (known . decodeRow shipped . eventRow) logged)
                === Just (actsDone logged)

    it "lists the newest line first, whatever their times" . hedgehog $ do
        logged <- forAll (Gen.shuffle =<< mergesInOrder)
        cover 20 "a clock that stepped back" (steppedBack logged)
        [url | DeedRow _ (Merged (Url url) _ _) <- actsDone logged]
            === map tshow (reverse [1 .. length logged])

    it "is moved by no line but a deed or a launch" . hedgehog $ do
        done <- forAll (genLog 60 genDone)
        others <- forAll (genLog 20 genOther)
        let after = [line {seq = line.seq + 100} | line <- others]
        cover 50 "other lines" (not (null others))
        actsDone (done <> after) === actsDone done

    it "shows 50 acts at most, and counts the rest" . hedgehog $ do
        logged <- forAll (genLog 120 genDone)
        let rows = actsDone logged
            done = length logged
        cover 20 "above the cap" (done > 50)
        cover 20 "all shown" (done <= 50)
        length [() | row <- rows, not (isMore row)] === min 50 done
        [count | MoreRow count <- rows] === [fromIntegral (done - 50) | done > 50]
  where
    known = \case
        Known line -> Just line
        Retired _ -> Nothing
        Unknown _ -> Nothing
    isMore = \case
        MoreRow _ -> True
        DeedRow _ _ -> False
        LaunchRow _ _ -> False
    steppedBack logged =
        or [one.seq < two.seq && one.ts > two.ts | one <- logged, two <- logged]

{- | A log of up to so many of these events, numbered from 1, at any times. A
failure shrinks the number of lines, not each event: that takes minutes.
-}
genLog :: Int -> Gen Event -> Gen [Envelope]
genLog most event =
    traverse (Gen.prune . uncurry lineAt) . zip [1 ..]
        =<< Gen.list (Range.constant 0 most) (Gen.prune event)

-- | Merges, each PR's url the seq of its line.
mergesInOrder :: Gen [Envelope]
mergesInOrder = do
    count <- Gen.integral (Range.linear 0 20)
    traverse (\n -> lineAt n . merged n =<< genSha) (take count [1 ..])
  where
    merged n sha = Chief (Acted (Did (Merged (Url (tshow n)) sha NotRecorded) []))

lineAt :: Natural -> Event -> Gen Envelope
lineAt n event = (\ts -> (lineOf (runId "f1") n event) {ts}) <$> genTime

genDone :: Gen Event
genDone =
    Gen.choice
        [ Chief . Acted . uncurry Did <$> genDeed
        , pure (OfEngine (Launched (launchIn (SessionId "s2"))))
        ]

-- | Half of them chief's own marks.
genOther :: Gen Event
genOther =
    Gen.choice
        [ Chief . Acted . uncurry Marked <$> genMark
        , Gen.filter (not . done) genEvent
        ]
  where
    done = \case
        Chief (Acted (Did _ _)) -> True
        OfEngine (Launched _) -> True
        _ -> False
