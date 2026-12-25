-- | What chief did, from its log, through "State.Protocol.ActsView".
module State.Protocol.ActsViewSpec (spec) where

import Data.Payload.Event (Decoded (..), decodeRow, eventRow)
import Data.Payload.Upcast (shipped)
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Protocol.ActsView
import State.Run.ChiefEvent (Act (..), ChiefEvent (Acted), Deed (Merged))
import State.Run.Event (
    Envelope (..),
    Event (Chief, Launched),
    SessionId (..),
    Url (..),
 )
import State.Run.EventGen (
    genAct,
    genEvent,
    genSha,
    genTime,
    launchIn,
    lineOf,
    runId,
 )
import State.Show (tshow)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Protocol.ActsView" $ do
    it "gives the same list for a log and for the same log stored and read back"
        . hedgehog
        $ do
            logged <- forAll (genLog 20 (Gen.choice [genDone, genOther]))
            cover 50 "acts" (not (null (actsDone logged)))
            traverse (known . decodeRow shipped . eventRow) logged === Just logged
            fmap actsDone (traverse (known . decodeRow shipped . eventRow) logged)
                === Just (actsDone logged)

    it "lists the newest line first, whatever their times" . hedgehog $ do
        logged <- forAll (Gen.shuffle =<< mergesInOrder)
        cover 20 "a clock that stepped back" (steppedBack logged)
        [url | DeedRow _ (Merged (Url url) _) <- actsDone logged]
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
            shown = length [() | row <- rows, not (isMore row)]
            more = [count | MoreRow count <- rows]
        cover 20 "more" (not (null more))
        cover 20 "all shown" (null more)
        assert (shown <= 50)
        assert (0 `notElem` more)
        shown + fromIntegral (sum more) === length logged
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
    traverse
        (\n -> lineAt n . Chief . Acted . (`Did` []) . Merged (Url (tshow n)) =<< genSha)
        (take count [1 ..])

lineAt :: Natural -> Event -> Gen Envelope
lineAt n event = (\ts -> (lineOf (runId "f1") n event) {ts}) <$> genTime

genDone :: Gen Event
genDone =
    Gen.choice
        [ Gen.mapMaybe
            (\act -> case act of Did _ _ -> Just (Chief (Acted act)); Marked _ _ -> Nothing)
            genAct
        , pure (Launched (launchIn (SessionId "s2")))
        ]

-- | Half of them chief's own marks.
genOther :: Gen Event
genOther =
    Gen.choice
        [ Gen.mapMaybe
            (\act -> case act of Marked _ _ -> Just (Chief (Acted act)); Did _ _ -> Nothing)
            genAct
        , Gen.filter (not . done) genEvent
        ]
  where
    done = \case
        Chief (Acted (Did _ _)) -> True
        Launched _ -> True
        _ -> False
