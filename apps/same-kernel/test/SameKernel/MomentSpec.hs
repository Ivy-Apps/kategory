module SameKernel.MomentSpec (spec) where

import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text qualified as Text
import Hedgehog (Gen, annotateShow, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import SameKernel.Moment
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the moments" $ do
    it "cover each kind with a command once, by its newest event" . hedgehog $ do
        events <- forAll genLog
        let chosen = [event | JustBefore event <- moments hasCommand events]
            candidates = [e | e <- events, hasCommand e.kind, e.seq > 2]
        cover 50 "a kind is there twice" $
            length candidates > length chosen

        Set.fromList (map (.kind) chosen)
            === Set.fromList (map (.kind) candidates)
        length chosen === Set.size (Set.fromList (map (.kind) chosen))
        annotateShow chosen
        assert . and $
            [ candidate.position <= event.position
            | event <- chosen
            , candidate <- candidates
            , candidate.kind == event.kind
            ]

    it "start with up to 10 whole runs, the newest first" . hedgehog $ do
        events <- forAll genLog
        let whole = [event | WholeRun _ event <- moments hasCommand events]
            runs = Set.fromList (map (.run) events)
            left = [e | e <- events, e.run `notElem` map (.run) whole]
        cover 20 "more than 10 runs" (Set.size runs > 10)

        length whole === min 10 (Set.size runs)
        Set.size (Set.fromList (map (.run) whole)) === length whole
        map (.position) whole === sortOn Down (map (.position) whole)
        assert (and [e.position < w.position | e <- left, w <- whole])

    it "have names with no run id" $
        map momentName [WholeRun 3 anEvent, JustBefore anEvent]
            `shouldBe` ["newest run 3", "before pick.loop"]
  where
    hasCommand = (/= "resumed")
    anEvent = Event (RunId "secret") 3 (Position 9) "pick.loop" Nothing

-- | A log in any order, with positions that differ.
genLog :: Gen [Event]
genLog = do
    size <- Gen.int (Range.linear 0 60)
    positions <- Gen.shuffle [1 .. size]
    traverse event positions
  where
    event position = do
        run <- RunId . Text.singleton <$> Gen.element ['a' .. 'p']
        place <- Gen.int (Range.linear 1 6)
        kind <- Gen.element ["resumed", "fuel.set", "asked", "pick.loop"]
        pure (Event run place (Position position) kind Nothing)
