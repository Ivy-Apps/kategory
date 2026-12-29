module AgentContext.DriftSpec (spec) where

import AgentContext.Drift
import AgentContext.Lock (Lock)
import AgentContext.LockGen (genLock, lockOf, provides)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "match" $ do
        it "gives back each side's files, those of both sides as pairs" $ hedgehog $ do
            committed <- forAll genFiles
            built <- forAll genFiles
            let matched = match committed built
                pairs = Map.mapMaybe inBoth matched
            cover 20 "a file of both" (not (null pairs))
            cover 20 "a file of one" (length pairs < length matched)
            fmap fst pairs <> only OnlyCommitted committed matched === committed
            fmap snd pairs <> only OnlyBuilt built matched === built

    describe "driftText" $ do
        it "says nothing of a record that equals the built one" $ hedgehog $ do
            lock <- forAll genLock
            driftText "x-delivery" "local.lock" (InBoth (lock, lock)) === Nothing

        for_
            [
                ( "a flavor with no record"
                , OnlyBuilt
                , ["x-delivery: local is captured, but has no records/local.lock."]
                )
            ,
                ( "a record with no flavor"
                , OnlyCommitted
                , ["x-delivery: records/local.lock is the record of no captured flavor."]
                )
            ,
                ( "a changed record, after its report"
                , InBoth (record "Hi.", record "Ho.")
                ,
                    [ "agent-context: what agents read changed."
                    , "  role/r > (start)"
                    , "    changed, still 3 bytes"
                    , "    reaches: role r"
                    , "x-delivery: the record of local changed, as the report above says."
                    ]
                )
            ]
            $ \(what, matched, expected) ->
                it ("names " <> what) $
                    Text.lines <$> driftText "x-delivery" "local.lock" matched
                        `shouldBe` Just expected

        it "names a file that is no record whole" $
            driftText "x-delivery" "notes.md" OnlyCommitted
                `shouldBe` Just "x-delivery: records/notes.md is the record of no captured flavor."
  where
    inBoth = \case
        InBoth both -> Just both
        OnlyCommitted -> Nothing
        OnlyBuilt -> Nothing
    only side files matched = Map.restrictKeys files (Map.keysSet (Map.filter (== side) matched))

record :: Text -> Lock
record text =
    lockOf
        [("role/r", text)]
        [("role/r", ["role/r"])]
        [("local", provides ["role/r"] [] [])]

genFiles :: Gen (Map FilePath Int)
genFiles =
    Gen.map (Range.constant 0 4) $
        (,)
            <$> Gen.element ["a.lock", "b.lock", "c.lock", "d"]
            <*> Gen.int (Range.linear 0 9)
