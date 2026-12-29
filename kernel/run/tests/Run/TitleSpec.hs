module Run.TitleSpec (spec) where

import Data.Maybe (isJust)
import Engine.Run.Stored.Event (EngineEvent (..))
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Run.Event (Envelope, Event (..))
import Run.Testlib.LogLines (line)
import Run.Title (titleOf)
import Shared.Testlib.TextGen (genOneLine)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Run.Title" $ do
    it "takes an appended title over any earlier one" . hedgehog $ do
        logged <- forAll genLog
        title <- forAll genOneLine
        cover 30 "an earlier title is kept" (isJust (titleOf logged))
        titleOf (logged <> [line (next logged) (OfEngine (Titled title))])
            === Just title

    it "gives the earlier answer back once a title is voided" . hedgehog $ do
        logged <- forAll genLog
        title <- forAll genOneLine
        cover 30 "an earlier title is kept" (isJust (titleOf logged))
        let n = next logged
        titleOf
            ( logged
                <> [ line n (OfEngine (Titled title))
                   , line (n + 1) (OfEngine (Voided n "mistyped"))
                   ]
            )
            === titleOf logged
  where
    next logged = fromIntegral (length logged) + 1

-- | A log of titles, voids of earlier lines and other lines, numbered from 1.
genLog :: Gen [Envelope]
genLog = do
    size <- Gen.integral (Range.linear 0 12)
    traverse
        ( \n ->
            line n
                <$> Gen.choice
                    [ OfEngine . Titled <$> genOneLine
                    , voidBefore n
                    , HandedOut <$> Gen.enumBounded
                    ]
        )
        [1 .. size]
  where
    voidBefore n = OfEngine . (`Voided` "mistyped") <$> Gen.integral (Range.linear 0 (n - 1))
