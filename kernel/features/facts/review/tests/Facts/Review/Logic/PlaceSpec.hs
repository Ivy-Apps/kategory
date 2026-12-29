-- | Whether a location is in the diff: the laws of its lines, its file and a file with no line.
module Facts.Review.Logic.PlaceSpec (spec) where

import Data.Map.Strict qualified as Map
import Facts.Review.Data.Stored.Finding (
    Lines,
    Location (..),
    linesEnd,
    linesStart,
    oneLine,
    spanning,
 )
import Facts.Review.Data.Stored.Source (Hunk (..))
import Facts.Review.Logic.Place (Place (..), place)
import Facts.Review.Testlib.Fixtures (path)
import Facts.Review.Testlib.SourceGen (genAnyLine, hunkLines)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.FilePath (Path, lineNumber)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Review.Logic.Place" $ do
    describe "place" $ do
        it "law: lines are inside exactly when they share one with a hunk of their file" $
            hedgehog $ do
                fileHunks <- forAll genHoldingHunks
                lines' <- forAll genNearLines
                let shares =
                        any
                            (\n -> lineNumber (linesStart lines') <= n && n <= lineNumber (linesEnd lines'))
                            (hunkLines fileHunks)
                cover 10 "inside" shares
                cover 10 "outside" (not shares)
                place (Map.singleton limiter fileHunks) (AtLines limiter lines')
                    === (if shares then Inside else Outside)

        it "law: a file with lines in the diff, cited with no line, is outside" $
            hedgehog $ do
                fileHunks <- forAll genHoldingHunks
                place (Map.singleton limiter fileHunks) (InFile limiter) === Outside

        it "law: a file not in the diff is outside, with or without a line" $
            hedgehog $ do
                fileHunks <- forAll (Gen.choice [genHoldingHunks, genLinelessHunks])
                location <- forAll (genPlaceIn apiTest)
                place (Map.singleton limiter fileHunks) location === Outside

        it
            "law: a file whose hunks hold no line, as deleted, binary or -diff, is inside, with or without a line"
            $ hedgehog
            $ do
                fileHunks <- forAll genLinelessHunks
                location <- forAll (genPlaceIn limiter)
                place (Map.singleton limiter fileHunks) location === Inside

-- | A file's hunks, at least one holding a line, as git starts such a hunk at line 1 or later.
genHoldingHunks :: Gen [Hunk]
genHoldingHunks = do
    holding <- genHoldingHunk
    others <-
        Gen.list (Range.linear 0 2) (Gen.choice [genHoldingHunk, genLinelessHunk])
    Gen.shuffle (holding : others)
  where
    genHoldingHunk =
        Hunk <$> Gen.integral (Range.linear 1 30) <*> Gen.integral (Range.linear 1 8)

-- | A file's hunks, none holding a line.
genLinelessHunks :: Gen [Hunk]
genLinelessHunks = Gen.list (Range.linear 0 2) genLinelessHunk

genLinelessHunk :: Gen Hunk
genLinelessHunk = (`Hunk` 0) <$> Gen.integral (Range.linear 0 30)

-- | A line or a range near the lines 'genHoldingHunks' covers.
genNearLines :: Gen Lines
genNearLines = Gen.choice [oneLine <$> genAnyLine, spanning <$> genAnyLine <*> genAnyLine]

genPlaceIn :: Path -> Gen Location
genPlaceIn file = Gen.choice [pure (InFile file), AtLines file <$> genNearLines]

limiter, apiTest :: Path
limiter = path "src/limiter.ts"
apiTest = path "src/api.test.ts"
