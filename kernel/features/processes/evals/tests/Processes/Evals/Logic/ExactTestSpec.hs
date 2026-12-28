module Processes.Evals.Logic.ExactTestSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Processes.Evals.Data.Derived.Run (Tally (..))
import Processes.Evals.Logic.ExactTest (Stratum (..), pValue)
import Test.Hspec (Spec, describe, it, shouldBe)
import Text.Read (readMaybe)

spec :: Spec
spec = describe "pValue" $
    it "is R's p-value on every recorded table" $ do
        recorded <- recordedTables

        length recorded `shouldBe` 15
        [ (table.name, fromRational ours :: Double, table.p)
          | table <- recorded
          , let ours = pValue table.strata
          , let theirs = toRational table.p
          , -- R works in doubles, so its last digits differ.
          abs (ours - theirs) > theirs / 10 ^ (12 :: Int)
          ]
            `shouldBe` []

-- | A table R judged, and the p-value it gave.
data Recorded = Recorded {name :: Text, strata :: [Stratum], p :: Double}

recordedTables :: IO [Recorded]
recordedTables =
    Text.readFile file
        >>= traverse table . filter (not . Text.isPrefixOf "#") . Text.lines
  where
    file = "golden/evals/mantelhaen.tsv"
    table line =
        maybe
            (fail (file <> " holds a line that is no table: " <> Text.unpack line))
            pure
            (parseTable line)

parseTable :: Text -> Maybe Recorded
parseTable line = case Text.splitOn "\t" line of
    [name, cases, p] -> Recorded name <$> traverse stratum (Text.words cases) <*> number p
    _ -> Nothing
  where
    stratum raw = case Text.splitOn "-" raw of
        [baseline, now] -> Stratum <$> tally baseline <*> tally now
        _ -> Nothing
    tally raw = case Text.splitOn "/" raw of
        [hits, graded] -> do
            passed <- number hits
            total <- number graded
            pure Tally {hits = passed, misses = total - passed}
        _ -> Nothing
    number :: (Read a) => Text -> Maybe a
    number = readMaybe . Text.unpack
