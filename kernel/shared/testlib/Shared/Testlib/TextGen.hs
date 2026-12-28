-- | Generators of text by what it may hold, and of small sets.
module Shared.Testlib.TextGen (
    genText,
    genOneLine,
    genVerbatim,
    genNonBlank,
    genSet,
) where

import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.StepArtifact (NonBlank (..), knownNonBlank)
import Shared.Stored.Text (OneLine, Verbatim (..), parseOneLine, parseVerbatim)

-- | A user's words, not blank.
genVerbatim :: Gen Verbatim
genVerbatim = Gen.mapMaybe parseVerbatim genText

-- | A line that is not blank: a word, maybe with spaces around.
genNonBlank :: Gen NonBlank
genNonBlank = do
    word <- Gen.text (Range.linear 1 12) Gen.alphaNum
    pad <- Gen.element ["", " "]
    pure (knownNonBlank (pad <> word <> pad))

genText :: Gen Text
genText = Gen.text (Range.linear 0 20) Gen.unicode

genOneLine :: Gen OneLine
genOneLine = Gen.mapMaybe parseOneLine genText

genSet :: (Ord a) => Gen a -> Gen (Set a)
genSet = fmap Set.fromList . Gen.list (Range.linear 0 4)
