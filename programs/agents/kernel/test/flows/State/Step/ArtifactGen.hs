-- | Generators of the step artifacts' values.
module State.Step.ArtifactGen (
    genSha,
    genHex,
) where

import Data.Text (Text)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Step.Artifact (Sha (..))

-- | A git object id: SHA-1's 40 or SHA-256's 64 lowercase hex.
genSha :: Gen Sha
genSha = Sha <$> (Gen.element [40, 64] >>= genHex)

genHex :: Int -> Gen Text
genHex n = Gen.text (Range.singleton n) (Gen.element ("0123456789abcdef" :: String))
