-- | Generators of the step artifacts' values.
module State.Step.ArtifactGen (
    genSha,
    genHex,
    genEpicName,
    genSlug,
) where

import Data.Text (Text)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Step.Artifact (EpicName, Sha (..), parseEpicName)

-- | A git object id: SHA-1's 40 or SHA-256's 64 lowercase hex.
genSha :: Gen Sha
genSha = Sha <$> (Gen.element [40, 64] >>= genHex)

genHex :: Int -> Gen Text
genHex n = Gen.text (Range.singleton n) (Gen.element ("0123456789abcdef" :: String))

genEpicName :: Gen EpicName
genEpicName = genSlug >>= maybe (error "a slug is an epic name") pure . parseEpicName

-- | A word a shell reads unquoted: ASCII letters, digits, dots, underscores and hyphens.
genSlug :: Gen Text
genSlug =
    Gen.text
        (Range.linear 1 10)
        (Gen.frequency [(4, Gen.alphaNum), (1, Gen.element ("._-" :: String))])
