-- | Generators of the step artifacts' values.
module Shared.Testlib.ArtifactGen (
    genSha,
    genHex,
    genEpicName,
    genEpicPrefix,
    genNearMiss,
    Miss (..),
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.StepArtifact (EpicName, Sha (..), parseEpicName)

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

-- | Why a branch that looks like an epic's is none.
data Miss = NoName | OtherPrefix | NoSlug
    deriving stock (Eq, Show)

-- | A branch that looks like an epic's, and why it is none.
genNearMiss :: Gen (Miss, Text)
genNearMiss =
    Gen.choice
        [ (NoName,) <$> Gen.choice [genEpicPrefix, pure "epic"]
        , (OtherPrefix,) <$> ((<>) <$> genOtherPrefix <*> genSlug)
        , (NoSlug,) . Text.concat
            <$> sequenceA [genEpicPrefix, genSlug, genNoSlug, genSlug]
        ]
  where
    genOtherPrefix = Gen.element ["epics/", "epic_", "ci-epic-", "Epic/", "x/epic/", "epic:"]
    -- With the slash, a nested branch such as @epic/a/b@.
    genNoSlug = Gen.element ["/", " ", "@", "\233"]

-- | What an epic's branch puts before the epic's name.
genEpicPrefix :: Gen Text
genEpicPrefix = Gen.element ["epic/", "epic-"]
