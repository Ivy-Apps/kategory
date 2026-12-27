module State.Step.ArtifactSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import State.Step.Artifact (Branch (..), epicNameText, epicOnBranch)
import State.Step.ArtifactGen (genEpicName, genSlug)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Step.Artifact" $ do
    describe "epicOnBranch" $ do
        it "reads any epic's name back off its branch, after a slash or a hyphen"
            . hedgehog
            $ do
                name <- forAll genEpicName
                prefix <- forAll genEpicPrefix
                cover 20 "slash" (prefix == "epic/")
                cover 20 "hyphen" (prefix == "epic-")
                epicOnBranch (Branch (prefix <> epicNameText name)) === Just name

        it
            "reads no epic off a branch with no name, another prefix or a name that is no slug"
            . hedgehog
            $ do
                (miss, branch) <- forAll genNearMiss
                cover 10 "no name" (miss == NoName)
                cover 10 "another prefix" (miss == OtherPrefix)
                cover 10 "no slug" (miss == NoSlug)
                epicOnBranch (Branch branch) === Nothing

-- | Why a branch that looks like an epic's is none.
data Miss = NoName | OtherPrefix | NoSlug
    deriving stock (Eq, Show)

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

genEpicPrefix :: Gen Text
genEpicPrefix = Gen.element ["epic/", "epic-"]
