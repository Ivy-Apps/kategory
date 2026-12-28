module Shared.Stored.StepArtifactSpec (spec) where

import Hedgehog (cover, forAll, (===))
import Shared.Stored.StepArtifact (Branch (..), epicNameText, epicOnBranch)
import Shared.Testlib.ArtifactGen (
    Miss (..),
    genEpicName,
    genEpicPrefix,
    genNearMiss,
 )
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Shared.Stored.StepArtifact" $ do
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
