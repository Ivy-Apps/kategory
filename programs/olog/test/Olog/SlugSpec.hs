module Olog.SlugSpec (spec) where

import Data.Text qualified as Text
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Olog.Slug (parseSlug, slugText)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "a slug" $ do
    it "accepts letters, digits, - _ . inside, alphanumeric ends" $ hedgehog $ do
        first <- forAll Gen.alphaNum
        inner <- forAll (Gen.text (Range.linear 0 61) (Gen.element charset))
        final <- forAll Gen.alphaNum
        let raw = Text.cons first (Text.snoc inner final)
        fmap slugText (parseSlug raw) === Just raw

    it "refuses any other character anywhere" $ hedgehog $ do
        before <- forAll (Gen.text (Range.linear 0 5) (Gen.element charset))
        bad <- forAll (Gen.filter (`notElem` charset) Gen.unicode)
        after <- forAll (Gen.text (Range.linear 0 5) (Gen.element charset))
        parseSlug ("a" <> before <> Text.singleton bad <> after <> "z") === Nothing

    it "is never empty, dotted at an end or over 63 characters" $
        map
            (fmap slugText . parseSlug)
            ["", ".", "..", "-a", "a_", ".a", Text.replicate 64 "a", "levels"]
            `shouldBe` [ Nothing
                       , Nothing
                       , Nothing
                       , Nothing
                       , Nothing
                       , Nothing
                       , Nothing
                       , Just "levels"
                       ]
  where
    charset = ['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "-_."
