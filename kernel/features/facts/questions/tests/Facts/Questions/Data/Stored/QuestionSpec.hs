module Facts.Questions.Data.Stored.QuestionSpec (spec) where

import Data.Text qualified as Text
import Facts.Questions.Data.Stored.Question (kindName, parseKind)
import Hedgehog (forAll, tripping)
import Hedgehog.Gen qualified as Gen
import Shared.Stored.QId (parseQId, qidText)
import Shared.Stored.Text (oneLineText, parseOneLine)
import Shared.Testlib.IdGen (genQId)
import Shared.Testlib.TextGen (genOneLine)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Questions.Data.Stored.Question" $ do
    it "refuses a line break in a line of text" $
        map
            (parseOneLine . ("a" <>) . Text.singleton)
            ['\n', '\v', '\f', '\r', '\x85', '\x2028', '\x2029']
            `shouldBe` replicate 7 Nothing

    it "parses a line back" . hedgehog $ do
        text <- forAll genOneLine
        tripping text oneLineText parseOneLine

    it "parses a question id back" . hedgehog $ do
        questionId <- forAll genQId
        tripping questionId qidText parseQId

    it "refuses a question id with no number, a bad number or a bad run" $
        map parseQId ["r7f2", "r7f2:", "r7f2:3x", "h:3", ":3"]
            `shouldBe` replicate 5 Nothing

    it "parses a kind's wire name back" . hedgehog $ do
        kind <- forAll Gen.enumBounded
        tripping kind kindName parseKind
