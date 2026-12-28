-- | A handover's titled parts, and the text they print as.
module Processes.Handover.View.SectionSpec (spec) where

import Data.Text qualified as Text
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handover.View.Section
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "sectionText" $ do
        it "prints the title, then the body as it is" $
            sectionText (Section (Just "notes:") ["  one", "two\n  more"])
                `shouldBe` "notes:\n  one\ntwo\n  more\n"
        it "prints no title line for an untitled section" $
            sectionText (Section Nothing ["one"]) `shouldBe` "one\n"

    describe "titled" $ do
        it "gives no section with no rows" $
            titled "notes:" [] `shouldBe` []
        it "indents every row by two under the title" . hedgehog $ do
            rows <-
                forAll (Gen.list (Range.linear 1 5) (Gen.text (Range.linear 0 10) Gen.alphaNum))
            let printed = foldMap sectionLines (titled "notes:" rows)
            take 1 printed === ["notes:"]
            map (Text.splitAt 2) (drop 1 printed) === map ("  ",) rows

    describe "blocked" $ do
        it "puts a text of one line on the title's line, untitled" $
            blocked "goal:" "ship it\n" `shouldBe` [Section Nothing ["goal: ship it"]]
        it "indents a longer text under the title, its blank lines left bare" $
            foldMap sectionText (blocked "goal:" "ship\n\nit")
                `shouldBe` "goal:\n  ship\n\n  it\n"
