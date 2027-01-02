module Facts.Notes.Logic.ReadingSpec (spec) where

import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Notes.Api (Reading (..), readText, reading)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Text (verbatimText)
import Shared.Testlib.Spelled (verbatim)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "how a fixed text reads" $ do
    it "is the user's words where nobody fixed them" . hedgehog $ do
        said <- forAll (Gen.list (Range.linear 1 20) genWord)
        reading (words' said) Nothing === Plainly (words' said)

    it "is the fixed text where up to 5 words were added, dropped or changed"
        . hedgehog
        $ do
            said <- forAll (Gen.list (Range.linear 6 20) genWord)
            edits <- forAll (Gen.list (Range.linear 0 5) genEdit)
            let fixed = foldl' edited said edits
            cover 5 "5 edits" (length edits == 5)
            cover 20 "another length" (length fixed /= length said)
            reading (words' said) (Just (words' fixed)) === Plainly (words' fixed)

    it "keeps the user's words beside an edit of 6 words or more" . hedgehog $ do
        said <- forAll (Gen.list (Range.linear 1 20) genWord)
        changed <- forAll (Gen.int (Range.linear 6 12))
        at <- forAll (Gen.int (Range.linear 0 (length said)))
        let (before, after) = splitAt at said
            fixed = before <> replicate changed "NEW" <> drop changed after
        cover 20 "words left as they were" (not (null before))
        reading (words' said) (Just (words' fixed))
            === Beside (words' said) (words' fixed)

    it "counts a changed word once, at the limit" $ do
        let said = verbatim "a b c d e f"
            five = verbatim "1 2 3 4 5 f"
            six = verbatim "1 2 3 4 5 6"
        reading said (Just five) `shouldBe` Plainly five
        reading said (Just six) `shouldBe` Beside said six

    it "a decision's text reads the same way, with the large edit apart" . hedgehog $ do
        said <- forAll (Gen.list (Range.linear 1 8) genWord)
        fixed <- forAll (Gen.maybe (Gen.list (Range.linear 1 8) genWord))
        let (now, edit) = readText (words' <$> fixed) (Text.unwords said)
        cover 10 "a large edit" (isJust edit)
        case reading (words' said) (words' <$> fixed) of
            Plainly text -> (now, edit) === (verbatimText text, Nothing)
            Beside text beside -> (now, edit) === (verbatimText text, Just beside)
  where
    words' = verbatim . Text.unwords

data Edit = Add Int Text | Drop Int | Change Int Text
    deriving stock (Show)

genEdit :: Gen Edit
genEdit =
    Gen.choice
        [Add <$> place <*> genWord, Drop <$> place, Change <$> place <*> genWord]
  where
    place = Gen.int (Range.linear 0 20)

edited :: [Text] -> Edit -> [Text]
edited said = \case
    Add n word -> let (before, after) = splitAt n said in before <> (word : after)
    Drop n -> let (before, after) = splitAt n said in before <> drop 1 after
    Change n word -> case splitAt n said of
        (before, _ : after) -> before <> (word : after)
        (before, []) -> before

genWord :: Gen Text
genWord = Gen.text (Range.linear 1 3) (Gen.element ['a', 'b', 'c'])
