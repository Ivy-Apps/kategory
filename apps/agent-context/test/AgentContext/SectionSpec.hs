module AgentContext.SectionSpec (spec) where

import AgentContext.Gen (genLines, genSections)
import AgentContext.Section
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (cover, forAll, (===))
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldNotBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "split" $ do
        it "loses no byte of any text" $ hedgehog $ do
            text <- forAll genLines
            cover 20 "has two sections" (length (split text) > 1)
            join (split text) === text

        it "finds the sections a text was written from" $ hedgehog $ do
            sections <- forAll genSections
            cover 20 "has a heading in a fence" $
                "# in a fence" `Text.isInfixOf` join sections
            split (join sections) === sections

        it "names the text before the first heading (start)" $
            split "x\n\n# a\ny\n## b\n"
                `shouldBe` [ Section (SectionName "(start)") "x\n\n"
                           , Section (SectionName "a") "# a\ny\n"
                           , Section (SectionName "b") "## b\n"
                           ]

        it "finds no section in an empty text" $
            split "" `shouldBe` []

    describe "split cuts at the headings cmark 0.31.1 finds" $ do
        cases <- runIO recorded
        for_ cases $ \(name, text, headings) ->
            it name (headingsOf text `shouldBe` headings)

    describe "fingerprint" $ do
        it "is the start of the SHA-256 of the UTF-8 bytes" $
            map fingerprint ["a", "\233"]
                `shouldBe` [ Fingerprint "ca978112ca1b"
                           , Fingerprint "4a99557e4033"
                           ]

        it "ignores newlines at the end" $
            fingerprint "abc\n\n" `shouldBe` fingerprint "abc"

        it "sees a newline in the middle" $
            fingerprint "a\n\nb" `shouldNotBe` fingerprint "a\nb"

{- | A name, a text, and the line and raw content of each level 1 or 2 ATX
heading that cmark's @--sourcepos@ XML has at the top level of that text. The
answers are cmark's: never edit one to turn a test green.
-}
recorded :: IO [(String, Text, [(Int, Text)])]
recorded =
    map read . lines <$> readFile "test/fixtures/cmark-0.31.1-headings.txt"

-- | The line and name of each heading 'split' cut at.
headingsOf :: Text -> [(Int, Text)]
headingsOf text =
    [ (line, name)
    | (line, Section {name = SectionName name}) <- zip starts sections
    , name /= "(start)"
    ]
  where
    sections = split text
    starts = scanl (+) 1 (map (Text.count "\n" . (.text)) sections)
