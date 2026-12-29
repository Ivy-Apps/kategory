-- | The words of a search, and the ranking by them on real SQLite: the in-memory double has none.
module Engine.Store.SearchSpec (spec) where

import Data.Char (isAlphaNum, isAscii, isControl, isSpace)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (for_)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Store.Effects.Impl.Search (ranked)
import Engine.Store.Search (Doc (..), searchWords, wordText)
import Hedgehog (Gen, assert, cover, evalIO, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Engine.Store.Search" $ do
    describe "searchWords" $ do
        it "breaks words on white space, NUL and other control characters" $
            fmap (fmap wordText) (searchWords " P0\NULissues\troad\ESCmap\n")
                `shouldBe` NonEmpty.nonEmpty ["P0", "issues", "road", "map"]

        it "keeps every other character, and finds no word only in a blank text"
            . hedgehog
            $ do
                raw <- forAll genSearch
                let found = foldMap (map wordText . NonEmpty.toList) (searchWords raw)
                cover 1 "blank" (isNothing (searchWords raw))
                Text.concat found === Text.filter (not . breaks) raw
                assert (not (any Text.null found))

    describe "ranked" $ do
        it
            "ranks any texts by any words, each run once, and finds a text that is the words"
            . hedgehog
            $ do
                raw <- forAll genSearch
                docs <- forAll (Gen.list (Range.linear 0 6) genDoc)
                let hasToken = Text.any (\c -> isAscii c && isAlphaNum c) raw
                cover 30 "words with a letter or digit" hasToken
                cover 10 "words with a quote" (Text.any (== '"') raw)
                cover 5 "words with a NUL" (Text.any (== '\NUL') raw)
                for_ (searchWords raw) $ \words' -> do
                    runs <- evalIO (ranked words' (Doc "itself" raw : docs))
                    nubOrd runs === runs
                    assert (all (`elem` ("itself" : map (.run) docs)) runs)
                    assert (not hasToken || "itself" `elem` runs)

        it "finds a word with punctuation in it" $ do
            let docs =
                    [ Doc "issue" "fix #249 today"
                    , Doc "lead" "the chief's plan"
                    , Doc "other" "nothing"
                    ]
            search "#249" docs `shouldReturn` ["issue"]
            search "chief's" docs `shouldReturn` ["lead"]

        it "finds the other words beside one that is only punctuation" $
            search "--- roadmap" [Doc "a" "the roadmap", Doc "b" "nothing"]
                `shouldReturn` ["a"]

        it "ranks a text with one of two words below one with both" $
            search
                "issues roadmap"
                (Doc "one" "the issues here" : Doc "both" "issues roadmap here" : fillers)
                `shouldReturn` ["both", "one"]

        it "ranks a run by its best single text, not by how many match" $
            search
                "roadmap"
                ( [ Doc "many" ("roadmap " <> Text.replicate 6 "and more words ")
                  | _ <- [1 :: Int .. 3]
                  ]
                    <> [Doc "best" "roadmap"]
                    <> fillers
                )
                `shouldReturn` ["best", "many"]

        -- Two marks on one letter: remove_diacritics 1 leaves it as it is.
        it "finds a word typed without its diacritics" $
            search "tieng" [Doc "a" "Tiếng Việt", Doc "b" "nothing"]
                `shouldReturn` ["a"]

        it "keeps the order the texts came in on a tie" $ do
            let tied = [Doc run "the roadmap" | run <- ["b", "c", "a"]]
            search "roadmap" tied `shouldReturn` ["b", "c", "a"]
            search "roadmap" (reverse tied) `shouldReturn` ["a", "c", "b"]
  where
    breaks c = isSpace c || isControl c
    -- A word that half of the texts hold weighs nothing.
    fillers = [Doc "filler" "nothing to see" | _ <- [1 :: Int .. 10]]

-- | The runs a typed search finds, best first.
search :: Text -> [Doc] -> IO [Text]
search raw docs = foldMap (`ranked` docs) (searchWords raw)

genDoc :: Gen Doc
genDoc = Doc <$> Gen.element ["r1", "r2", "r3"] <*> genSearch

-- | Text as a person or a hostile caller types it: words, FTS5's syntax, separators and any character.
genSearch :: Gen Text
genSearch =
    Text.concat
        <$> Gen.list
            (Range.linear 0 12)
            ( Gen.frequency
                [ (4, Gen.element ["roadmap", "issues", "Tiếng", "#249", "chief's"])
                , (3, Gen.element ["AND", "OR", "NOT", "NEAR", "NEAR(", "text:", "rank", "run"])
                , (3, Gen.element ["'", "*", "^", "(", ")", "{", "}", "+", "-", ":", "\\"])
                , (3, Gen.element ["\"", "\"\"", "\"roadmap\""])
                , (4, Gen.element [" ", "\n", "\t", "\ESC", "\x85", "\xA0"])
                , (2, pure "\NUL")
                , (2, Text.singleton <$> Gen.unicode)
                ]
            )
