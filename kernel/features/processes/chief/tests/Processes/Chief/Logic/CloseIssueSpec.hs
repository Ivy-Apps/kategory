module Processes.Chief.Logic.CloseIssueSpec (spec) where

import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, assert, cover, forAll)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Chief.Logic.CloseIssue
import Shared.Stored.StepArtifact (Repo (..), repoText)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "closing an issue" $ do
    describe "a repository named in the user's words" $ do
        for_
            [ "a/b"
            , "close the stale ones in a/b."
            , "a/b, then stop"
            , "(a/b)"
            , "in a/b: all of them"
            , "A/B"
            , "a/b#3"
            , "a/b.git"
            , "http://github.com/a/b"
            , "https://github.com/a/b.git"
            , "see https://GitHub.com/a/b/issues/3."
            , "github.com/a/b/issues/3"
            ]
            $ \words' -> it ("is a/b in: " <> Text.unpack words') $ namedIn words' ab `shouldBe` True

        for_
            [ ""
            , "a / b"
            , "a/b-c"
            , "x-a/b"
            , "a/b.c"
            , "x/a/b"
            , "a/b/c"
            , "@a/b"
            , "~a/b"
            , "a\\a/b"
            , "évia/b éa/b"
            , "evilgithub.com/a/b"
            , "github.com.evil/a/b"
            , "https://gitlab.com/a/b"
            , "https://a/b"
            , "http://a/b"
            , "git@github.com:a/b.git"
            , "https://github.com/x/a/b"
            ]
            $ \words' ->
                it ("is not a/b in: " <> Text.unpack words') $
                    namedIn words' ab `shouldBe` False

        it "is found between any other characters, in any case" $ hedgehog $ do
            repo <- forAll genRepo
            before' <- forAll (Gen.element apart)
            after' <- forAll (Gen.element apart)
            spelled <-
                forAll (Gen.element [Text.toUpper, Text.toLower, id] <*> pure (repoText repo))

            assert (namedIn ("close" <> before' <> spelled <> after' <> "now") repo)

        it "is never found inside a longer name" $ hedgehog $ do
            repo <- forAll genRepo
            let inName = Gen.text (Range.linear 0 3) (Gen.element nameChars)
            before' <- forAll inName
            after' <- forAll inName
            cover 10 "only before" (not (Text.null before') && Text.null after')
            cover 10 "only after" (Text.null before' && not (Text.null after'))

            -- Only a full stop or a colon that ends the words is no part of a name.
            let longer = not (Text.null before' && Text.all (`elem` (".:" :: String)) after')
            assert (namedIn (before' <> repoText repo <> after') repo /= longer)

    describe "an issue's reference" $ do
        it "is owner/name#number" $
            parseIssueRef "a/b#12" `shouldBe` Just (IssueRef ab 12)
        for_
            [ "a/b"
            , "a/b#"
            , "a/b#0"
            , "a/b#012"
            , "a/b#1#2"
            , "a#1"
            , "https://github.com/a/b/issues/1"
            ]
            $ \bad ->
                it ("is not " <> Text.unpack bad) $ parseIssueRef bad `shouldBe` Nothing

ab :: Repo
ab = Repo "a" "b"

-- | A repository whose name ends in a letter or a digit, so no suffix the match drops is its own.
genRepo :: Gen Repo
genRepo = Repo <$> part "-" <*> part "-._"
  where
    part inner = do
        start <- Gen.element edge
        middle <- Gen.text (Range.linear 0 4) (Gen.element (edge <> inner))
        end <- Gen.element edge
        pure (Text.singleton start <> middle <> Text.singleton end)
    edge = "abXY09" :: String

-- | Text that parts one word from the next.
apart :: [Text]
apart = [" ", "\n", ", ", " (", ") ", "\"", "'", "`", "#", "; ", "!"]

nameChars :: String
nameChars = "ab9é-_./\\@~:"
