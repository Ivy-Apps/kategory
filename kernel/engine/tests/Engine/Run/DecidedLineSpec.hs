module Engine.Run.DecidedLineSpec (spec) where

import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.DecidedLine (DecidedLine (..), parseDecidedLine)
import Engine.Run.Stored.Weight (Weight (..))
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Text (knownVerbatim)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "parseDecidedLine" $ do
    for_ labels $ \(label, weight) -> do
        it
            ( "reads the words after "
                <> Text.unpack label
                <> ", stripped, in a list or indented too"
            )
            . hedgehog
            $ do
                opening <- forAll (Gen.element ["", "  ", "- ", "* ", "  *  "])
                gap <- forAll (Gen.element ["", " ", "  "])
                said <-
                    forAll (Text.strip <$> Gen.filter (not . Text.null . Text.strip) genWords)
                parseDecidedLine (opening <> label <> gap <> said <> " ")
                    === Just (Said weight (knownVerbatim said))

        it ("reads " <> Text.unpack label <> " with no words as blank") $
            map (parseDecidedLine . (label <>)) ["", "  "]
                `shouldBe` [Just Blank, Just Blank]

    it "reads no other line" $
        map
            parseDecidedLine
            [ ""
            , "I Decided: x"
            , "decided: x"
            , "+ Decided: x"
            , "Decided x"
            , "Decided MAJOR: x"
            ]
            `shouldBe` replicate 6 Nothing

    it "never fails on any text" . hedgehog $ do
        line <- forAll (Gen.text (Range.linear 0 40) Gen.unicodeAll)
        case parseDecidedLine line of
            Just Blank -> pure ()
            Just (Said _ _) -> pure ()
            Nothing -> pure ()
  where
    genWords = Gen.text (Range.linear 1 40) Gen.unicode

labels :: [(Text, Weight)]
labels = [("Decided:", Routine), ("Decided IMPORTANT:", Important)]
