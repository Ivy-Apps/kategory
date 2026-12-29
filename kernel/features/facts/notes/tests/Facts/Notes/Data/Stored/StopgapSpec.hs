-- | A stopgap's key, after OpenTelemetry's naming.
module Facts.Notes.Data.Stored.StopgapSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Notes.Data.Stored.Stopgap (parseStopgapKey, stopgapKeyText)
import Facts.Notes.Testlib.StopgapGen (genStopgapKeyText)
import Hedgehog (Gen, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Notes.Data.Stored.Stopgap" $
    describe "a key" $ do
        it "takes every key OpenTelemetry's naming allows, as written" . hedgehog $ do
            raw <- forAll genStopgapKeyText
            fmap stopgapKeyText (parseStopgapKey raw) === Just raw

        it "refuses a valid key broken in any one way" . hedgehog $ do
            raw <- forAll genStopgapKeyText
            broken <- forAll (Gen.element breaks >>= ($ raw))
            parseStopgapKey broken === Nothing

        it "takes these keys and refuses those" $ do
            map
                (fmap stopgapKeyText . parseStopgapKey)
                ["a", "a1", "http.request.method", "db.x_y.z9"]
                `shouldBe` map Just ["a", "a1", "http.request.method", "db.x_y.z9"]
            map
                parseStopgapKey
                [ ""
                , "1a"
                , "_a"
                , ".a"
                , "a."
                , "a_"
                , "a..b"
                , "a__b"
                , "a._b"
                , "a_.b"
                , "A"
                , "aB"
                , "a-b"
                , "a b"
                , "é"
                ]
                `shouldBe` replicate 15 Nothing
  where
    breaks :: [Text -> Gen Text]
    breaks =
        [ pure . Text.toUpper
        , \raw -> (<> raw) <$> Gen.element ["1", "_", "."]
        , \raw -> (raw <>) <$> Gen.element ["_", "."]
        , \raw -> (\d -> raw <> d <> "x") <$> Gen.element ["..", "__", "._", "_."]
        , \raw -> (\c -> raw <> Text.singleton c) <$> Gen.element ("-/ :Aé" :: String)
        , \_ -> pure ""
        ]
