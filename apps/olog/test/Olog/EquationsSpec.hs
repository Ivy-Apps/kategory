module Olog.EquationsSpec (spec) where

import Data.Either (isRight)
import Data.Text qualified as Text
import Hedgehog (assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Olog.D2 (Refusal (..))
import Olog.Equations
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the equations" $ do
    it "never hold a character that leaves the math block" $ hedgehog $ do
        source <-
            forAll . Gen.text (Range.linear 0 40) $
                Gen.frequency
                    [ (20, Gen.element @[] "x \\{}&=\n")
                    , (1, Gen.element openers)
                    ]
        let parsed = parseEquations source
        cover 10 "accepted" (isRight parsed)
        cover 10 "refused" (not (isRight parsed))
        case parsed of
            Right equations -> do
                assert (not (Text.any (`elem` openers) (equationsText equations)))
                equationsText equations === source
            Left refusal ->
                assert . Text.any (`elem` openers) $
                    Text.lines source !! (refusal.line - 1)

    it "say what to write for a |" $ do
        let refused = parseEquations "x = y\n|x|"
        either (.line) (const 0) refused `shouldBe` 2
        either (.message) (const "") refused
            `shouldSatisfy` Text.isInfixOf "\\lvert x \\rvert or \\mid"
  where
    openers = "|`@$" :: String
