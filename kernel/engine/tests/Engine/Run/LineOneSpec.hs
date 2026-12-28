module Engine.Run.LineOneSpec (spec) where

import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Codec (tokenWordText)
import Engine.Run.LineOne (lineOne, lineOneWord, tokenSplit)
import Engine.Run.Stored.Span (TokenWord (..))
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Engine.Run.LineOne" $ do
    it "reads the token word whatever payload and lines follow it" . hedgehog $ do
        word <- forAll Gen.enumBounded
        payload <- forAll $ Gen.text (Range.linear 0 40) Gen.unicode
        below <- forAll $ Gen.list (Range.linear 0 4) genLine

        let top = tokenWordText word <> " " <> payload

        cover 30 "lines below" (not (null below))
        lineOneWord (Text.intercalate "\n" (top : below)) === Just word

    it "drops the HANDBACK prefix of a pasted delivery" $
        lineOne "HANDBACK READY done\nBrief: v1"
            `shouldBe` ("READY done", ["Brief: v1"])

    it "reads the token word past the HANDBACK prefix" $
        lineOneWord "HANDBACK BLOCKED no key" `shouldBe` Just BlockedWord

    it "reads a token with a colon as the bare token" $
        lineOneWord "READY: done" `shouldBe` Just ReadyWord

    it "splits line 1 into its first word and the payload past one space" $
        tokenSplit "AWAIT ci #12" `shouldBe` ("AWAIT", "ci #12")

    it "reads an empty text as an empty line 1 with nothing below" $
        lineOne "" `shouldBe` ("", [])

    it "finds no token word in a line 1 that opens with none" $
        mapMaybe
            lineOneWord
            [ ""
            , "All done.\nREADY done"
            , "\nREADY done"
            , "ready done"
            , "READY:: done"
            , "READYdone"
            ]
            `shouldBe` []

-- | A line below line 1: any text, or one that would read as a line 1 itself.
genLine :: Gen Text
genLine =
    Gen.choice
        [ Gen.text (Range.linear 0 40) Gen.unicode
        , (<> " done") . tokenWordText <$> Gen.enumBounded
        ]
