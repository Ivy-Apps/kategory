module Facts.Review.Data.Derived.PostPlanSpec (spec) where

import Data.Maybe (isJust)
import Data.Text qualified as Text
import Facts.Review.Data.Derived.PostPlan (
    bodyBytes,
    bodyLimit,
    bodyText,
    commentsPerReview,
    parseBody,
    postPart,
    withLine,
 )
import Facts.Review.Testlib.PostPlanGen (anInline, body)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Facts.Review.Data.Derived.PostPlan" $ do
    describe "postPart" $ do
        it "takes commentsPerReview inline comments" $
            postPart (body "s") (replicate commentsPerReview anInline) []
                `shouldSatisfy` isJust

        it "refuses one inline comment more" $
            postPart (body "s") (replicate (commentsPerReview + 1) anInline) []
                `shouldBe` Nothing

    describe "withLine" $ do
        it "ends the body with the line after a blank line" $
            bodyText (withLine (body "Summary.") "Not posted.")
                `shouldBe` "Summary.\n\nNot posted."

        it "cuts a full body's text on a character to keep the line within bodyLimit" $ do
            let full = bodyText (withLine twoByteBody "Not posted.")
                twoByteBody = body (Text.replicate (bodyLimit `div` 2) "é")
            bodyBytes full `shouldSatisfy` (<= bodyLimit)
            full `shouldSatisfy` Text.isSuffixOf "é\n\nNot posted."

    describe "parseBody" $ do
        it "takes bodyLimit bytes, line breaks included" $
            parseBody ("a\n" <> Text.replicate (bodyLimit - 2) "x") `shouldSatisfy` isJust

        it "counts UTF-8 bytes, not characters" $
            parseBody (Text.replicate (bodyLimit `div` 2 + 1) "é") `shouldBe` Nothing

        it "refuses a blank body" $
            parseBody " \n\t" `shouldBe` Nothing
