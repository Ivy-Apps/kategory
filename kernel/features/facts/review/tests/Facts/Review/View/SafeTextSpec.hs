module Facts.Review.View.SafeTextSpec (spec) where

import Control.Monad (guard)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.View.SafeText (codeSpan)
import Hedgehog (annotate, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Review.View.SafeText" $ do
    it
        "fences a code span one backtick past the longest run, padded where a backtick or space edges it"
        $ map
            codeSpan
            ["src/a.ts", "a ``b`` c", "`x`", " a ", "   ", "<!-- review:F1 -->"]
            `shouldBe` [ "`src/a.ts`"
                       , "```a ``b`` c```"
                       , "`` `x` ``"
                       , "`  a  `"
                       , "`   `"
                       , "`<\x200B!-- review:F1 -->`"
                       ]

    it
        "law: a code span shows its one line of text as written, but for zero-width spaces, and spells no marker"
        $ hedgehog
        $ do
            quote <-
                forAll
                    ( Text.concat
                        <$> Gen.list
                            (Range.linear 1 8)
                            (Gen.element ["`", "``", "```", " ", "<!--", "-->", "<", "@", "&", "a", "\\"])
                    )
            let posted = codeSpan quote
                visible = Text.filter (/= '\x200B')
            cover 5 "the text starts or ends with a backtick" $
                any
                    (\edge -> edge quote == Just '`')
                    [fmap fst . Text.uncons, fmap snd . Text.unsnoc]
            cover 5 "the text holds a comment opener" ("<!--" `Text.isInfixOf` quote)
            annotate (Text.unpack posted)
            fmap visible (codeSpanContent posted) === Just (visible quote)
            assert (not ("<!--" `Text.isInfixOf` posted))

{- | A CommonMark code span's content (0.31.2 §6.1), when the text is one
whole span: the opening backtick run, then content with no run of that
length, then the closing run; one space stripped from each side when both
are spaces and the content is not all spaces.
-}
codeSpanContent :: Text -> Maybe Text
codeSpanContent spanText = do
    let (fence, rest) = Text.span (== '`') spanText
    guard (not (Text.null fence) && Text.takeWhileEnd (== '`') rest == fence)
    inner <- Text.stripSuffix fence rest
    guard (not (Text.null inner))
    guard (fence `notElem` filter ("`" `Text.isPrefixOf`) (Text.group inner))
    pure $
        if " " `Text.isPrefixOf` inner
            && " " `Text.isSuffixOf` inner
            && Text.any (/= ' ') inner
            then Text.drop 1 (Text.dropEnd 1 inner)
            else inner
