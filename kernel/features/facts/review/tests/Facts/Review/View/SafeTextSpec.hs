module Facts.Review.View.SafeTextSpec (spec) where

import Control.Monad (guard)
import Data.Char (isAlphaNum, isAscii, isControl, toUpper)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.View.SafeText (codeSpan, decisionText)
import Hedgehog (Gen, annotate, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Text (Verbatim, knownVerbatim, parseVerbatim, verbatimText)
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

    describe "decisionText" $ do
        it "law: any words are one line, with no control character" $ hedgehog $ do
            words' <- forAll genWords
            cover 20 "the words hold a line break" $
                Text.any (`elem` lineBreaks) (verbatimText words')
            cover 10 "the words hold another control character" $
                Text.any (`elem` controls) (verbatimText words')
            Text.filter unprintable (decisionText words') === ""

        it "turns an escape sequence into plain text" $
            decisionText (knownVerbatim "a\ESC[31mb\x9B\&2J\tc\DEL")
                `shouldBe` "a [31mb 2J c  \x200B"

        it
            "law: a zero-width space follows every character that starts a mention, a reference, HTML, an escape or an image"
            $ hedgehog
            $ do
                words' <- forAll genWords
                let line = decisionText words'
                    starters = ['@', '＠', '﹫', '&', '<', '\\', '!']
                cover 50 "the words hold one" $
                    Text.any (`elem` starters) (verbatimText words')
                annotate (Text.unpack line)
                [ (c, next)
                  | (c, next) <- Text.zip line (Text.drop 1 line)
                  , c `elem` starters
                  , next /= '\x200B'
                  ]
                    === []

        it "law: no whole closing keyword is left, in any case" $ hedgehog $ do
            words' <- forAll genWords
            cover 20 "the words hold one" $
                not (null (wholeKeywords (verbatimText words')))
            wholeKeywords (decisionText words') === []

        it "law: no star is left, and the end lets a closing ** close the bold" $ hedgehog $ do
            words' <- forAll genWords
            let line = decisionText words'
            cover 10 "the words hold a star" ("*" `Text.isInfixOf` verbatimText words')
            Text.filter (== '*') line === ""
            -- The space ends a bare URL; the last character is no whitespace.
            Text.takeEnd 2 line === " \x200B"

        it "keeps the end safe for words that are one line separator alone" $
            decisionText (knownVerbatim "\x2028") `shouldBe` "  \x200B"

        it
            "law: short words read as written, a line break or control character as a space"
            $ hedgehog
            $ do
                words' <- forAll genShortWords
                let shown =
                        Text.replace "\x2217" "*" . Text.filter (/= '\x200B') . decisionText $ words'
                    asSpace c = if unprintable c then ' ' else c
                shown === Text.map asSpace (verbatimText words') <> " "

        it "keeps an issue link whole" $
            map
                (decisionText . knownVerbatim)
                [ "See #12"
                , "owner/repo#12"
                , "acme/bugfix#12"
                , "https://github.com/o/r/issues/12"
                ]
                `shouldBe` [ "See #12 \x200B"
                           , "owner/repo#12 \x200B"
                           , "acme/bugfix#12 \x200B"
                           , "https://github.com/o/r/issues/12 \x200B"
                           ]

        it "breaks a closing keyword before an issue, and keeps the issue's link" $
            map (decisionText . knownVerbatim) ["Fixes #12", "CLOSES: #12"]
                `shouldBe` ["F\x200Bixes #12 \x200B", "C\x200BLOSES: #12 \x200B"]

        it "cuts a long text before it escapes it" $
            decisionText (knownVerbatim (Text.replicate 2540 "@"))
                `shouldBe` Text.replicate 2500 "@\x200B" <> "... (truncated, 40 bytes) \x200B"

-- | Words of any length: short ones, or enough of them to be cut.
genWords :: Gen Verbatim
genWords =
    Gen.choice
        [ genShortWords
        , knownVerbatim . Text.replicate 2500 . verbatimText <$> genShortWords
        ]

-- | Words 'decisionText' does not cut, of what GitHub gives a meaning.
genShortWords :: Gen Verbatim
genShortWords =
    Gen.mapMaybe
        parseVerbatim
        (Text.concat <$> Gen.list (Range.linear 1 12) fragment)
  where
    fragment =
        Gen.frequency
            [ (3, Gen.element hostile)
            , (1, Text.singleton <$> Gen.element lineBreaks)
            , (1, Text.singleton <$> Gen.element controls)
            , (1, anyCase =<< Gen.element nineKeywords)
            , (1, Gen.element [" ", "a", "#12", ": "])
            ]
    hostile =
        ["@", "＠", "﹫", "@bob", "&#64;", "&", "<b>", "<!--", "-->", "</details>"]
            <> ["*", "**", "\\", "\\*", "~", "~~", "`", "``", "![x](u)", "!"]
            <> ["https://x.io/a", "https://x.io/*", "acme/bugfix#12"]
    anyCase = fmap Text.pack . traverse (\c -> Gen.element [c, toUpper c]) . Text.unpack

-- | The closing keywords that stand as a whole run of ASCII letters and digits.
wholeKeywords :: Text -> [Text]
wholeKeywords =
    filter ((`elem` nineKeywords) . Text.toLower)
        . Text.split (\c -> not (isAscii c && isAlphaNum c))

nineKeywords :: [Text]
nineKeywords =
    [ "close"
    , "closes"
    , "closed"
    , "fix"
    , "fixes"
    , "fixed"
    , "resolve"
    , "resolves"
    , "resolved"
    ]

lineBreaks :: [Char]
lineBreaks = ['\n', '\v', '\f', '\r', '\x85', '\x2028', '\x2029']

-- | Control characters that break no line: those that open an escape sequence among them.
controls :: [Char]
controls = ['\0', '\a', '\b', '\t', '\ESC', '\DEL', '\x9B', '\x9D']

unprintable :: Char -> Bool
unprintable c = isControl c || c `elem` lineBreaks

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
