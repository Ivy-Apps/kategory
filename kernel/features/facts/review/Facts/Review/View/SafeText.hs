{- | Words an agent wrote, made safe to post on GitHub. Markdown is CommonMark
0.31.2 with GitHub's extensions.
-}
module Facts.Review.View.SafeText (
    decisionText,
    codeFenced,
    codeSpan,
    reviewerText,
    unescapeReviewerText,
    linkText,
    unescapeLinkText,
    capped,
    truncation,
    truncationNote,
    pingless,
) where

import Data.Char (isAlphaNum, isAscii, toLower)
import Data.Function (on)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Data.Derived.PostPlan (bodyBytes, bodyLimit)
import Shared.Show (prefixWithin)
import Shared.Stored.StepArtifact (NonBlank, nonBlankText, parseNonBlank)
import Shared.Stored.Text (Verbatim, oneLineText, plainLine, verbatimText)
import Shared.Stored.Words (tshow)

{- | An agent's words as one line of a PR's decision list. They ping no one,
open no HTML, load no image, break no bold around them, close no issue and
send no escape sequence to a terminal, yet @#12@ still links. Not for reading
back: it has no inverse.

The caller's contract: one 'decisionText' per block, such as a list item. It
stands after a fixed label and is the last thing in the block but for a
closing @**@. The label stands inside the bold: @**IMPORTANT: \<words\>**@.
Never in a table cell, which a @|@ in the words would split.

It disarms characters and parses no Markdown (GFM 0.29):

- The cut comes first, so it splits no escape, and a keyword it leaves at the
  end is still broken.
- A zero-width space follows each character that could start a mention, a
  character reference (§6.2), raw HTML (§6.10), a backslash escape (§6.1) or
  an image (§6.7).
- @*@ becomes its look-alike U+2217 and not @\\*@: the autolink of a bare URL
  (§6.9) takes the backslash in, and the star is live again.
- The end is a space, which ends a bare URL, then a zero-width space, as a
  closing @**@ may not follow whitespace (§6.4).
-}
decisionText :: Verbatim -> Text
decisionText =
    (<> Text.pack [' ', zeroWidthSpace])
        . keywordless
        . Text.replace "*" "\x2217"
        . spacedAfter (['<', '\\', '!'] <> spaced)
        . capped
        . oneLineText
        . plainLine
        . verbatimText

{- | No whole closing keyword left: a zero-width space follows its first letter.
One inside a longer word stays, so @acme\/bugfix#12@ still links.
-}
keywordless :: Text -> Text
keywordless = foldMap broken . Text.groupBy ((==) `on` inWord)
  where
    inWord c = isAscii c && isAlphaNum c
    broken run
        | Text.toLower run `elem` closingKeywords =
            Text.take 1 run <> Text.singleton zeroWidthSpace <> Text.drop 1 run
        | otherwise = run

{- | The words GitHub closes an issue on, before its number:
https://docs.github.com/en/issues/tracking-your-work-with-issues/using-issues/linking-a-pull-request-to-an-issue
-}
closingKeywords :: [Text]
closingKeywords =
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

{- | One line of text in a code span, shown as written (CommonMark 0.31.2
§6.1): a path, or a quote of any line. The fence is one backtick longer than
the longest backtick run inside, so none ends the span early. A space pads
both sides when the text starts or ends with a backtick, which would join the
fence, or starts and ends with a space, which the span strips; an all-space
text is never stripped, so it gets none. A backslash escape shows literally
in a span, so the text gets none. It pings no one ('pingless'), and a @<!--@
gets a zero-width space, so it never spells a marker to a reader of the raw
body. A path holds no backtick ('parsePath'), so its span is one backtick
each side.
-}
codeSpan :: Text -> Text
codeSpan text = fence <> pad <> markerless (pingless text) <> pad <> fence
  where
    fence = Text.replicate (longestBacktickRun text + 1) "`"
    pad
        | "`" `Text.isPrefixOf` text || "`" `Text.isSuffixOf` text = " "
        | " " `Text.isPrefixOf` text
            && " " `Text.isSuffixOf` text
            && Text.any (/= ' ') text =
            " "
        | otherwise = ""
    markerless = Text.replace "<!--" (Text.pack ['<', zeroWidthSpace, '!', '-', '-'])

{- | Text as written, in a code fence longer than any backtick run in it, so
nothing in it closes the fence (CommonMark 0.31.2 §4.5). A lone CR ends a
line too (§2.1), so each becomes a line break an indenting caller sees.
-}
codeFenced :: Text -> Text
codeFenced body =
    Text.intercalate "\n" ([fence] <> lines' <> [fence])
  where
    lines' = Text.lines . Text.replace "\r" "\n" . Text.replace "\r\n" "\n" $ body
    fence = Text.replicate (max 3 (longestBacktickRun body + 1)) "`"

-- | The length of the longest run of backticks in the text, 0 for none.
longestBacktickRun :: Text -> Int
longestBacktickRun =
    maximum . (0 :) . map Text.length . filter ("`" `Text.isPrefixOf`) . Text.group

{- | Reviewer or lead text, made safe to post: it pings no one ('pingless'),
it can neither open a comment nor close one, so it cannot forge or hide a
marker, nor open or close a collapsed block, and a line it starts can open no
code fence or HTML block that would swallow the rest (CommonMark 0.31.2 §4.5,
§4.6). The text is one line, as 'NonBlank' holds it. Trap: an escaped @<!--@
inside a code span shows as @&lt;!--@.
-}
reviewerText :: NonBlank -> Text
reviewerText = leading . html . pingless . capped . Text.stripStart . nonBlankText
  where
    leading text
        | startsBlockEscaped text = "\\" <> text
        | otherwise = text

{- | 'reviewerText' undone, each step in reverse order: its inverse but for
leading spaces, which it strips.
-}
unescapeReviewerText :: Text -> Maybe NonBlank
unescapeReviewerText = parseNonBlank . unpingless . unhtml . leading
  where
    leading text = case Text.stripPrefix "\\" text of
        Just rest | startsBlockEscaped rest -> rest
        _ -> text

{- | Whether a line starting with the text, its leading backslashes dropped,
opens a block: 'reviewerText' escapes it with one more backslash, so a text
that already starts with one reads back whole.
-}
startsBlockEscaped :: Text -> Bool
startsBlockEscaped = startsBlock . Text.dropWhile (== '\\')

{- | Reviewer text as a link's text: 'reviewerText''s escapes, with every
backslash, backtick and bracket backslash-escaped, so it neither ends the
link text nor opens a code span that would hide its end (CommonMark 0.31.2
§2.4, §6.3).
-}
linkText :: NonBlank -> Text
linkText = brackets . html . pingless . capped . Text.stripStart . nonBlankText
  where
    brackets =
        Text.concatMap
            (\c -> if c `elem` linkSpecial then Text.pack ['\\', c] else Text.singleton c)

-- | 'linkText' undone, as near its inverse as 'unescapeReviewerText' is.
unescapeLinkText :: Text -> Maybe NonBlank
unescapeLinkText = parseNonBlank . unpingless . unhtml . Text.pack . unbracket . Text.unpack
  where
    unbracket = \case
        '\\' : c : rest | c `elem` linkSpecial -> c : unbracket rest
        c : rest -> c : unbracket rest
        [] -> []

linkSpecial :: [Char]
linkSpecial = ['\\', '`', '[', ']']

{- | Raw model-written text cut to 'textCap' bytes, on a character, with how
many bytes it cut: escaped later, it still bounds the body it lands in.
-}
capped :: Text -> Text
capped raw
    | bodyBytes raw <= textCap = raw
    | otherwise = truncation raw (prefixWithin textCap raw)

-- | The kept start of a text, then how many bytes of it were cut.
truncation :: Text -> Text -> Text
truncation raw kept = kept <> truncationNote (bodyBytes raw - bodyBytes kept)

truncationNote :: Int -> Text
truncationNote cut = "... (truncated, " <> tshow cut <> " bytes)"

{- | The raw bytes of one model-written text. Escaping grows a byte to 4 at
most (an at sign or @&@ gains a 3-byte zero-width space, 'pingless'), and
one body holds at most 5 such texts: a title, the why's first sentence and
its rest, a fix and a quote. So they take at most 5/6 of a body, which
leaves a sixth for headers, links and markers: any one finding's bullet
and comment always fit an empty part.
-}
textCap :: Int
textCap = bodyLimit `div` (escapeGrowth * (textsPerBody + 1))
  where
    escapeGrowth = 4
    textsPerBody = 5

{- | Model-written text that pings no one, wherever it lands: code span,
fence, URL, HTML tag or plain text. A zero-width space follows every at sign,
the fullwidth and small ones too, and every @&@, so no character reference
(@&#64;@, @&commat;@) can spell one (CommonMark 0.31.2 §2.5). GitHub links a
mention only when a name follows its at sign directly. The space is a raw
character, not Renovate's @&#8203;@: an entity shows as written in code, so
it would have to tell code apart, and a backslash before the @\@@ or a
backtick in an autolink or tag would fool it. The cost: a URL or an email
address with an at sign or @&@ no longer links, and a copied name holds the
space.
-}
pingless :: Text -> Text
pingless = spacedAfter spaced

-- | A zero-width space after each of the characters.
spacedAfter :: [Char] -> Text -> Text
spacedAfter chars =
    Text.concatMap
        (\c -> if c `elem` chars then Text.pack [c, zeroWidthSpace] else Text.singleton c)

-- | 'pingless' undone: the space after each character it spaced, and only that.
unpingless :: Text -> Text
unpingless = Text.pack . go . Text.unpack
  where
    go = \case
        c : space : rest | c `elem` spaced, space == zeroWidthSpace -> c : go rest
        c : rest -> c : go rest
        [] -> []

-- | The at signs, and @&@, which starts a character reference.
spaced :: [Char]
spaced = ['@', '＠', '﹫', '&']

zeroWidthSpace :: Char
zeroWidthSpace = '\x200B'

-- | No @<!--@, @-->@, @<details@ nor @</details@ left in the text.
html :: Text -> Text
html = Text.replace "-->" "--&gt;" . openers "<" "&lt;"

unhtml :: Text -> Text
unhtml = openers "&lt;" "<" . Text.replace "--&gt;" "-->"

-- | Each @from@ before text that 'opens' a comment or a collapsed block, as @to@.
openers :: Text -> Text -> Text -> Text
openers from to text = case Text.splitOn from text of
    start : rest ->
        start <> foldMap (\part -> (if opens part then to else from) <> part) rest
    [] -> text

-- | Whether a line starting with the text opens a code fence or an HTML block.
startsBlock :: Text -> Bool
startsBlock text = any (`Text.isPrefixOf` text) ["```", "~~~", "<"]

-- | Whether text after a @<@ opens or closes a comment or a collapsed block.
opens :: Text -> Bool
opens part = any (`Text.isPrefixOf` Text.map toLower part) ["!--", "details", "/details"]
