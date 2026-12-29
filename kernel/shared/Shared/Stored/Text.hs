-- | Text by what it may hold: one line, or kept word for word.
module Shared.Stored.Text (
    OneLine,
    oneLineText,
    parseOneLine,
    Verbatim,
    parseVerbatim,
    knownVerbatim,
    verbatimText,
    flattened,
    plainLine,
    labelledValue,
    withoutMarker,
) where

import Data.Char (isControl, isSpace)
import Data.Foldable (asum)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Shared.Stored.Words (breaksLine)

{- | Text with no line break, so a hand-back line that quotes it stays one
line (#360's wire format). Only 'parseOneLine' builds one.
-}
newtype OneLine = OneLine Text
    deriving stock (Eq, Show)

oneLineText :: OneLine -> Text
oneLineText (OneLine raw) = raw

parseOneLine :: Text -> Maybe OneLine
parseOneLine raw
    | Text.any breaksLine raw = Nothing
    | otherwise = Just (OneLine raw)

{- | Words as given: a character at least that is no space, line breaks kept.
Built by 'parseVerbatim' or, from words of the kernel's own, 'knownVerbatim'.
-}
newtype Verbatim = Verbatim Text
    deriving stock (Eq, Show)

parseVerbatim :: Text -> Maybe Verbatim
parseVerbatim raw
    | Text.all isSpace raw = Nothing
    | otherwise = Just (Verbatim raw)

-- | Words the kernel wrote itself, which are never blank.
knownVerbatim :: Text -> Verbatim
knownVerbatim raw = fromMaybe (error "knownVerbatim: blank") (parseVerbatim raw)

verbatimText :: Verbatim -> Text
verbatimText (Verbatim text) = text

-- | Text the run wrote itself, made one line: each line break a space.
flattened :: Text -> OneLine
flattened = OneLine . Text.map (\c -> if breaksLine c then ' ' else c)

{- | Anyone's text as a terminal may print it: each line break and each
control character a space, so no escape sequence gets through. For printing
only: a stored value keeps its text.
-}
plainLine :: Text -> OneLine
plainLine = OneLine . Text.map (\c -> if isControl c || breaksLine c then ' ' else c)

{- | What a line holds after this label, indented or as a @- @ or @* @ list
item, as agents write it. Unlike a git trailer, the nearest standard, it may
stand anywhere in the text, and its label may hold a space.
-}
labelledValue :: Text -> Text -> Maybe Text
labelledValue label =
    Text.stripPrefix label . withoutMarker ["- ", "* "] . Text.stripStart

-- | The line less the first of these list markers that opens it, and the space after it.
withoutMarker :: [Text] -> Text -> Text
withoutMarker markers line =
    maybe line Text.stripStart . asum . map (`Text.stripPrefix` line) $ markers
