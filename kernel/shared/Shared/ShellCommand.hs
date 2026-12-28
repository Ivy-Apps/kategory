{- | A shell command read into its simple commands, only as far as is simple:
split at @&&@, @||@, @;@, @|@, @&@ and newlines, quotes and redirections
read, comments and here-documents' bodies skipped.

What this reader leaves be is 'Nothing' for the whole command: a subshell, a
substitution by @$(@ or a backtick, an open quote, a here-string, a
here-document with no end or a second one on its line. A variable is not
expanded: it stays in its word as written.
-}
module Shared.ShellCommand (
    Segment (..),
    segments,
) where

import Data.Char (isDigit, isSpace)
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text

-- | A simple command: its text as written, and its words, quotes read and redirections dropped.
data Segment = Segment {written :: Text, tokens :: [Text]}

-- | Reading so far: the segments done, then the current one's text and words, each reversed.
data Acc = Acc {done :: [Segment], raw :: String, ws :: [String], word :: Maybe String}

-- | A command's simple commands, those with words; 'Nothing' for syntax this reader leaves be.
segments :: Text -> Maybe [Segment]
segments = fmap (reverse . (.done) . close) . scan (Acc [] "" [] Nothing) . Text.unpack

scan :: Acc -> String -> Maybe Acc
scan acc = \case
    [] -> Just acc
    '\'' : rest -> case break (== '\'') rest of
        (quoted, '\'' : after) -> scan (wrote ('\'' : quoted <> "'") (inWord quoted acc)) after
        _ -> Nothing
    '"' : rest -> doubleQuoted acc "" "" rest
    '$' : '\'' : rest -> ansiQuoted acc "" "" rest
    -- A line continuation is no character at all.
    '\\' : '\n' : rest -> scan acc rest
    '\\' : c : rest -> scan (wrote ['\\', c] (inWord [c] acc)) rest
    '`' : _ -> Nothing
    '$' : '(' : _ -> Nothing
    '(' : _ -> Nothing
    ')' : _ -> Nothing
    '<' : '<' : rest -> heredoc acc rest
    '&' : '&' : rest -> scan (close acc) rest
    '|' : '|' : rest -> scan (close acc) rest
    '&' : '>' : rest -> redirect "&>" acc rest
    c : rest
        | c `elem` ['<', '>'] -> redirect [c] (dropFd acc) rest
        | c `elem` [';', '|', '&', '\n'] -> scan (close acc) rest
        | isSpace c -> scan (wrote [c] (endWord acc)) rest
        | c == '#', Nothing <- acc.word -> scan acc (dropWhile (/= '\n') rest)
        | otherwise -> scan (wrote [c] (inWord [c] acc)) rest

{- | A here-document: its operator and delimiter stay in the written text;
its body, the lines up to the delimiter's own, is no command. A line with
another here-document, or a body with no end, is left be.
-}
heredoc :: Acc -> String -> Maybe Acc
heredoc acc input = case (delimiter, break (== '\n') afterMarker) of
    (_ : _, (line, '\n' : body))
        | not ("<<" `isInfixOf` line)
        , (_, _ : after) <- break ((== delimiter) . stripTabs) (lines body) ->
            scan
                (wrote ("<<" <> dash <> spaces <> marker) (endWord acc))
                (line <> "\n" <> unlines after)
    _ -> Nothing
  where
    -- @<<-@ strips the body's leading tabs, the delimiter's line's too.
    (dash, afterDash) = span (== '-') input
    (spaces, afterSpaces) = span (== ' ') afterDash
    (marker, afterMarker) = break endsWord afterSpaces
    delimiter = filter (`notElem` ['\'', '"', '\\']) marker
    stripTabs = if null dash then id else dropWhile (== '\t')

-- | Inside double quotes: the word's text so far and the text as written, each reversed.
doubleQuoted :: Acc -> String -> String -> String -> Maybe Acc
doubleQuoted acc value text = \case
    '"' : rest -> scan (wrote ('"' : reverse text <> "\"") (inWord (reverse value) acc)) rest
    '\\' : c : rest
        | c `elem` ['"', '\\', '$', '`'] ->
            doubleQuoted acc (c : value) (c : '\\' : text) rest
        | otherwise -> doubleQuoted acc (c : '\\' : value) (c : '\\' : text) rest
    -- A substitution may nest quotes this reader would misread.
    '`' : _ -> Nothing
    '$' : '(' : _ -> Nothing
    c : rest -> doubleQuoted acc (c : value) (c : text) rest
    [] -> Nothing

{- | Inside @$'...'@ (XCU 2.2.4): the word's text so far and the text as
written, each reversed. It reads the escapes a fix line's words carry,
@\\n@, @\\t@, @\\\\@, @\\'@ and @\\"@; any other stays as written, a
backslash and its character, as bash leaves an unknown one.
-}
ansiQuoted :: Acc -> String -> String -> String -> Maybe Acc
ansiQuoted acc value text = \case
    '\'' : rest -> scan (wrote ("$'" <> reverse text <> "'") (inWord (reverse value) acc)) rest
    '\\' : c : rest -> ansiQuoted acc (escaped c <> value) (c : '\\' : text) rest
    c : rest -> ansiQuoted acc (c : value) (c : text) rest
    [] -> Nothing
  where
    escaped = \case
        'n' -> "\n"
        't' -> "\t"
        c
            | c `elem` ['\\', '\'', '"'] -> [c]
            | otherwise -> [c, '\\']

{- | A redirection, out of the words: its operator's rest (@>>@, @>&@) and
its target word, kept in the written text. A target quoted whole, as a
fix line quotes a path, is read to its closing quote, spaces and all.
-}
redirect :: String -> Acc -> String -> Maybe Acc
redirect operator acc input = scan (wrote (operator <> more <> spaces <> target) (endWord acc)) after
  where
    (more, afterOperator) = span (`elem` ['>', '&', '|']) input
    (spaces, afterSpaces) = span (== ' ') afterOperator
    (target, after) = case afterSpaces of
        quote : rest
            | quote `elem` ['"', '\'']
            , (quoted, closing : after') <- break (== quote) rest ->
                (quote : quoted <> [closing], after')
        _ -> break endsWord afterSpaces

-- | Whether this character, unquoted, ends a word: a space or an operator's.
endsWord :: Char -> Bool
endsWord c = isSpace c || c `elem` [';', '|', '&', '<', '>', '(', ')']

-- | The file descriptor a redirection names (@2>@) is no word.
dropFd :: Acc -> Acc
dropFd acc = case acc.word of
    Just fd | all isDigit fd -> acc {word = Nothing}
    _ -> endWord acc

wrote :: String -> Acc -> Acc
wrote text acc = acc {raw = reverse text <> acc.raw}

inWord :: String -> Acc -> Acc
inWord text acc = acc {word = Just (reverse text <> fromMaybe "" acc.word)}

endWord :: Acc -> Acc
endWord acc = case acc.word of
    Just w -> acc {ws = reverse w : acc.ws, word = Nothing}
    Nothing -> acc

-- | The current simple command done; one with no words is none.
close :: Acc -> Acc
close acc = Acc (segment <> acc.done) "" [] Nothing
  where
    ended = endWord acc
    segment = case reverse ended.ws of
        [] -> []
        found -> [Segment (Text.strip (Text.pack (reverse ended.raw))) (map Text.pack found)]
