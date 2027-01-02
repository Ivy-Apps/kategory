{- | A report an agent handed back, as the facts the run keeps of it. Total:
any text gives facts, and no line of it with words is lost.
-}
module Facts.Notes.Logic.Report (reportFacts) where

import Control.Monad ((<=<))
import Data.Bifunctor qualified as Bifunctor
import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.List (mapAccumL)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Notes.Data.Stored.Fact (Fact (..), Origin, Piece (..))
import Shared.Stored.StepArtifact (NonBlank, parseNonBlank)
import Shared.Stored.Text (parseVerbatim, withoutMarker)

{- | Each numbered line with the lines that continue it, in order, then all
the other lines as one: the whole report, as it is, when it numbers none.
Blank lines part the pieces and are in none of them.
-}
reportFacts :: (Piece -> Origin) -> Text -> [Fact]
reportFacts origin report = case numberedOf marked of
    [] -> fact Remainder report
    items ->
        foldMap (fact NumberedLine . joined) items
            <> fact Remainder (joined [line | (Aside, line) <- marked])
  where
    marked = marks report
    joined = Text.intercalate "\n"
    fact piece text =
        [ Fact {text = said, source = source, origin = origin piece, cited = []}
        | Just said <- [parseVerbatim text]
        ]
      where
        source = case piece of
            NumberedLine -> firstSource text
            -- Many lines, so no one source is theirs.
            Remainder -> Nothing

-- | What a line with words is to the numbered lines.
data Mark = Starts | Continues | Aside

-- | Where the reading is: in a numbered line's text, past a blank line after it, or in none.
data Reading = InItem | PastBlank | Outside

-- | The lines with words, each marked.
marks :: Text -> [(Mark, Text)]
marks =
    mapMaybe (\(mark, line) -> (,line) <$> mark)
        . snd
        . mapAccumL
            (\reading line -> Bifunctor.second (,line) (step reading line))
            Outside
        . Text.lines
  where
    step reading line
        | Text.all isSpace line = case reading of
            InItem -> (PastBlank, Nothing)
            PastBlank -> (PastBlank, Nothing)
            Outside -> (Outside, Nothing)
        | isNumbered line = (InItem, Just Starts)
        | continues reading line = (InItem, Just Continues)
        | otherwise = (Outside, Just Aside)
    continues reading line = case reading of
        InItem -> not (opensSection line)
        PastBlank -> " " `Text.isPrefixOf` line && not (opensSection line)
        Outside -> False

-- | A 'Continues' line always follows its 'Starts' with none between them but its own.
numberedOf :: [(Mark, Text)] -> [[Text]]
numberedOf = \case
    [] -> []
    (Starts, line) : rest -> (line : [more | (Continues, more) <- own]) : numberedOf after
      where
        (own, after) = span (isContinued . fst) rest
    (Continues, _) : rest -> numberedOf rest
    (Aside, _) : rest -> numberedOf rest
  where
    isContinued = \case
        Continues -> True
        Starts -> False
        Aside -> False

-- | @1. @ or @12) @, as a list item or bold too, indented by three spaces at most as in Markdown.
isNumbered :: Text -> Bool
isNumbered line =
    Text.length indent <= 3
        && Text.length digits `elem` [1, 2]
        && any closes (Text.uncons after)
  where
    (indent, item) = Text.span (== ' ') line
    (digits, after) = Text.span isDigit (unbold (withoutMarker ["- ", "* "] item))
    closes (mark, text) =
        mark `elem` (".)" :: String)
            && any (isSpace . fst) (Text.uncons (unbold text))
    unbold text = fromMaybe text (Text.stripPrefix "**" text)

-- | A heading, or the label of what a report says past its facts.
opensSection :: Text -> Bool
opensSection line = "#" `Text.isPrefixOf` line || any opens labels
  where
    said = Text.toLower (Text.dropWhile (not . isWord) line)
    opens label = case Text.stripPrefix label said of
        Just after -> all (not . isWord . fst) (Text.uncons after)
        Nothing -> False
    isWord c = isAlphaNum c || c == '_'
    labels =
        [ "unknown"
        , "not checked"
        , "note"
        , "notes"
        , "gap"
        , "decided"
        , "open"
        , "path"
        , "paths"
        ]

-- | The first place the text names: a URL, a file with its lines, a paper or an issue.
firstSource :: Text -> Maybe NonBlank
firstSource =
    parseNonBlank
        <=< listToMaybe
            . mapMaybe (sourceOf . bare)
            . Text.split parts
  where
    parts c = isSpace c || c `elem` ("`\"'<>()[]" :: String)
    bare = Text.dropAround (`elem` ("*.,;:" :: String))

sourceOf :: Text -> Maybe Text
sourceOf word
    | any (`Text.isPrefixOf` word) ["https://", "http://"] = Just word
    | isFile name = Just (if Text.null places then name else name <> ":" <> places)
    | isPaper || isIssue = Just word
    | otherwise = Nothing
  where
    (name, after) = Text.breakOn ":" word
    places =
        Text.dropAround (`elem` ("-," :: String)) $
            Text.takeWhile
                (\c -> isDigit c || c `elem` ("-," :: String))
                (Text.drop 1 after)
    isFile file =
        Text.all (\c -> isAlphaNum c || c `elem` ("_./-~@" :: String)) file
            && any (`Text.isSuffixOf` file) extensions
    isPaper = case Text.splitOn "." word of
        [month, number] -> digitsOf 4 month && digitsOf 5 number
        _ -> False
    digitsOf n text = Text.length text == n && Text.all isDigit text
    isIssue = case Text.breakOn "#" word of
        (repo, number) ->
            Text.all (\c -> isAlphaNum c || c `elem` ("_-/." :: String)) repo
                && Text.length number > 1
                && Text.all isDigit (Text.drop 1 number)
    extensions =
        [ ".hs"
        , ".py"
        , ".md"
        , ".nix"
        , ".json"
        , ".sh"
        , ".txt"
        , ".ts"
        , ".toml"
        , ".yaml"
        , ".yml"
        , ".jsonl"
        ]
