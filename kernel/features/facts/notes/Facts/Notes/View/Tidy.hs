{- | The lines of @state tidy@, read and written.

The accepted forms, one change a line:

> <seq>... core|useful|archive
> <seq> core|useful|archive "<text>"
> <seq>... merge <seq>

A quoted text may span lines. These are read too, each as a repair: @#@ before
a seq, commas between seqs, a backslash that escapes nothing, bare quotes that
come in pairs inside a text, and a note's topic copied before its text. Input
with a second reading is refused: a wrong guess would store a cut text, or
take a line of a text for a change.
-}
module Facts.Notes.View.Tidy (
    parseTidy,
    parseArguments,
    choiceText,
    hereDocument,
) where

import Data.Bifunctor (bimap, first)
import Data.Char (isAlpha, isDigit, isSpace)
import Data.Either (partitionEithers)
import Data.Foldable (find, toList)
import Data.List (tails, unfoldr)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Notes.Data.Derived.Tidy (
    BadLine (..),
    Choice (..),
    Tidied (..),
 )
import Numeric.Natural (Natural)
import Shared.FixLine (Slot (..), slot, slotName)
import Shared.Quoted (quoted, unescaped, withoutEscapes)
import Shared.Repaired (Repaired, readAs)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.Fuel qualified as Fuel
import Shared.Stored.Text (parseVerbatim, verbatimText)
import Shared.Stored.Tier (Tier, tierText)
import Shared.Stored.Words (parsePositive, tshow)

{- | The changes a here-document holds, by the topic of each note. Any text is
read: what is no choice is a 'BadLine'.
-}
parseTidy :: (Natural -> Maybe Text) -> Text -> Tidied
parseTidy topicOf raw = Tidied {choices, badLines}
  where
    (badLines, choices) =
        partitionEithers . unfoldr (nextChange topicOf) $ Text.lines raw

{- | The one change typed as the command's arguments, by the topic of each
note. The shell took the quotes off a text, so a word that holds a space had them.
-}
parseArguments ::
    (Natural -> Maybe Text) -> NonEmpty Text -> Either BadLine (Repaired Choice)
parseArguments topicOf arguments = case parseTidy topicOf line of
    Tidied {choices = [choice], badLines = []} -> Right choice
    Tidied {choices = [], badLines = [BadLine {given, why, fix}]} ->
        Left BadLine {given, why, fix = hereDocument fix}
    _ ->
        Left
            BadLine
                { given = line
                , why = "arguments hold one change: send more as lines"
                , fix = hereDocument line
                }
  where
    line = case arguments of
        whole :| [] -> whole
        _ -> Text.unwords . map word $ toList arguments
    word text
        | Text.null text || Text.any isSpace text = quoted text
        | otherwise = text

-- | A change as the one line that reads back as it.
choiceText :: Choice -> Text
choiceText = \case
    Rank seqs tier -> Text.unwords (map tshow (toList seqs) <> [tierText tier])
    Fix n tier text -> Text.unwords [tshow n, tierText tier, quoted (verbatimText text)]
    Merge seqs target ->
        Text.unwords (map tshow (toList seqs) <> [mergeWord, tshow target])

{- | The command that sends these lines. Its end word is none a user's text is
likely to hold on a line of its own, as the shell would run what follows.
-}
hereDocument :: Text -> Text
hereDocument body = "state tidy <<'STATE_TIDY'\n" <> body <> "\nSTATE_TIDY"

-- | Why input is no choice, and what to type instead.
data Fault = Fault {why :: Text, fix :: Text}

-- | The first change of these lines, and the lines after it.
nextChange ::
    (Natural -> Maybe Text) ->
    [Text] ->
    Maybe (Either BadLine (Repaired Choice), [Text])
nextChange topicOf raw = case dropWhile blank raw of
    [] -> Nothing
    line : following -> Just $ case itemOf line of
        Nothing -> taking (length loose) (Left unknownForm)
        Just item -> case openedQuote item.after of
            Just (between, opened) ->
                let (ending, more) = quotedText opened following
                 in taking more (quotedChoice topicOf item between ending)
            Nothing -> case plainChoice item of
                Right choice -> taking 0 (Right choice)
                Left _ ->
                    taking (length loose)
                        . plainChoice
                        $ item {after = Text.stripEnd (Text.intercalate "\n" (item.after : loose))}
      where
        loose = takeWhile (not . startsItem) following
        taking more result =
            ( bimap bad (readAs "<line>" choiceText given) result
            , drop more following
            )
          where
            given = Text.strip . Text.intercalate "\n" $ line : take more following
            bad Fault {why, fix} = BadLine {given, why, fix}

-- | The change of an item with no quoted text after its verb.
plainChoice :: Item -> Either Fault Choice
plainChoice Item {seqs, verb, after} = case (parseVerb verb, seqRun after) of
    (Nothing, _) -> Left unknownForm
    (Just (To tier), ([], "")) -> Right (Rank seqs tier)
    (Just (To tier), (more, "")) ->
        Left
            Fault
                { why = "every number stands before the tier"
                , fix = choiceText (Rank (NonEmpty.nub (NonEmpty.appendList seqs more)) tier)
                }
    (Just (To tier), _)
        | startsItem after ->
            Left
                Fault
                    { why = "each change is a line of its own"
                    , fix = choiceText (Rank seqs tier) <> "\n" <> after
                    }
        | otherwise ->
            Left
                Fault
                    { why = "a new text stands in double quotes, and a remark has no place here"
                    , fix = textLines seqs tier (quoted after)
                    }
    (Just Into, ([target], "")) -> merged seqs target
    (Just Into, (target : _, _)) -> Left (mergeOnly seqs target)
    (Just Into, ([], _)) -> Left unknownForm

-- | The change of an item with a quoted text, these seqs between its verb and the quote.
quotedChoice ::
    (Natural -> Maybe Text) ->
    Item ->
    [Natural] ->
    Either Text Text ->
    Either Fault Choice
quotedChoice topicOf Item {seqs, verb} between ending = case (parseVerb verb, between, ending) of
    (Just (To tier), [], Left why) ->
        Left Fault {why, fix = textLines seqs tier (slot TextSlot)}
    (Just (To tier), [], Right text) -> case seqs of
        n :| [] ->
            maybe
                (Left Fault {why = "the new text is blank", fix = choiceText (Rank seqs tier)})
                (Right . Fix n tier)
                (parseVerbatim (withoutTopic (topicOf n) text))
        _ ->
            Left
                Fault
                    { why = "a new text is for one item"
                    , fix = textLines seqs tier (quoted text)
                    }
    (Just Into, target : _, _) -> Left (mergeOnly seqs target)
    _ -> Left unknownForm

-- | The text of a note, without the topic the sheet prints before it.
withoutTopic :: Maybe Text -> Text -> Text
withoutTopic topic text =
    fromMaybe text $ (`Text.stripPrefix` text) . (<> ": ") =<< topic

merged :: NonEmpty Natural -> Natural -> Either Fault Choice
merged seqs target
    | target `elem` seqs = Left (mergeOnly seqs target)
    | otherwise = Right (Merge seqs target)

-- | A merge that holds more than one: the fix keeps what can be meant.
mergeOnly :: NonEmpty Natural -> Natural -> Fault
mergeOnly seqs target =
    Fault
        { why = "merge takes the number of one other item, which stays, and no text"
        , fix =
            maybe
                unknownForm.fix
                (choiceText . (`Merge` target))
                (nonEmpty (NonEmpty.filter (/= target) seqs))
        }

-- | One line for each item, all with this text in its quotes.
textLines :: NonEmpty Natural -> Tier -> Text -> Text
textLines seqs tier text =
    Text.intercalate
        "\n"
        [Text.unwords [tshow n, tierText tier, text] | n <- toList seqs]

unknownForm :: Fault
unknownForm =
    Fault
        { why = "a line is numbers, then " <> tiers <> " or " <> mergeWord
        , fix =
            Text.intercalate
                "\n"
                [ seq' <> "... " <> tiers
                , Text.unwords [seq', tiers, slot TextSlot]
                , Text.unwords [seq', mergeWord, seq']
                ]
        }
  where
    tiers = Fuel.choices tierText
    seq' = slotName SeqSlot

{- | Where a quoted text ends, from the line that opened it, less the quote,
and the lines after: the text or why its end is not clear, and how many of the
lines after belong to it. An unclear one takes every line that may be its own,
so none of them is read as a change.
-}
quotedText :: Text -> [Text] -> (Either Text Text, Int)
quotedText opened following = case break ((> 0) . bareQuotes) texts of
    (before, line : after)
        -- The escapes were kept to here, so the first bare quote ends the text.
        | bareQuotes line == 1 && endsInQuote line ->
            let end = length before
                loose = takeWhile (not . startsItem) after
             in if all ((== 0) . bareQuotes) loose
                    then (Right (textTo end), end)
                    else (Left unclear, end + length loose)
        | Just end <- lastQuote ->
            (if paired end then Right (textTo end) else Left unclear, end)
    _ -> (Left "no quote ends the text", length following)
  where
    texts = opened : following
    -- With bare quotes inside, the one that ends the text is the last before the next item.
    lastQuote =
        listToMaybe
            [ end
            | (end, line : after) <- zip [0 ..] (tails texts)
            , endsInQuote line
            , all startsItem (find (not . blank) after)
            ]
    paired end =
        odd (sum (map bareQuotes (take (end + 1) texts)))
            && not (any startsItem (take end following))
    textTo end =
        unescaped . Text.dropEnd 1 . Text.stripEnd . Text.intercalate "\n" $
            take (end + 1) texts
    unclear = "where the text ends is not clear: write each \" inside it as \\\""

bareQuotes :: Text -> Int
bareQuotes = Text.count "\"" . withoutEscapes

endsInQuote :: Text -> Bool
endsInQuote = Text.isSuffixOf "\"" . withoutEscapes . Text.stripEnd

-- | A line that opens with seqs: them, the word after them, and the rest.
data Item = Item {seqs :: NonEmpty Natural, verb :: Text, after :: Text}

itemOf :: Text -> Maybe Item
itemOf line = do
    seqs <- NonEmpty.nub <$> nonEmpty numbers
    pure Item {seqs, verb, after = Text.stripStart after}
  where
    (numbers, rest) = seqRun line
    (verb, after) = Text.span isAlpha rest

-- | Whether a line is a change by its first words, whatever follows them.
startsItem :: Text -> Bool
startsItem line = case parseVerb . (.verb) =<< itemOf line of
    Just _ -> True
    Nothing -> False

-- | The seqs before a quote that opens a text, and what follows that quote.
openedQuote :: Text -> Maybe ([Natural], Text)
openedQuote after = case seqRun after of
    (between, rest) -> (between,) <$> Text.stripPrefix "\"" rest

-- | The seqs a text opens with, and the rest from its first other character.
seqRun :: Text -> ([Natural], Text)
seqRun raw = case seqAt trimmed of
    Just (n, rest) -> first (n :) (seqRun rest)
    Nothing -> ([], trimmed)
  where
    trimmed = Text.dropWhile separates raw

-- | The seq a text opens with, a word of its own.
seqAt :: Text -> Maybe (Natural, Text)
seqAt raw
    | Text.all separates (Text.take 1 rest) = (,rest) <$> parsePositive digits
    | otherwise = Nothing
  where
    (digits, rest) = Text.span isDigit (fromMaybe raw (Text.stripPrefix "#" raw))

separates :: Char -> Bool
separates c = isSpace c || c == ','

blank :: Text -> Bool
blank = Text.all isSpace

data Verb = To Tier | Into

parseVerb :: Text -> Maybe Verb
parseVerb raw
    | raw == mergeWord = Just Into
    | otherwise = To <$> parseByName tierText raw

mergeWord :: Text
mergeWord = "merge"
