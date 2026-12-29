{- | The list a leaving agent reads before a context handover is taken: a line
for each item it may move to another tier, and the command that hands over.
It fits one output of the agent's shell, so nothing of it is cut.
-}
module Processes.Handover.View.Leaving (
    Leaving (..),
    LeavingRow (..),
    LastCommand (..),
    leavingList,
    newestOnes,
    table,
) where

import Data.Foldable (find)
import Data.List (transpose)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import Processes.Handover.Data.Stored.SelfResume (Tokens)
import Processes.Handover.View.Context (tokensText)
import Processes.Handover.View.Page (Bytes (..), pageLimit)
import Shared.Show (counted, utf8Bytes)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.Text (OneLine, oneLineText)
import Shared.Stored.Tier (Tier, tierChoice, tierText)
import Shared.Stored.Words (breaksLine, tshow)

data Leaving = Leaving
    { run :: RunId
    , coreTokens :: Tokens
    , corePages :: Int
    -- ^ The page of the packet its core ends on: what a successor reads to have it all.
    , rows :: [LeavingRow]
    -- ^ What can move, oldest first. The archive is only counted.
    , archived :: Int
    , titleCommand :: Text
    , lastCommand :: LastCommand
    }

data LeavingRow = LeavingRow
    { seq :: Natural
    , tier :: Tier
    , name :: OneLine
    -- ^ Printed as it is: the caller clips it and quotes the user's words.
    , cost :: Text
    , digests :: [Natural]
    -- ^ The lines of its digests, which move by their own numbers.
    }

-- | The command that hands over, @--reviewed@ in both.
data LastCommand = LastCommand
    { typed :: Text
    -- ^ As the agent typed it, its summary whole.
    , withSlots :: Text
    -- ^ The kernel's own short form, a slot for each text.
    }

{- | The list's lines: the newest rows that fit one page, then how many
earlier items there are. A row too wide for a page of its own is only counted,
so it hides no other. The other fields are the kernel's own short texts, so only
the rows and the typed command can be long.
-}
leavingList :: Leaving -> [Text]
leavingList leaving =
    -- Padding makes a row's bytes depend on the others, so each try is printed whole.
    fromMaybe (newest 0) . find fitsPage . map newest $ [rowCap, rowCap - 1 .. 1]
  where
    newest n = leavingLines leaving (drop (length printable - n) printable)
    printable = filter (fitsPage . leavingLines leaving . pure) leaving.rows

-- | The list with only these of its rows. It counts the others, each digest as one more.
leavingLines :: Leaving -> [LeavingRow] -> [Text]
leavingLines leaving shown =
    [ "not handed over yet: nothing was logged. Move a line with `state retier <seq> "
        <> tierChoice
        <> "`, then run the last line."
    , "core: "
        <> tokensText leaving.coreTokens
        <> " tok, "
        <> counted leaving.corePages "page" "pages"
    ]
        <> map ("  " <>) (table (map rowCells shown))
        <> earlierOnes
            ("state dump " <> runIdText leaving.run)
            (items leaving.rows - items shown)
        <> [ "archive: " <> counted leaving.archived "item" "items"
           , leaving.titleCommand
           ]
        <> lastLines leaving.lastCommand
  where
    items rows = length rows + length (foldMap (.digests) rows)

rowCells :: LeavingRow -> [Text]
rowCells row =
    [ tshow row.seq
    , tierText row.tier
    , oneLineText row.name
    , row.cost
    , digestsText row.digests
    ]

digestsText :: [Natural] -> Text
digestsText = \case
    [] -> ""
    [one] -> "(digest " <> tshow one <> ")"
    many -> "(digests " <> Text.intercalate ", " (map tshow many) <> ")"

-- | The typed command when it can be the last line, else the one with slots.
lastLines :: LastCommand -> [Text]
lastLines command
    | Text.length command.typed <= commandWidth
        && not (Text.any breaksLine command.typed) =
        [command.typed]
    | otherwise =
        [ "your command is too long to print on one line. Fill in each <slot> of this one, then run it:"
        , command.withSlots
        ]

{- | The newest of these items, oldest first as given, after how many earlier
ones there are and the command that lists them all.
-}
newestOnes :: Int -> Text -> [Text] -> [Text]
newestOnes keep load items = earlierOnes load (length earlier) <> latest
  where
    (earlier, latest) = splitAt (length items - keep) items

-- | How many earlier items a list left out and the command that lists them, if any.
earlierOnes :: Text -> Int -> [Text]
earlierOnes load = \case
    0 -> []
    n -> ["... " <> tshow n <> " earlier: " <> load]

{- | Columns padded to their widest cell, two spaces apart; a row's cells
past the header's columns trail it unpadded.
-}
table :: [[Text]] -> [Text]
table rows =
    [ Text.stripEnd
        (Text.intercalate "  " (zipWith pad widths row <> drop (length widths) row))
    | row <- rows
    ]
  where
    header' = concat (take 1 rows)
    widths = take (length header') (map (maximum . map Text.length) (transpose rows))
    pad width = Text.justifyLeft width ' '

fitsPage :: [Text] -> Bool
fitsPage = (< pageLimit.count) . utf8Bytes . Text.unlines

-- | The most rows a list prints, however short they are.
rowCap :: Int
rowCap = 140

-- | The longest typed command the list repeats, in characters: at most a third of a page.
commandWidth :: Int
commandWidth = 2_000
