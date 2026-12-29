{- | A handover cut into pages a client shows whole. The bodies of the pages,
joined, are the sections' text: a page line and a repeated title are printed
around a body and are no part of it.
-}
module Processes.Handover.View.Page (
    Page (..),
    PageNo (..),
    Bytes (..),
    pageLimit,
    widest,
    pages,
    pageAt,
    pageText,
    Place (..),
    placeOf,
    Cursor (..),
    LogPoint (..),
    cursorText,
    parseCursor,
    atCursor,
    resumeCommand,
    cutBy,
    pagedBy,
    resumePages,
) where

import Data.Foldable (find)
import Data.List (unfoldr)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural, minusNaturalMaybe)
import Shared.Layout (Section (..), sectionText)
import Shared.Show (clippedLine, prefixWithin, utf8Bytes)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.Words (parsePositive, tshow)

data Page = Page
    { number :: PageNo
    , total :: PageNo
    -- ^ The last page's number.
    , heading :: Maybe Text
    -- ^ The title of the section the page starts inside, repeated.
    , body :: Text
    -- ^ With no newline at its end when it was cut inside a line.
    }
    deriving stock (Eq, Show)

-- | A page's number, from 1.
newtype PageNo = PageNo {no :: Natural}
    deriving stock (Eq, Ord, Show)

-- | A count of UTF-8 bytes.
newtype Bytes = Bytes {count :: Natural}
    deriving stock (Eq, Ord, Show)

{- | The page of a text the cursor names, given the command that prints the
text at a cursor: each page before the last ends with the command for the next
one. Past the last page, that page's number.
-}
pagedBy ::
    (Maybe Cursor -> Text) -> Cursor -> NonEmpty Section -> Either PageNo Text
pagedBy command cursor sections =
    maybe
        (Left (NonEmpty.head cut).total)
        (Right . printed)
        (pageAt cursor.page cut)
  where
    cut = cutFor command cursor.at sections
    printed page = pageText (under page) page
    under page = case placeOf page of
        Only -> []
        Before next -> [commandOf next]
        Last -> [lastPageLine]
    commandOf = commandAt command cursor.at

{- | This run's packet at this point of its log, cut as 'pagedBy' prints it.
Sections cut alone end on the page they end on with more sections after them.
-}
resumePages :: RunId -> LogPoint -> NonEmpty Section -> NonEmpty Page
resumePages run = cutFor (resumeCommand (Just run))

-- | A text at one point of the log, cut with room under each page for the command of the next.
cutFor ::
    (Maybe Cursor -> Text) -> LogPoint -> NonEmpty Section -> NonEmpty Page
cutFor command at =
    -- The widest command is longer than 'lastPageLine', so its room fits both.
    cutBy [commandAt command at widest]

-- | A text cut with room on each page for these lines, the widest its caller prints around one.
cutBy :: [Text] -> NonEmpty Section -> NonEmpty Page
cutBy = pages . Bytes . sum . map printedBytes

-- | The command that prints this page of the text.
commandAt :: (Maybe Cursor -> Text) -> LogPoint -> PageNo -> Text
commandAt command at page = command (Just Cursor {page, at})

-- | What the last of several pages says under it.
lastPageLine :: Text
lastPageLine = "this is the last page"

-- | @state resume@ of this run, or of the caller's own, at this cursor, or at page 1 of the whole log.
resumeCommand :: Maybe RunId -> Maybe Cursor -> Text
resumeCommand run = atCursor (Text.unwords ("state resume" : foldMap (pure . runIdText) run))

-- | A command that prints in pages, at this cursor, or at page 1 of the whole log.
atCursor :: Text -> Maybe Cursor -> Text
atCursor command cursor = command <> foldMap ((" --page " <>) . cursorText) cursor

-- | One page of a text at one point of the log.
data Cursor = Cursor {page :: PageNo, at :: LogPoint}
    deriving stock (Eq, Show)

-- | A point of a run's log: just after the line of this number, from 1.
newtype LogPoint = LogPoint {seq :: Natural}
    deriving stock (Eq, Ord, Show)

-- | A cursor as a command takes it: @2\@1809@.
cursorText :: Cursor -> Text
cursorText cursor = tshow cursor.page.no <> "@" <> tshow cursor.at.seq

-- | A 'cursorText', both numbers from 1. Zeros before a number are dropped.
parseCursor :: Text -> Maybe Cursor
parseCursor raw =
    Cursor . PageNo
        <$> numbered page
        <*> (LogPoint <$> (numbered =<< Text.stripPrefix "@" at))
  where
    (page, at) = Text.breakOn "@" raw
    numbered = parsePositive . Text.dropWhile (== '0')

{- | The sections cut into pages, given the most bytes the caller prints under
each: its last lines, newlines included. A page takes every line that fits. A
line that fits no page of its own starts on a fresh page and is cut at a
character. With no room left a page still takes one character, so it is then
over 'pageLimit'.
-}
pages :: Bytes -> NonEmpty Section -> NonEmpty Page
pages under sections = NonEmpty.zipWith page (1 :| [2 ..]) cuts
  where
    cuts = fromMaybe ((Nothing, "") :| []) . nonEmpty . unfoldr (nextCut room) $ rows
    rows = foldMap rowsOf sections
    room = pageLimit.count `less` (under.count + printedBytes (pageLine widest widest))
    total = PageNo (fromIntegral (length cuts))
    page n (heading, body) = Page {number = PageNo n, total, heading, body}

-- | The most bytes one printed page holds, all its lines included.
pageLimit :: Bytes
pageLimit = Bytes 25_000

{- | The widest page number room is kept for, so the digits of the total
change no cut. A caller that prints a page number under a page keeps room for
this one too.
-}
widest :: PageNo
widest = PageNo 999_999

-- | A line of the text with its newline, or what a cut left of it.
data Row = Row
    { opening :: Maybe Text
    -- ^ The heading of a page that starts at it.
    , onward :: Maybe Text
    -- ^ The heading of a page that starts inside it.
    , text :: Text
    }

-- | A section's rows: a page that starts at its first one needs no heading.
rowsOf :: Section -> [Row]
rowsOf section =
    zipWith
        (\opening line -> Row {opening, onward, text = line <> "\n"})
        (Nothing : repeat onward)
        . Text.lines
        . sectionText
        $ section
  where
    onward = clippedLine headingWidth <$> section.title

-- | The most characters of a title a page repeats.
headingWidth :: Int
headingWidth = 120

-- | One page's heading and body, in this room for both, and the rows after it.
nextCut :: Natural -> [Row] -> Maybe ((Maybe Text, Text), [Row])
nextCut room = \case
    [] -> Nothing
    first : rest -> Just ((first.opening, body), after)
      where
        left = room `less` maybe 0 printedBytes first.opening
        sizes = scanl1 (+) (map (utf8Bytes . (.text)) (first : rest))
        (fitting, over) = span ((<= left) . fst) (zip sizes (first : rest))
        (body, after) = case fitting of
            [] ->
                ( start
                , [first {opening = first.onward, text = end} | not (Text.null end)] <> rest
                )
            _ -> (foldMap ((.text) . snd) fitting, map snd over)
        (start, end) = cutWithin left first.text

{- | A line cut to its longest start that fits this room with the newline
printed after it, one character at least, and what is left of it.
-}
cutWithin :: Natural -> Text -> (Text, Text)
cutWithin room line = Text.splitAt (max 1 (Text.length fitting)) line
  where
    fitting = prefixWithin (fromIntegral room - 1) line

-- | A line's bytes once printed, its newline included.
printedBytes :: Text -> Natural
printedBytes line = utf8Bytes line + 1

-- | Subtraction that stops at zero.
less :: Natural -> Natural -> Natural
less a b = fromMaybe 0 (minusNaturalMaybe a b)

pageAt :: PageNo -> NonEmpty Page -> Maybe Page
pageAt n = find ((== n) . (.number))

{- | A page as it is printed, over the caller's last lines. The only page of a
packet has no page line.
-}
pageText :: [Text] -> Page -> Text
pageText under page =
    Text.unlines (numbered <> foldMap pure page.heading)
        <> page.body
        <> (if endsInside then "\n" else "")
        <> Text.unlines under
  where
    numbered = case placeOf page of
        Only -> []
        Before _ -> [pageLine page.number page.total]
        Last -> [pageLine page.number page.total]
    endsInside = not (Text.null page.body || "\n" `Text.isSuffixOf` page.body)

pageLine :: PageNo -> PageNo -> Text
pageLine number total = "page " <> tshow number.no <> " of " <> tshow total.no

-- | Where a page stands in its packet.
data Place
    = Only
    | -- | The page after it.
      Before PageNo
    | -- | The last of several.
      Last
    deriving stock (Eq, Show)

placeOf :: Page -> Place
placeOf page
    | page.total == PageNo 1 = Only
    | page.number == page.total = Last
    | otherwise = Before (PageNo (page.number.no + 1))
