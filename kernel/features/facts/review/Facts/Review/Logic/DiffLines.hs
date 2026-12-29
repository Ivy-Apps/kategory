{- | A reviewer's line numbers that count @ctx diff@'s @diff@ file read back
as the source's. Both are plain numbers, so only a line past its file's end
tells which one a hand-back wrote.
-}
module Facts.Review.Logic.DiffLines (
    Sections,
    sectionsOf,
    sourceLine,
    unplaced,
    sourcePlace,
) where

import Control.Applicative ((<|>))
import Control.Monad (zipWithM)
import Data.List (genericLength, mapAccumL)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Data.Derived.ReviewView (Hunks)
import Facts.Review.Data.Stored.Finding (
    LineCount (..),
    Location (..),
    linesEnd,
    linesStart,
    spanning,
 )
import Facts.Review.Data.Stored.Source (Hunk (..))
import Facts.Review.Logic.Gather (
    DiffFolder,
    DiffSection (..),
    diffSections,
    hunkOf,
    hunkSections,
 )
import Facts.Review.Logic.Place (Place (..), place)
import Numeric.Natural (Natural)
import Shared.Stored.FilePath (Line, Path, lineFrom, lineNumber, parsePath)

-- | The diff file's section of each source file that was read.
type Sections = Map Path Section

data Section = Section
    { opens :: Natural
    -- ^ Its first line in the diff file.
    , closes :: Natural
    -- ^ Its last line in the diff file.
    , length :: LineCount
    -- ^ The source file's lines at the reviewed head.
    , sources :: Map Natural Line
    -- ^ The new-side line of each diff-file line of a hunk ('hunkSources').
    }
    deriving stock (Eq, Show)

-- | The sections of the files whose length at the head is given: a folder that does not read is 'Left'.
sectionsOf :: Map Path LineCount -> DiffFolder -> Either String Sections
sectionsOf lengths folder = do
    sections <- diffSections folder
    Map.fromList
        <$> sequenceA
            [ (path,) <$> sectionOf count section
            | section <- sections
            , Just path <- [parsePath section.path]
            , Just count <- [Map.lookup path lengths]
            ]

sectionOf :: LineCount -> DiffSection -> Either String Section
sectionOf count section = do
    let opens = fromIntegral section.first
        end = opens + genericLength section.body
        hunks = hunkSections section.body
        size (_, body) = 1 + genericLength body
        -- The hunks run to the section's end, one after another.
        starts = scanl (+) (end - sum (map size hunks)) (map size hunks)
    sources <- Map.unions <$> zipWithM hunkSources starts hunks
    -- An index row always holds a line, its @diff --git@ header.
    pure Section {opens, closes = end - 1, length = count, sources}

{- | The new-side line of each line of a hunk whose header stands at this
line of the diff file. A line with none, as a deleted one or the header,
takes the nearest of its hunk, the one below on a tie, as git writes a
replacement below what it replaces. A hunk that only deletes gives none.
-}
hunkSources :: Natural -> (Text, [Text]) -> Either String (Map Natural Line)
hunkSources at (header, body) = do
    hunk <- hunkOf header
    let own = Nothing : snd (mapAccumL newSide hunk.start body)
        numbered = zipWith (\n line -> (n,) <$> line) [at ..] own
        above = drop 1 (scanl (flip (<|>)) Nothing numbered)
        below = scanr (<|>) Nothing numbered
    pure
        ( Map.fromList
            ( catMaybes
                (zipWith3 (\n up down -> (n,) <$> nearest n up down) [at ..] above below)
            )
        )
  where
    newSide next text
        | any (`Text.isPrefixOf` text) ["-", "\\"] = (next, Nothing)
        | otherwise = (next + 1, lineFrom next)
    nearest n up down = case (up, down) of
        (Just (a, line), Just (b, _)) | n - a < b - n -> Just line
        _ -> snd <$> (down <|> up)

-- | The new-side line this line of the diff file shows of the file, or the nearest of its hunk.
sourceLine :: Sections -> Path -> Line -> Maybe Line
sourceLine sections path line =
    Map.lookup (lineNumber line) . (.sources) =<< Map.lookup path sections

-- | The diff's files these places cite at a line outside every hunk: the only ones 'sourcePlace' may move.
unplaced :: Hunks -> [Location] -> Set Path
unplaced hunks cited =
    Set.fromList
        [ path
        | location@(AtLines path _) <- cited
        , Map.member path hunks
        , place hunks location == Outside
        ]

{- | Where a hand-back that cites these places means one of them, when not
as written. It counts a file's lines in the diff file when one place in that
file starts past the file's end, yet sits in its own section of the diff
file. Then each place of that file outside every hunk is moved to the source
lines its section shows there. Any other place stays: a place past one
file's end tells nothing of another file's.
-}
sourcePlace :: Sections -> Hunks -> [Location] -> Location -> Maybe Location
sourcePlace sections hunks cited location = case (place hunks location, location) of
    (Inside, _) -> Nothing
    (Outside, InFile _) -> Nothing
    (Outside, AtLines path lines')
        | Set.member path counted ->
            AtLines path
                <$> (spanning <$> source (linesStart lines') <*> source (linesEnd lines'))
        | otherwise -> Nothing
      where
        source = sourceLine sections path
  where
    counted = Set.fromList [path | AtLines path lines' <- cited, pastEnd path lines']
    pastEnd path lines' = case Map.lookup path sections of
        Nothing -> False
        Just section ->
            let start = lineNumber (linesStart lines')
             in LineCount start > section.length
                    && section.opens <= start
                    && lineNumber (linesEnd lines') <= section.closes
