-- | Whether a location is in the diff a review reads.
module Facts.Review.Logic.Place (
    Place (..),
    place,
    overlaps,
) where

import Data.Map.Strict qualified as Map
import Facts.Review.Data.Derived.ReviewView (Hunks)
import Facts.Review.Data.Stored.Finding (
    Lines,
    Location (..),
    linesEnd,
    linesStart,
    locationPath,
 )
import Facts.Review.Data.Stored.Source (Hunk (..))
import Shared.Stored.FilePath (lineNumber)

-- | Whether a location is in the diff ('place').
data Place = Inside | Outside
    deriving stock (Eq, Show)

{- | Lines are inside when they share one with a hunk, its context lines
included, as reviewdog's @-filter-mode diff_context@ has it; a location with
no line, or in a file not in the diff, is outside. One deviation: anywhere
in a file of the diff whose hunks hold no line (deleted, binary, or @-diff@
in @.gitattributes@) is inside, or a PR could silence its own review with
one attribute line.
-}
place :: Hunks -> Location -> Place
place hunks location = case filter ((> 0) . (.count)) <$> Map.lookup (locationPath location) hunks of
    Nothing -> Outside
    Just [] -> Inside
    Just holding -> case location of
        InFile _ -> Outside
        AtLines _ lines'
            | any (lines' `overlaps`) holding -> Inside
            | otherwise -> Outside

overlaps :: Lines -> Hunk -> Bool
overlaps lines' hunk =
    hunk.start <= lineNumber (linesEnd lines')
        && lineNumber (linesStart lines') < hunk.start + hunk.count
