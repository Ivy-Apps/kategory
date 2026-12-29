{- | What @olog check@ reports on an olog: every arrow as its sentence, the
label checks, the duplicate labels and every pair of parallel paths. Each
pair must be an equation, follow from equations or read as unequal on purpose:
that call is the author's, so the report only lists.
-}
module Olog.Check (
    report,
    maxPathArrows,
    Path,
    pathArrows,
    pathStart,
    pathEnd,
    simplePaths,
    parallelPairs,
) where

import Data.List (tails)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Olog.D2 (
    Arrow (..),
    Box (..),
    BoxKey (..),
    Label (..),
    Olog,
    ologArrows,
    ologBoxes,
    oneLine,
    tshow,
 )

{- | The longest path a pair compares. A longer one rarely shows a missed
equation in an olog small enough to read, and the pairs grow fast with it.
-}
maxPathArrows :: Int
maxPathArrows = 4

-- | Consecutive arrows that visit no box twice.
newtype Path = Path (NonEmpty Arrow)
    deriving stock (Eq, Show)

pathArrows :: Path -> NonEmpty Arrow
pathArrows (Path arrows) = arrows

pathStart :: Path -> Box
pathStart (Path arrows) = (NonEmpty.head arrows).source

pathEnd :: Path -> Box
pathEnd (Path arrows) = (NonEmpty.last arrows).target

report :: Olog -> Text
report olog =
    Text.unlines $
        [ "boxes "
            <> tshow (length boxes)
            <> ", arrows "
            <> tshow (length arrows)
        , "## arrow sentences"
        ]
            <> map sentence arrows
            <> ["## labels"]
            <> map labelChecks boxes
            <> ["## duplicate labels"]
            <> map ("- " <>) (duplicates (map name boxes))
            <> [ "## parallel path pairs up to length "
                    <> tshow maxPathArrows
               ]
            <> foldMap pair (parallelPairs maxPathArrows arrows)
  where
    boxes = ologBoxes olog
    arrows = ologArrows olog
    sentence arrow =
        "- "
            <> name arrow.source
            <> " "
            <> oneLine arrow.label
            <> " "
            <> name arrow.target
    pair (a, b) = ["- " <> showPath a, "  vs " <> showPath b]

{- | A box's name on one line: its label before the first line that gives a
Haskell type or a formula, one that starts with @::@ or @=@.
-}
name :: Box -> Text
name Box {label = Label text} =
    Text.unwords (takeWhile (not . typeOrFormula) (Text.lines text))
  where
    typeOrFormula line = any (`Text.isPrefixOf` Text.stripStart line) ["::", "="]

{- | Whether a name starts with "a" or "an", and whether it ends with
punctuation. Shown for every box, as True or False.
-}
labelChecks :: Box -> Text
labelChecks box@Box {key = BoxKey key} =
    "- "
        <> key
        <> ": starts a/an="
        <> tshow (take 1 (Text.words text) `elem` [["a"], ["an"]])
        <> " ends-punct="
        <> tshow (any (punctuation . snd) (Text.unsnoc text))
  where
    text = name box
    punctuation c = c `elem` (".,;:!?)" :: String)

-- | Each name two or more boxes share, once, sorted.
duplicates :: [Text] -> [Text]
duplicates names = Map.keys (Map.filter (> 1) counts)
  where
    counts = Map.fromListWith (+) [(shared, 1 :: Int) | shared <- names]

showPath :: Path -> Text
showPath path =
    name (pathStart path)
        <> foldMap step (pathArrows path)
  where
    step arrow =
        " → " <> oneLine arrow.label <> " → " <> name arrow.target

{- | Every simple path of 1 to @depth@ arrows, shortest first, each length in
the arrows' order. A cycle is no simple path: it visits its start twice.
-}
simplePaths :: Int -> [Arrow] -> [Path]
simplePaths depth arrows =
    concat (take depth (iterate (foldMap extend) singles))
  where
    singles =
        [Path (arrow :| []) | arrow <- arrows, arrow.source /= arrow.target]
    extend path =
        [ Path (pathArrows path <> (arrow :| []))
        | arrow <- arrows
        , arrow.source == pathEnd path
        , arrow.target `notElem` visited path
        ]
    visited path = pathStart path : map (.target) (NonEmpty.toList (pathArrows path))

-- | Every two distinct simple paths with the same start and end.
parallelPairs :: Int -> [Arrow] -> [(Path, Path)]
parallelPairs depth arrows =
    [ (a, b)
    | a : rest <- tails (simplePaths depth arrows)
    , b <- rest
    , pathStart a == pathStart b
    , pathEnd a == pathEnd b
    ]
