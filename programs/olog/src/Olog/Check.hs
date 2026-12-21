{- | What @olog check@ reports on an olog: every arrow as its sentence, the
label checks, the duplicate labels and every pair of parallel paths. Each
pair must be a fact, a composition of facts or read as unequal on purpose:
that call is the author's, so the report only lists.

The section codes (A3, T1, F1) are the category-theorist role's checklist.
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

import Data.List (sort, tails)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Olog.D2 (
    Arrow (..),
    ArrowKind (..),
    Box (..),
    BoxKey (..),
    Olog (..),
    oneLine,
 )

{- | The longest path a pair compares. A longer one rarely shows a missed
fact in an olog small enough to read, and the pairs grow fast with it.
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
            <> tshow (length olog.boxes)
            <> ", arrows "
            <> tshow (length aspects)
        , "## A3 arrow sentences"
        ]
            <> map sentence aspects
            <> ["## T1/T2/T7 labels"]
            <> map labelChecks olog.boxes
            <> ["## duplicate labels"]
            <> map ("- " <>) (duplicates (map (oneLine . (.label)) olog.boxes))
            <> [ "## F1 parallel path pairs up to length "
                    <> tshow maxPathArrows
               ]
            <> concatMap pair (parallelPairs maxPathArrows aspects)
  where
    aspects = filter isAspect olog.arrows
    sentence arrow =
        "- "
            <> oneLine arrow.source.label
            <> " "
            <> oneLine arrow.label
            <> " "
            <> oneLine arrow.target.label
    pair (a, b) = ["- " <> showPath a, "  vs " <> showPath b]

isAspect :: Arrow -> Bool
isAspect arrow = case arrow.kind of
    Aspect -> True
    Fact -> False

{- | T1: a label starts with "a" or "an"; T7: it ends with no punctuation.
Shown for every box, as True or False.
-}
labelChecks :: Box -> Text
labelChecks Box {key = BoxKey key, label} =
    "- "
        <> key
        <> ": starts a/an="
        <> tshow (take 1 (Text.words text) `elem` [["a"], ["an"]])
        <> " ends-punct="
        <> tshow (maybe False (punctuation . snd) (Text.unsnoc text))
  where
    text = oneLine label
    punctuation c = c `elem` (".,;:!?)" :: String)

-- | Each label two or more boxes share, once, sorted.
duplicates :: [Text] -> [Text]
duplicates labels =
    sort [label | (label, count) <- Map.toList counts, count > (1 :: Int)]
  where
    counts = Map.fromListWith (+) [(label, 1) | label <- labels]

showPath :: Path -> Text
showPath path =
    oneLine (pathStart path).label
        <> foldMap step (pathArrows path)
  where
    step arrow =
        " → " <> oneLine arrow.label <> " → " <> oneLine arrow.target.label

{- | Every simple path of 1 to @depth@ arrows, shortest first, each length in
the arrows' order. A cycle is no simple path: it visits its start twice.
-}
simplePaths :: Int -> [Arrow] -> [Path]
simplePaths depth arrows =
    concat (take depth (iterate (concatMap extend) singles))
  where
    singles =
        [Path (arrow :| []) | arrow <- arrows, arrow.source.key /= arrow.target.key]
    extend path =
        [ Path (pathArrows path <> (arrow :| []))
        | arrow <- arrows
        , arrow.source.key == (pathEnd path).key
        , arrow.target.key `notElem` map (.key) (visited path)
        ]
    visited path = pathStart path : map (.target) (NonEmpty.toList (pathArrows path))

-- | Every two distinct simple paths with the same start and end.
parallelPairs :: Int -> [Arrow] -> [(Path, Path)]
parallelPairs depth arrows =
    [ (a, b)
    | a : rest <- tails (simplePaths depth arrows)
    , b <- rest
    , (pathStart a).key == (pathStart b).key
    , (pathEnd a).key == (pathEnd b).key
    ]

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
