{- | What @olog check@ reports on an olog: every arrow as its sentence, the
label checks, the duplicate labels and every pair of parallel paths. Each
pair must be a fact, a composition of facts or read as unequal on purpose:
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
    Label,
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

pathStart :: Path -> BoxKey
pathStart (Path arrows) = (NonEmpty.head arrows).source

pathEnd :: Path -> BoxKey
pathEnd (Path arrows) = (NonEmpty.last arrows).target

report :: Olog -> Text
report olog =
    Text.unlines $
        [ "boxes "
            <> tshow (length olog.boxes)
            <> ", arrows "
            <> tshow (length aspects)
        , "## arrow sentences"
        ]
            <> map sentence aspects
            <> ["## labels"]
            <> map labelChecks olog.boxes
            <> ["## duplicate labels"]
            <> map ("- " <>) (duplicates (map (oneLine . (.label)) olog.boxes))
            <> [ "## parallel path pairs up to length "
                    <> tshow maxPathArrows
               ]
            <> concatMap pair (parallelPairs maxPathArrows aspects)
  where
    aspects = filter isAspect olog.arrows
    name = boxName olog.boxes
    sentence arrow =
        "- "
            <> name arrow.source
            <> " "
            <> oneLine arrow.label
            <> " "
            <> name arrow.target
    pair (a, b) = ["- " <> showPath name a, "  vs " <> showPath name b]

{- | A box's label on one line. Every arrow end is a box of its olog, as
'Olog.D2.parseOlog' makes sure, so a miss is a bug.
-}
boxName :: [Box] -> BoxKey -> Text
boxName boxes = \key -> case Map.lookup key labels of
    Just label -> oneLine label
    Nothing -> error ("olog check: no box " <> show key)
  where
    labels :: Map.Map BoxKey Label
    labels = Map.fromList [(box.key, box.label) | box <- boxes]

isAspect :: Arrow -> Bool
isAspect arrow = case arrow.kind of
    Aspect -> True
    Fact -> False

{- | Whether a label starts with "a" or "an", and whether it ends with
punctuation. Shown for every box, as True or False.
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

showPath :: (BoxKey -> Text) -> Path -> Text
showPath name path =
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
    concat (take depth (iterate (concatMap extend) singles))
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

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
