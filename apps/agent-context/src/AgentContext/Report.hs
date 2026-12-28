-- | What changed between two locks, and which agents it reaches.
module AgentContext.Report (
    report,
    Entry (..),
    Way (..),
    Readers (..),
    Change (..),
    Place (..),
    render,
) where

import AgentContext.Lock
import AgentContext.Section (SectionName (..))
import Data.Containers.ListUtils (nubOrd)
import Data.List (sort, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)

data Entry
    = -- | A start context the other lock does not have.
      Context Way Name
    | -- | A flavor the other lock does not have.
      WholeFlavor Way Flavor
    | -- | A name in a flavor both locks have.
      Listed Way Flavor Name
    | Reads Change Readers
    deriving stock (Eq, Ord, Show)

data Way = Lost | Gained
    deriving stock (Eq, Ord, Show)

data Readers
    = -- | In order, each once.
      StartOf (NonEmpty Name)
    | -- | No context of either lock holds the text.
      OnDemand
    deriving stock (Eq, Ord, Show)

data Change
    = -- | A text with no section left in, or taken from, another text.
      WholeText Way Key
    | OneSection Way Place Natural
    | -- | Its bytes before and after.
      Edited Place Natural Natural
    | Moved Place Place
    | SectionOrder Key
    | TextOrder
    deriving stock (Eq, Ord, Show)

data Place = Place
    { key :: Key
    , section :: SectionName
    }
    deriving stock (Eq, Ord, Show)

-- | Empty only when the locks are equal.
report :: Lock -> Lock -> [Entry]
report old new =
    map (uncurry Context) (onlyIn (names old) (names new))
        <> map (uncurry WholeFlavor) (onlyIn (flavors old) (flavors new))
        <> [ Listed way flavor name
           | (flavor, (before, after)) <- shared old.flavors new.flavors
           , (way, name) <- onlyIn before after
           ]
        <> [ Reads change (StartOf readers)
           | (change, readers) <- Map.toList byChange
           ]
        <> map (`Reads` OnDemand) (changes (unheld old) (unheld new))
  where
    names lock = Map.keysSet lock.contexts
    flavors lock = Map.keysSet lock.flavors
    byChange =
        Map.fromListWith
            (flip (<>))
            [ (change, name :| [])
            | (name, (before, after)) <- shared old.contexts new.contexts
            , change <- changes (textsOf old before) (textsOf new after)
            ]
    -- A text held on one side only is a line of its context already.
    unheld lock = Map.toList (Map.withoutKeys lock.texts held)
    held = foldMap (foldMap Set.fromList) [old.contexts, new.contexts]

onlyIn :: (Ord a) => Set a -> Set a -> [(Way, a)]
onlyIn old new =
    map (Lost,) (Set.toList (Set.difference old new))
        <> map (Gained,) (Set.toList (Set.difference new old))

shared :: (Ord k) => Map k a -> Map k a -> [(k, (a, a))]
shared old new = Map.toList (Map.intersectionWith (,) old new)

textsOf :: Lock -> [Key] -> [(Key, [Row])]
textsOf lock keys =
    [(key, rows) | key <- keys, Just rows <- [Map.lookup key lock.texts]]

-- | A section one reader gets, and where in all it reads.
data Spot = Spot
    { position :: Int
    , place :: Place
    , row :: Row
    }

{- | What changed for one reader. Each section pairs with at most one of the other
side, so a moved one is never also lost, and one of two equal ones can be.
-}
changes :: [(Key, [Row])] -> [(Key, [Row])] -> [Change]
changes old new =
    nubOrd $
        gone Lost lostTexts lost
            <> gone Gained gainedTexts gained
            <> [ Edited before.place before.row.bytes after.row.bytes
               | (before, after) <- stayed
               , before.row /= after.row
               ]
            <> [Moved before.place after.place | (before, after) <- moved]
            <> map SectionOrder (reordered stayed)
            <> [TextOrder | keptIn newKeys oldKeys /= keptIn oldKeys newKeys]
  where
    (kept, unkept) = pairOn (\spot -> (spot.place, spot.row.hash)) (spots old, spots new)
    (moved, unmoved) = pairOn (.row.hash) unkept
    (edited, (lost, gained)) = pairOn (.place) unmoved
    stayed = kept <> edited
    (oldKeys, newKeys) = (map fst old, map fst new)
    keptIn others = filter (`elem` others)
    lostTexts = whole oldKeys newKeys (map fst moved)
    gainedTexts = whole newKeys oldKeys (map snd moved)

-- | The texts only one side has, none of whose sections moved.
whole :: [Key] -> [Key] -> [Spot] -> Set Key
whole mine others moved =
    Set.fromList mine
        `Set.difference` Set.fromList (others <> map (.place.key) moved)

-- | Whole texts, then the sections of the others.
gone :: Way -> Set Key -> [Spot] -> [Change]
gone way texts sections =
    map (WholeText way) (Set.toList texts)
        <> [ OneSection way spot.place spot.row.bytes
           | spot <- sections
           , Set.notMember spot.place.key texts
           ]

spots :: [(Key, [Row])] -> [Spot]
spots texts =
    [ Spot {position, place = Place {key, section = row.section}, row}
    | (position, (key, row)) <- zip [0 ..] (foldMap sequenceA texts)
    ]

-- | The texts whose sections stayed, in another order.
reordered :: [(Spot, Spot)] -> [Key]
reordered stayed =
    [ key
    | (key, positions) <- Map.toList byKey
    , let after = map snd (sortOn fst positions)
    , after /= sort after
    ]
  where
    byKey =
        Map.fromListWith
            (<>)
            [ (before.place.key, [(before.position, after.position)])
            | (before, after) <- stayed
            ]

{- | Pairs what is equal under a function, one to one and in order, and what is
left of each side. Swapping the sides swaps the result.
-}
pairOn :: (Ord k) => (a -> k) -> ([a], [a]) -> ([(a, a)], ([a], [a]))
pairOn on (old, new) = foldMap match groups
  where
    groups =
        Map.fromListWith (flip (<>)) $
            [(on x, ([x], [])) | x <- old] <> [(on y, ([], [y])) | y <- new]
    match (xs, ys) =
        (zip xs ys, (drop (length ys) xs, drop (length xs) ys))

render :: NonEmpty Entry -> Text
render entries =
    Text.unlines $
        "agent-context: what agents read changed."
            : foldMap (indented . entryLines) entries
  where
    indented (title :| details) = ("  " <> title) : map ("    " <>) details

entryLines :: Entry -> NonEmpty Text
entryLines = \case
    Context Lost name -> readerText name <> ": start context gone" :| []
    Context Gained name -> readerText name <> ": new start context" :| []
    WholeFlavor Lost flavor -> flavorText flavor <> ": gone" :| []
    WholeFlavor Gained flavor -> flavorText flavor <> ": new" :| []
    Listed way flavor name ->
        flavorText flavor <> ": " <> wayText way <> " " <> readerText name :| []
    Reads change readers -> changeLines readers change
  where
    flavorText (Flavor flavor) = "flavor " <> flavor

changeLines :: Readers -> Change -> NonEmpty Text
changeLines readers = \case
    WholeText way (Key key) -> readersFirst (wayText way <> " " <> key)
    TextOrder -> readersFirst "same texts in another order"
    OneSection way place bytes ->
        placeText place :| [wayText way <> ", " <> sizeText bytes, reach]
    Edited place before after
        | before == after ->
            placeText place :| ["changed, still " <> sizeText after, reach]
        | otherwise ->
            placeText place :| [tshow before <> " -> " <> sizeText after, reach]
    Moved from to -> placeText from :| ["moved to " <> placeText to, reach]
    SectionOrder (Key key) -> key :| ["same sections in another order", reach]
  where
    readersFirst what = case readers of
        StartOf names -> readersText names <> ": " <> what :| []
        OnDemand -> what :| [reach]
    reach = case readers of
        StartOf names -> "reaches: " <> readersText names
        OnDemand -> "in no start context: read on demand"
    sizeText bytes = tshow bytes <> " bytes"

placeText :: Place -> Text
placeText Place {key = Key key, section = SectionName section} =
    key <> " > " <> section

wayText :: Way -> Text
wayText = \case
    Lost -> "lost"
    Gained -> "gained"

-- | Up to three by name. More are counted per kind, a kind's only one named.
readersText :: NonEmpty Name -> Text
readersText names
    | length names <= 3 = listed (NonEmpty.map readerText names)
    | otherwise = listed (NonEmpty.map counted (NonEmpty.groupWith1 kindText names))
  where
    listed = Text.intercalate ", " . NonEmpty.toList
    counted = \case
        name :| [] -> readerText name
        several@(name :| _) -> tshow (length several) <> " " <> kindText name

readerText :: Name -> Text
readerText = \case
    Lead mode -> leadText mode
    RoleAsRoot mode role -> leadText mode <> " as " <> role.text
    Role role -> "role " <> role.text
    Skill skill -> "skill " <> skill.text
  where
    leadText = \case
        Plain -> "the lead"
        Headless -> "the headless lead"

kindText :: Name -> Text
kindText = \case
    Lead _ -> "leads"
    RoleAsRoot _ _ -> "leads"
    Role _ -> "roles"
    Skill _ -> "skills"

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
