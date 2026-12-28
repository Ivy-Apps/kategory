-- | What changed between two locks, and which agents it reaches.
module AgentContext.Report (
    report,
    Entry (..),
    Way (..),
    Readers (..),
    Reader (..),
    Change (..),
    Place (..),
    render,
) where

import AgentContext.Lock
import AgentContext.Section (SectionName (..))
import Data.Bifunctor (bimap)
import Data.Containers.ListUtils (nubOrd)
import Data.List (sort, sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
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
    | -- | A text both locks have, as a file of a flavor both have.
      InstalledFile Way Flavor Key
    | Reaches Change Readers
    deriving stock (Eq, Ord, Show)

data Way = Lost | Gained
    deriving stock (Eq, Ord, Show)

data Readers
    = -- | In order, each once.
      ReadBy (NonEmpty Reader)
    | -- | No context or flavor of either lock holds the text.
      OnDemand
    deriving stock (Eq, Ord, Show)

data Reader
    = -- | Whoever starts with this context.
      StartOf Name
    | EveryAgentOf Flavor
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
           , (way, name) <- onlyIn before.contexts after.contexts
           ]
        <> [ InstalledFile way flavor key
           | (flavor, (before, after)) <- shared old.flavors new.flavors
           , (way, key) <- onlyIn before.files after.files
           , -- A text only one lock has is lost or gained as a whole below.
           Set.member key inBoth
           ]
        <> map (uncurry Reaches) (sortOn ((== OnDemand) . snd) (Map.toList byChange))
  where
    names lock = Map.keysSet lock.contexts
    flavors lock = Map.keysSet lock.flavors
    byChange =
        fmap readersFrom . Map.fromListWith (<>) $
            [ (change, Set.singleton reader)
            | (reader, (before, after)) <- held
            , change <- changes (textsOf old before) (textsOf new after)
            ]
                <> [ (change, foldMap holders (keysOf change))
                   | change <- changes (uncompared old) (uncompared new)
                   ]
    held = shared (readers old) (readers new)
    uncompared lock = Map.toList (Map.withoutKeys lock.texts compared)
    compared = foldMap (uncurry comparedBy . bimap Set.fromList Set.fromList . snd) held
    -- A text of one lock only is a line of a reader that had or gets it. One in
    -- both is compared only by a reader that holds it on both sides.
    comparedBy before after =
        Set.intersection before after
            <> Set.difference (before <> after) inBoth
    inBoth = Map.keysSet (Map.intersection old.texts new.texts)
    holders key =
        foldMap (Map.keysSet . Map.filter (key `elem`) . readers) [old, new]

readersFrom :: Set Reader -> Readers
readersFrom = maybe OnDemand ReadBy . nonEmpty . Set.toList

-- | The texts a change names. A new order of texts names none.
keysOf :: Change -> [Key]
keysOf = \case
    WholeText _ key -> [key]
    OneSection _ place _ -> [place.key]
    Edited place _ _ -> [place.key]
    Moved from to -> [from.key, to.key]
    SectionOrder key -> [key]
    TextOrder -> []

-- | Everyone who gets texts, and which.
readers :: Lock -> Map Reader [Key]
readers lock =
    Map.mapKeysMonotonic StartOf lock.contexts
        <> Map.mapKeysMonotonic EveryAgentOf (Set.toList . (.everyAgent) <$> lock.flavors)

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
    Context Lost name -> startText name <> ": start context gone" :| []
    Context Gained name -> startText name <> ": new start context" :| []
    WholeFlavor Lost flavor -> flavorText flavor <> ": gone" :| []
    WholeFlavor Gained flavor -> flavorText flavor <> ": new" :| []
    Listed way flavor name ->
        flavorText flavor <> ": " <> wayText way <> " " <> startText name :| []
    InstalledFile way flavor (Key key) ->
        flavorText flavor <> ": " <> installsText way <> " " <> key :| []
    Reaches change reached -> changeLines reached change
  where
    installsText = \case
        Lost -> "no longer installs"
        Gained -> "now installs"

changeLines :: Readers -> Change -> NonEmpty Text
changeLines reached = \case
    WholeText way (Key key) -> readersFirst (wayText way <> " " <> key)
    TextOrder -> readersFirst "same texts in another order"
    OneSection way place bytes ->
        placeText place :| [wayText way <> ", " <> sizeText bytes, reach]
    Edited place before after
        | before == after ->
            placeText place :| ["changed, still " <> sizeText after, reach]
        | otherwise ->
            placeText place :| [Text.show before <> " -> " <> sizeText after, reach]
    Moved from to -> placeText from :| ["moved to " <> placeText to, reach]
    SectionOrder (Key key) -> key :| ["same sections in another order", reach]
  where
    readersFirst what = case reached of
        ReadBy several -> readersText several <> ": " <> what :| []
        OnDemand -> what :| [reach]
    reach = case reached of
        ReadBy several -> "reaches: " <> readersText several
        OnDemand -> "in no start context: read on demand"
    sizeText bytes = Text.show bytes <> " bytes"

placeText :: Place -> Text
placeText place = sectionText place.key place.section

wayText :: Way -> Text
wayText = \case
    Lost -> "lost"
    Gained -> "gained"

-- | Up to three by name. More are counted per kind, a kind's only one named.
readersText :: NonEmpty Reader -> Text
readersText readBy
    | length readBy <= 3 = listed (NonEmpty.map readerText readBy)
    | otherwise =
        listed (NonEmpty.map counted (NonEmpty.groupWith1 kindText readBy))
  where
    listed = Text.intercalate ", " . NonEmpty.toList
    counted = \case
        reader :| [] -> readerText reader
        several@(reader :| _) -> Text.show (length several) <> " " <> kindText reader

readerText :: Reader -> Text
readerText = \case
    StartOf name -> startText name
    EveryAgentOf (Flavor flavor) -> "every " <> flavor <> " agent"

startText :: Name -> Text
startText = \case
    Lead mode -> leadText mode
    RoleAsRoot mode role -> leadText mode <> " as " <> role.text
    Role role -> "role " <> role.text
    Skill skill -> "skill " <> skill.text
  where
    leadText = \case
        Plain -> "the lead"
        Headless -> "the headless lead"

kindText :: Reader -> Text
kindText = \case
    StartOf (Lead _) -> "leads"
    StartOf (RoleAsRoot _ _) -> "leads"
    StartOf (Role _) -> "roles"
    StartOf (Skill _) -> "skills"
    EveryAgentOf _ -> "whole flavors"
