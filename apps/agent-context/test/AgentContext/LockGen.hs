-- | Generators and builders of locks for the specs.
module AgentContext.LockGen (genLock, genLockPair, lockOf, provides) where

import AgentContext.Lock
import AgentContext.Section
import AgentContext.Testlib (name)
import Control.Monad ((<=<))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

type Parts = (Map Key [Row], Map Name [Key], Map Flavor Provides)

-- | A lock of these Markdown texts, contexts and flavors.
lockOf :: [(Text, Text)] -> [(Text, [Text])] -> [(Text, Provides)] -> Lock
lockOf texts contexts flavors =
    lockFrom
        ( Map.fromList [(Key key, map rowOf (split text)) | (key, text) <- texts]
        , Map.fromList [(name who, map Key keys) | (who, keys) <- contexts]
        , Map.fromList [(Flavor flavor, given) | (flavor, given) <- flavors]
        )

-- | A flavor of these names, texts for every agent and installed texts.
provides :: [Text] -> [Text] -> [Text] -> Provides
provides names everyAgent files =
    Provides
        { contexts = Set.fromList (map name names)
        , everyAgent = Set.fromList (map Key everyAgent)
        , files = Set.fromList (map Key files)
        }

lockFrom :: Parts -> Lock
lockFrom (texts, contexts, flavors) =
    either (error . show) id (mkLock texts contexts flavors)

genLock :: Gen Lock
genLock = lockFrom <$> genParts

-- | Two locks: equal, one part apart, or unrelated.
genLockPair :: Gen (Lock, Lock)
genLockPair = do
    old <- genParts
    new <- Gen.frequency [(1, pure old), (6, genNear old), (3, genParts)]
    pure (lockFrom old, lockFrom new)

{- | Few keys, names, sizes and fingerprints: equal sections, repeated headings
and texts no context holds are common.
-}
genParts :: Gen Parts
genParts = do
    texts <-
        genMap 4 (Key <$> Gen.element ["a.md", "b/a.md", "\233\n", "z"]) genRows
    contexts <- genMap 4 (Gen.element names) (genKeys texts)
    flavors <- genFlavors texts contexts
    pure (texts, contexts, flavors)
  where
    names =
        map
            name
            [ "lead/plain"
            , "lead/headless"
            , "lead/a"
            , "lead/headless/a"
            , "role/a"
            , "role/plain-b"
            , "skill/a"
            , "skill/plain"
            ]

genNear :: Parts -> Gen Parts
genNear (texts, contexts, flavors) =
    Gen.frequency
        [ (2, (,contexts,flavors) <$> atOne (reworked genRows) texts)
        , (4, (,contexts,flavors) <$> swapped texts)
        , (2, (texts,,flavors) <$> atOne (reworked (genKeys texts)) contexts)
        , (1, (texts,contexts,) <$> genFlavors texts contexts)
        ]
  where
    reworked new items = Gen.choice [Gen.shuffle items, Gen.subsequence items, new]

-- | The same keys and values, paired anew: sections move between texts.
swapped :: (Ord k) => Map k a -> Gen (Map k a)
swapped values =
    Map.fromList . zip (Map.keys values) <$> Gen.shuffle (Map.elems values)

-- | Changes the value of one key, if there is any.
atOne :: (Ord k) => (a -> Gen a) -> Map k a -> Gen (Map k a)
atOne change values
    | Map.null values = pure values
    | otherwise = do
        (key, value) <- Gen.element (Map.toList values)
        changed <- change value
        pure (Map.insert key changed values)

genRows :: Gen [Row]
genRows = Gen.list (Range.constant 0 4) $ do
    section <- SectionName <$> Gen.element ["A", "A", "\"\\ \8232"]
    bytes <- Gen.element [0, 7, 2175]
    hash <- Fingerprint <$> Gen.element ["7fb9a7908509", "e924ffbcd547", "0"]
    pure Row {section, bytes, hash}

genKeys :: Map Key [Row] -> Gen [Key]
genKeys = Gen.shuffle <=< Gen.subsequence . Map.keys

genFlavors :: Map Key [Row] -> Map Name [Key] -> Gen (Map Flavor Provides)
genFlavors texts contexts =
    genMap 2 (Flavor <$> Gen.element ["claude-code", "opencode"]) $
        Provides <$> some contexts <*> some texts <*> some texts
  where
    some :: (Ord k) => Map k a -> Gen (Set k)
    some = fmap Set.fromList . Gen.subsequence . Map.keys

genMap :: (Ord k) => Int -> Gen k -> Gen a -> Gen (Map k a)
genMap most key value = Gen.map (Range.constant 0 most) ((,) <$> key <*> value)
