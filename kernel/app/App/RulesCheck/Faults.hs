{- | The planted faults of a rule set: each breaks one rule on a small tree
that keeps every rule, so a rule that went blind shows.
-}
module App.RulesCheck.Faults (
    FaultSet (..),
    Fault (..),
    TreePath (toFilePath),
    unplanted,
    planted,
    faultProblems,
) where

import App.RulesCheck.Book (DeslopRun (..), Finding (..), RuleId (..))
import Control.Applicative ((<|>))
import Data.Aeson (
    FromJSON (..),
    FromJSONKey (..),
    FromJSONKeyFunction (..),
    withObject,
    withText,
    (.:),
    (.:?),
 )
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Object, Parser)
import Data.Char (isUpper)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (traverse_)
import Data.List ((\\))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import System.FilePath (isRelative, splitDirectories)

data FaultSet = FaultSet {tree :: Map TreePath Content, faults :: [Fault]}
    deriving stock (Eq, Show)

data Fault = Fault {rule :: RuleId, change :: Change}
    deriving stock (Eq, Show)

data Change
    = -- | Files the tree gains, or whose content it swaps.
      Adds (Map TreePath Content)
    | Removes TreePath
    deriving stock (Eq, Show)

-- | A file's whole text, or what it imports.
data Content = Whole Text | Imports [Text]
    deriving stock (Eq, Show)

-- | A path that stays below the tree it is written in.
newtype TreePath = TreePath {toFilePath :: FilePath}
    deriving stock (Eq, Ord, Show)

treePath :: Text -> Parser TreePath
treePath text
    | isRelative path && not (null parts) && ".." `notElem` parts =
        pure (TreePath path)
    | otherwise = fail ("not a path below the tree: " <> show path)
  where
    path = Text.unpack text
    parts = splitDirectories path

instance FromJSON TreePath where
    parseJSON = withText "path" treePath

instance FromJSONKey TreePath where
    fromJSONKey = FromJSONKeyTextParser treePath

instance FromJSON Content where
    parseJSON value = (Whole <$> parseJSON value) <|> (Imports <$> parseJSON value)

instance FromJSON Fault where
    parseJSON = withObject "fault" $ \fault -> do
        onlyKeys ["rule", "add", "remove"] fault
        rule <- fault .: "rule"
        adds <- fault .:? "add"
        removes <- fault .:? "remove"
        case (adds, removes) of
            (Just files, Nothing) -> pure Fault {rule, change = Adds files}
            (Nothing, Just path) -> pure Fault {rule, change = Removes path}
            _ -> fail "a fault has either add or remove"

instance FromJSON FaultSet where
    parseJSON = withObject "faults" $ \set -> do
        onlyKeys ["tree", "faults"] set
        tree <- set .: "tree"
        faults <- set .: "faults"
        case [path | Removes path <- map (.change) faults, Map.notMember path tree] of
            [] -> pure FaultSet {tree, faults}
            path : _ -> fail ("a fault removes a file the tree lacks: " <> show path.toFilePath)

-- | A key we do not know may be a typo, so the fault would not be the one written.
onlyKeys :: [Key.Key] -> Object -> Parser ()
onlyKeys known =
    traverse_ (fail . ("unknown key: " <>) . Key.toString)
        . filter (`notElem` known)
        . KeyMap.keys

-- | The tree that keeps every rule, as the text of each file.
unplanted :: FaultSet -> Map TreePath Text
unplanted set = Map.mapWithKey rendered set.tree

-- | That tree with one fault in it.
planted :: FaultSet -> Fault -> Map TreePath Text
planted set fault = case fault.change of
    Adds files -> Map.mapWithKey rendered (files <> set.tree)
    Removes path -> Map.delete path (unplanted set)

rendered :: TreePath -> Content -> Text
rendered path = \case
    Whole text -> text
    Imports names -> case Text.stripSuffix ".hs" (Text.pack path.toFilePath) of
        Just file ->
            Text.unlines
                (("module " <> moduleName file <> " where") : map ("import " <>) names)
        Nothing -> "[ " <> Text.unwords names <> " ]\n"

-- | @Facts.Gaps.Api@ of @features/facts/gaps/Facts/Gaps/Api@: a source folder is in lower case.
moduleName :: Text -> Text
moduleName file = case dropWhile (not . Text.any isUpper . Text.take 1) (Text.splitOn "/" file) of
    [] -> "Main"
    parts -> Text.intercalate "." parts

{- | What is wrong with the set, given the ids of its rules, the run on the unplanted tree
and the run on each fault's.
-}
faultProblems :: [RuleId] -> DeslopRun -> [(Fault, DeslopRun)] -> [Text]
faultProblems ids clean runs =
    ["there is no rule" | null ids]
        <> [ rule.text <> " is the id of more than one rule"
           | rule <- nubOrd (ids \\ nubOrd ids)
           ]
        <> ["there is no planted fault" | null runs]
        <> uncleanTree clean
        <> foldMap (uncurry missed) runs
        <> [ rule.text <> " has no planted fault"
           | rule <- Set.toList (Set.difference rules tried)
           ]
        <> [ rule.text <> " has a planted fault and is no rule"
           | rule <- Set.toList (Set.difference tried rules)
           ]
  where
    rules = Set.fromList ids
    tried = Set.fromList (map ((.rule) . fst) runs)

uncleanTree :: DeslopRun -> [Text]
uncleanTree = \case
    NotLoaded printed -> ["the rules did not load on the unplanted tree:\n" <> printed]
    Checked warnings findings ->
        map ("the unplanted tree warns: " <>) warnings
            <> map found (Set.toList findings)
  where
    found = \case
        Broken rule -> rule.text <> " is red on the unplanted tree"
        Unresolved rule -> rule.text <> " meets an unresolved import on the unplanted tree"

missed :: Fault -> DeslopRun -> [Text]
missed fault = \case
    NotLoaded printed -> ["the rules did not load on " <> place <> ":\n" <> printed]
    Checked _ findings ->
        [ fault.rule.text <> " stayed green on " <> place
        | Set.notMember (Broken fault.rule) findings
        ]
  where
    place = case fault.change of
        Adds files -> "+ " <> Text.intercalate ", " (map name (Map.keys files))
        Removes path -> "- " <> name path
    name = Text.pack . (.toFilePath)
