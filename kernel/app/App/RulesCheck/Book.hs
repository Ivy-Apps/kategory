{- | What Deslop reads and prints: a rule book, and one run of @deslop check@.

Only the keys the checks need are read: Deslop itself refuses an unknown one.
-}
module App.RulesCheck.Book (
    Book (..),
    Rule (..),
    RuleId (..),
    Pattern (..),
    DeslopRun (..),
    Finding (..),
    parseRun,
) where

import Data.Aeson (FromJSON (..), ToJSON, withObject, (.!=), (.:), (.:?))
import Data.Char (isDigit)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text

newtype Book = Book {rules :: [Rule]}
    deriving stock (Eq, Show)

newtype RuleId = RuleId {text :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (FromJSON, ToJSON)

-- | A glob over modules, such as @Facts/*/Api@. A @{{Name}}@ in it stands for one part.
newtype Pattern = Pattern {text :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (FromJSON, ToJSON)

data Rule = Rule
    { id :: RuleId
    , target :: Pattern
    , exclude :: [Pattern]
    , forbids :: [Pattern]
    , exists :: [Pattern]
    }
    deriving stock (Eq, Show)

instance FromJSON Book where
    parseJSON = withObject "rule book" $ \book -> Book <$> book .: "rules"

instance FromJSON Rule where
    parseJSON = withObject "rule" $ \rule -> do
        id' <- rule .: "id"
        target <- rule .: "target"
        exclude <- rule .:? "exclude" .!= []
        forbids <- traverse (.: "import") =<< rule .:? "forbids" .!= []
        exists <- traverse (.: "module") =<< rule .:? "exists" .!= []
        pure Rule {id = id', target, exclude, forbids, exists}

data DeslopRun
    = -- | It judged nothing, such as on a book that does not parse: all it printed.
      NotLoaded Text
    | -- | It judged the tree: its warnings and its findings.
      Checked [Text] (Set Finding)
    deriving stock (Eq, Show)

data Finding
    = -- | A module breaks the rule.
      Broken RuleId
    | -- | Deslop could not tell: an import of the module leads to no file.
      Unresolved RuleId
    deriving stock (Eq, Ord, Show)

{- | A run's stdout, then its stderr. Deslop prints its verdict on stdout and
its findings on stderr. The exit code tells nothing: a book that does not load
exits 1, as a finding does.
-}
parseRun :: Text -> Text -> DeslopRun
parseRun out err
    | any isVerdict (Text.lines plainOut) =
        Checked
            (filter ("WARNING" `Text.isInfixOf`) printed)
            (Set.fromList (foldMap finding printed))
    | otherwise = NotLoaded . Text.strip $ plainOut <> plainErr
  where
    plainOut = withoutColour out
    plainErr = withoutColour err
    printed = Text.lines plainOut <> Text.lines plainErr

-- | @Checked 5 modules enforcing 3 rules@, behind a symbol.
isVerdict :: Text -> Bool
isVerdict line = case dropWhile (/= "Checked") (Text.words line) of
    _ : count : "modules" : _ -> Text.all isDigit count
    _ -> False

{- | The first line of a finding: @# book#rule#module@, with @#unresolved#import@
behind it when Deslop could not resolve that import.
-}
finding :: Text -> [Finding]
finding line = case Text.splitOn "#" <$> Text.stripPrefix "# " line of
    Just (_book : rule : _module : rest)
        | "unresolved" `elem` rest -> [Unresolved (RuleId rule)]
        | otherwise -> [Broken (RuleId rule)]
    _ -> []

-- | The text without its ANSI colour codes, @ESC [ 31 m@.
withoutColour :: Text -> Text
withoutColour text = case Text.splitOn "\ESC[" text of
    [] -> ""
    first : coded -> first <> foldMap (Text.drop 1 . Text.dropWhile isCode) coded
  where
    isCode char = isDigit char || char == ';'
