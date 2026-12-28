{- | The lock: the sections of every text, by size and fingerprint, and who
reads which text.
-}
module AgentContext.Lock (
    Lock (texts, contexts, flavors),
    mkLock,
    Key (..),
    Row (..),
    rowOf,
    Flavor (..),
    Name (..),
    Mode (..),
    RoleId (text),
    SkillId (text),
    parseName,
    nameText,
    write,
    parse,
    Refusal (..),
    refusalText,
) where

import AgentContext.Section
import Control.Monad (guard, unless)
import Data.Aeson (
    FromJSON (..),
    FromJSONKey (..),
    FromJSONKeyFunction (..),
    ToJSON,
    eitherDecodeStrict,
    encode,
    withObject,
    withText,
    (.:),
 )
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (toList, traverse_)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Numeric.Natural (Natural)

{- | Made by 'mkLock' only: a key in a context has its text, and a name in a
flavor has its context.
-}
data Lock = Lock
    { texts :: Map Key [Row]
    , contexts :: Map Name [Key]
    -- ^ In the order they are read.
    , flavors :: Map Flavor (Set Name)
    }
    deriving stock (Eq, Show)

mkLock ::
    Map Key [Row] ->
    Map Name [Key] ->
    Map Flavor (Set Name) ->
    Either Refusal Lock
mkLock texts contexts flavors = do
    traverse_
        (Left . uncurry KeyWithoutText)
        [ (name, key)
        | (name, keys) <- Map.toList contexts
        , key <- keys
        , Map.notMember key texts
        ]
    traverse_
        (Left . uncurry NameWithoutContext)
        [ (flavor, name)
        | (flavor, names) <- Map.toList flavors
        , name <- toList names
        , Map.notMember name contexts
        ]
    pure Lock {texts, contexts, flavors}

-- | A text's path from the repo root.
newtype Key = Key Text
    deriving stock (Eq, Ord, Show)
    deriving newtype (FromJSON, FromJSONKey, ToJSON)

-- | An install: a client and its settings.
newtype Flavor = Flavor Text
    deriving stock (Eq, Ord, Show)
    deriving newtype (FromJSON, FromJSONKey)

-- | One section of a text.
data Row = Row
    { section :: SectionName
    , bytes :: Natural
    -- ^ In UTF-8, the newlines the fingerprint skips included.
    , hash :: Fingerprint
    }
    deriving stock (Eq, Ord, Show)

instance FromJSON Row where
    parseJSON value = do
        (section, bytes, hash) <- parseJSON value
        pure
            Row
                { section = SectionName section
                , bytes
                , hash = Fingerprint hash
                }

rowOf :: Section -> Row
rowOf section =
    Row
        { section = section.name
        , bytes = fromIntegral . ByteString.length . encodeUtf8 $ section.text
        , hash = fingerprint section.text
        }

-- | Who starts with a context.
data Name
    = Lead Mode
    | -- | A role run as the root session.
      RoleAsRoot Mode RoleId
    | Role RoleId
    | Skill SkillId
    deriving stock (Eq, Ord, Show)

data Mode = Plain | Headless
    deriving stock (Eq, Ord, Show)

-- | Made by 'parseName' only, so no role reads as a mode in @lead/plain@.
newtype RoleId = RoleId {text :: Text}
    deriving stock (Eq, Ord, Show)

-- | Made by 'parseName' only.
newtype SkillId = SkillId {text :: Text}
    deriving stock (Eq, Ord, Show)

parseName :: Text -> Maybe Name
parseName name = case Text.splitOn "/" name of
    ["lead", "plain"] -> Just (Lead Plain)
    ["lead", "headless"] -> Just (Lead Headless)
    ["lead", role] -> RoleAsRoot Plain <$> roleId role
    ["lead", "headless", role] -> RoleAsRoot Headless <$> roleId role
    ["role", role] -> Role <$> roleId role
    ["skill", skill] -> Skill (SkillId skill) <$ guard (skill /= "")
    _ -> Nothing
  where
    roleId role = RoleId role <$ guard (role `notElem` ["", "plain", "headless"])

nameText :: Name -> Text
nameText = \case
    Lead Plain -> "lead/plain"
    Lead Headless -> "lead/headless"
    RoleAsRoot Plain role -> "lead/" <> role.text
    RoleAsRoot Headless role -> "lead/headless/" <> role.text
    Role role -> "role/" <> role.text
    Skill skill -> "skill/" <> skill.text

instance FromJSON Name where
    parseJSON = withText "name" nameIn

instance FromJSONKey Name where
    fromJSONKey = FromJSONKeyTextParser nameIn

nameIn :: Text -> Parser Name
nameIn name =
    maybe (fail ("no such kind of name: " <> show name)) pure (parseName name)

{- | JSON with sorted keys, a line per row, key and name, and a final newline: one
changed section is one changed line.
-}
write :: Lock -> ByteString
write lock =
    block 0 "{" "}" [contexts, flavors, texts] <> "\n"
  where
    contexts =
        part "contexts" . Map.mapKeys nameText . fmap (map atom) $ lock.contexts
    flavors =
        part "flavors"
            . Map.mapKeys (\(Flavor flavor) -> flavor)
            . fmap (map atom . sort . map nameText . toList)
            $ lock.flavors
    texts =
        part "texts" . Map.mapKeys (\(Key key) -> key) . fmap (map rowLine) $
            lock.texts
    part name lists =
        member name . block 1 "{" "}" $
            [ member key (block 2 "[" "]" items)
            | (key, items) <- Map.toAscList lists
            ]
    member :: Text -> ByteString -> ByteString
    member key value = atom key <> ": " <> value

rowLine :: Row -> ByteString
rowLine Row {section = SectionName section, bytes, hash = Fingerprint hash} =
    "[" <> ByteString.intercalate ", " [atom section, atom bytes, atom hash] <> "]"

-- | Items between two brackets, each on its own line, at a depth.
block :: Int -> ByteString -> ByteString -> [ByteString] -> ByteString
block depth open close = \case
    [] -> open <> close
    items ->
        open
            <> ByteString.intercalate "," (map (line (depth + 1) <>) items)
            <> line depth
            <> close
  where
    line n = "\n" <> ByteString.concat (replicate n "  ")

atom :: (ToJSON a) => a -> ByteString
atom = Lazy.toStrict . encode

{- | Takes only the bytes 'write' gives. aeson keeps the first of a doubled key
in silence; here that file is refused.
-}
parse :: ByteString -> Either Refusal Lock
parse file = do
    (texts, contexts, flavors) <-
        first (NotALock . Text.pack) $
            eitherDecodeStrict file >>= parseEither parts
    lock <- mkLock texts contexts flavors
    unless (write lock == file) (Left NotAsWritten)
    pure lock
  where
    parts = withObject "lock" $ \lock ->
        (,,) <$> lock .: "texts" <*> lock .: "contexts" <*> lock .: "flavors"

-- | Why a lock is refused.
data Refusal
    = -- | With the JSON reader's words.
      NotALock Text
    | NotAsWritten
    | KeyWithoutText Name Key
    | NameWithoutContext Flavor Name
    deriving stock (Eq, Show)

refusalText :: Refusal -> Text
refusalText = \case
    NotALock why -> "not a lock: " <> why
    NotAsWritten ->
        "not as the program writes it: a doubled key or an edit by hand"
    KeyWithoutText name (Key key) ->
        nameText name <> " reads " <> key <> ", which has no text"
    NameWithoutContext (Flavor flavor) name ->
        "flavor " <> flavor <> " lists " <> nameText name <> ", which has no context"
