{- | The lock: the sections of every text, by size and fingerprint, and who
reads which text.
-}
module AgentContext.Lock (
    Lock (texts, contexts, flavors),
    mkLock,
    empty,
    Provides (..),
    Key (..),
    sectionText,
    Row (..),
    rowOf,
    Flavor (..),
    flavorText,
    Name (..),
    Mode (..),
    RoleId (text),
    SkillId (text),
    skillId,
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
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList, traverse_)
import Data.List (sort, uncons, (\\))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Numeric.Natural (Natural)

{- | Made by 'mkLock' only: a key in a context or a flavor has its text, a
context lists it once, and a name in a flavor has its context.
-}
data Lock = Lock
    { texts :: Map Key [Row]
    , contexts :: Map Name [Key]
    -- ^ In the order they are read.
    , flavors :: Map Flavor Provides
    }
    deriving stock (Eq, Show)

-- | What an install gives its agents.
data Provides = Provides
    { contexts :: Set Name
    , everyAgent :: Set Key
    -- ^ The texts all its agents get, beside their contexts.
    , files :: Set Key
    -- ^ The texts it installs, each as a file of its own.
    }
    deriving stock (Eq, Show)

instance FromJSON Provides where
    parseJSON = withObject "flavor" $ \o ->
        Provides <$> o .: "contexts" <*> o .: "everyAgent" <*> o .: "files"

mkLock ::
    Map Key [Row] ->
    Map Name [Key] ->
    Map Flavor Provides ->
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
        (Left . uncurry KeyTwice)
        [ (name, key)
        | (name, keys) <- Map.toList contexts
        , key <- keys \\ nubOrd keys
        ]
    traverse_
        (Left . uncurry NameWithoutContext)
        [ (flavor, name)
        | (flavor, provides) <- Map.toList flavors
        , name <- toList provides.contexts
        , Map.notMember name contexts
        ]
    traverse_
        (Left . uncurry FlavorKeyWithoutText)
        [ (flavor, key)
        | (flavor, provides) <- Map.toList flavors
        , key <- toList (provides.everyAgent <> provides.files)
        , Map.notMember key texts
        ]
    pure Lock {texts, contexts, flavors}

-- | What a base with no lock yet has.
empty :: Lock
empty = Lock Map.empty Map.empty Map.empty

-- | A text's path from the repo root.
newtype Key = Key Text
    deriving stock (Eq, Ord, Show)
    deriving newtype (FromJSON, FromJSONKey, ToJSON)

-- | Where a section is, for a person.
sectionText :: Key -> SectionName -> Text
sectionText (Key key) (SectionName section) = key <> " > " <> section

-- | An install: a client and its settings.
newtype Flavor = Flavor Text
    deriving stock (Eq, Ord, Show)
    deriving newtype (FromJSON, FromJSONKey)

flavorText :: Flavor -> Text
flavorText (Flavor flavor) = "flavor " <> flavor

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
        pure Row {section = SectionName section, bytes, hash = Fingerprint hash}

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

-- | Made by 'skillId' only: the name of a skill's folder.
newtype SkillId = SkillId {text :: Text}
    deriving stock (Eq, Ord, Show)

parseName :: Text -> Maybe Name
parseName name = do
    (kind, rest) <- uncons (Text.splitOn "/" name)
    ($ rest) =<< lookup kind nameKinds

-- | Each kind of name: the part before its first slash, and how the rest reads.
nameKinds :: [(Text, [Text] -> Maybe Name)]
nameKinds = [("lead", lead), ("role", role), ("skill", skill)]
  where
    lead = \case
        ["plain"] -> Just (Lead Plain)
        ["headless"] -> Just (Lead Headless)
        [who] -> RoleAsRoot Plain <$> roleId who
        ["headless", who] -> RoleAsRoot Headless <$> roleId who
        _ -> Nothing
    role = \case
        [who] -> Role <$> roleId who
        _ -> Nothing
    skill = \case
        [folder] -> Skill <$> skillId folder
        _ -> Nothing
    roleId who = RoleId who <$ guard (who `notElem` ["", "plain", "headless"])

skillId :: Text -> Maybe SkillId
skillId folder = SkillId folder <$ guard (folder /= "")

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
    members 0 [("contexts", contexts), ("flavors", flavors), ("texts", texts)]
        <> "\n"
  where
    contexts = part nameText (list 2 . map atom) lock.contexts
    flavors = part (\(Flavor flavor) -> flavor) provided lock.flavors
    texts = part (\(Key key) -> key) (list 2 . map rowLine) lock.texts
    provided provides =
        members
            2
            [
                ( "contexts"
                , list 3 . map atom . sort . map nameText . toList $ provides.contexts
                )
            , ("everyAgent", keys provides.everyAgent)
            , ("files", keys provides.files)
            ]
    keys = list 3 . map atom . toList
    part :: (k -> Text) -> (a -> ByteString) -> Map k a -> ByteString
    part keyText value = members 1 . Map.toAscList . Map.mapKeys keyText . fmap value
    list depth = block depth "[" "]"

-- | An object at a depth, its members in the order given.
members :: Int -> [(Text, ByteString)] -> ByteString
members depth values =
    block depth "{" "}" [atom key <> ": " <> value | (key, value) <- values]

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
    | KeyTwice Name Key
    | NameWithoutContext Flavor Name
    | FlavorKeyWithoutText Flavor Key
    deriving stock (Eq, Show)

refusalText :: Refusal -> Text
refusalText = \case
    NotALock why -> "not a lock: " <> why
    NotAsWritten ->
        "not as the program writes it: a doubled key or an edit by hand"
    KeyWithoutText name (Key key) ->
        nameText name <> " reads " <> key <> ", which has no text"
    KeyTwice name (Key key) -> nameText name <> " lists " <> key <> " twice"
    NameWithoutContext flavor name ->
        flavorText flavor <> " lists " <> nameText name <> ", which has no context"
    FlavorKeyWithoutText flavor (Key key) ->
        flavorText flavor <> " lists " <> key <> ", which has no text"
