{- | The manifest: which texts exist, who gets which, and what each flavor
installs. @frontend/lib/manifest.nix@ writes it. From it, the lock is built and
the installed files are checked against their texts.

Nothing here reads a file: 'parse' gives the paths, the caller reads each.
-}
module AgentContext.Manifest (
    Manifest (..),
    SourceText (..),
    Kind (..),
    Install (..),
    Installed (..),
    Holds (..),
    parse,
    held,
    entries,
    storePathsNamed,
    Place (..),
    build,
    Finding (..),
    findingText,
    Refusal (..),
    refusalText,
) where

import AgentContext.Canonical
import AgentContext.Client (Client (..), withoutFrontmatter)
import AgentContext.Lock hiding (Refusal, parse, refusalText)
import AgentContext.Lock qualified as Lock
import AgentContext.Section (Section (..), SectionName (..), split)
import Control.Applicative ((<|>))
import Control.Monad ((>=>))
import Data.Aeson (
    FromJSON (..),
    eitherDecodeStrict,
    withObject,
    withText,
    (.:),
 )
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Containers.ListUtils (nubOrd)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)

-- | Over each file's path first, then over its text.
data Manifest file = Manifest
    { texts :: Map Key (SourceText file)
    , contexts :: Map Name [Key]
    , installed :: Map Flavor (Install file)
    }
    deriving stock (Eq, Foldable, Functor, Show, Traversable)

data SourceText file = SourceText
    { kind :: Kind
    , skill :: Maybe Text
    -- ^ The folder name of the skill whose file it is.
    , file :: file
    }
    deriving stock (Eq, Foldable, Functor, Show, Traversable)

data Kind
    = Markdown
    | -- | A @SKILL.md@.
      SkillFile
    | -- | A flat JSON of name -> text.
      Table
    deriving stock (Eq, Show)

data Install file = Install
    { configDir :: ConfigDir
    , everyAgent :: [Key]
    , client :: Client
    , files :: [Installed file]
    }
    deriving stock (Eq, Foldable, Functor, Show, Traversable)

data Installed file = Installed
    { path :: FilePath
    , holds :: Holds
    , file :: file
    }
    deriving stock (Eq, Foldable, Functor, Show, Traversable)

data Holds = InContext Name | OneText Key
    deriving stock (Eq, Show)

parse :: ByteString -> Either Refusal (Manifest FilePath)
parse =
    first (NotAManifest . Text.pack) . (eitherDecodeStrict >=> parseEither manifest)
  where
    manifest = withObject "manifest" $ \o ->
        Manifest . withSkills
            <$> (traverse sourceText =<< o .: "texts")
            <*> o .: "contexts"
            <*> (traverse install =<< o .: "installed")
    sourceText = withObject "text" $ \o ->
        SourceText <$> o .: "kind" <*> pure Nothing <*> o .: "file"
    install = withObject "flavor" $ \o ->
        Install
            <$> (dirIn =<< o .: "configDir")
            <*> o .: "everyAgent"
            <*> (clientIn =<< o .: "preloads")
            <*> (traverse installedAt . Map.toList =<< o .: "files")
    installedAt (path, value) = do
        holds <- holdsIn value
        pure Installed {path, holds, file = path}
    holdsIn = withObject "installed file" $ \o ->
        (InContext <$> o .: "context") <|> (OneText <$> o .: "text")
    dirIn dir = maybe (fail ("no config dir: " <> show dir)) pure (configDir dir)

instance FromJSON Kind where
    parseJSON = withText "kind" $ \case
        "markdown" -> pure Markdown
        "skill" -> pure SkillFile
        "table" -> pure Table
        other -> fail ("no such kind: " <> show other)

-- | Claude Code sends a role's skills as messages, OpenCode in the role's file.
clientIn :: Text -> Parser Client
clientIn = \case
    "message" -> pure ClaudeCode
    "file" -> pure OpenCode
    other -> fail ("no such preloads: " <> show other)

-- | A file belongs to the skill whose @SKILL.md@ is in a folder above it.
withSkills :: Map Key (SourceText file) -> Map Key (SourceText file)
withSkills texts = Map.mapWithKey (\key source -> source {skill = skillOf key}) texts
  where
    skillOf (Key key) =
        listToMaybe
            [ snd (Text.breakOnEnd "/" (Text.dropEnd 1 folder))
            | folder <- folders
            , folder `Text.isPrefixOf` key
            ]
    folders =
        [ fst (Text.breakOnEnd "/" key)
        | (Key key, SourceText {kind = SkillFile}) <- Map.toList texts
        ]

{- | All texts a session or a subagent of this name holds in a flavor, each
once. Nothing when a context it needs is not there.
-}
held :: Map Name [Key] -> Install file -> Name -> Maybe [Key]
held contexts install name =
    nubOrd . (install.everyAgent <>) . concat
        <$> traverse (`Map.lookup` contexts) (startsWith <> [name])
  where
    startsWith = case name of
        -- A person types a skill in a lead's session.
        Skill _ -> [Lead mode | InContext (Lead mode) <- map (.holds) install.files]
        RoleAsRoot _ role -> [Role role]
        Role _ -> []
        Lead _ -> []

-- | Where a store path is named.
data Place = InSource Key | InInstalled Flavor FilePath
    deriving stock (Eq, Show)

{- | Each store path in a text or an installed file, and the first place that
names it. The caller reads what each holds, for 'build'.
-}
storePathsNamed :: Manifest Text -> Map StorePath Place
storePathsNamed manifest =
    Map.fromListWith (\_ firstPlace -> firstPlace) $
        [ (path, InSource key)
        | (key, source) <- Map.toList manifest.texts
        , path <- storePaths sourceDir source.file
        ]
            <> [ (path, InInstalled flavor installed.path)
               | (flavor, install) <- Map.toList manifest.installed
               , installed <- install.files
               , path <- storePaths install.configDir installed.file
               ]

{- | The lock of the texts, and what is wrong with the installed files. The store
paths are those of 'storePathsNamed', each with its bytes or why it has none.
-}
build ::
    Manifest Text ->
    Map StorePath (Place, Either Text ByteString) ->
    Either Refusal (Lock, [Finding])
build manifest stores = do
    rows <- Map.traverseWithKey rowsOf manifest.texts
    lock <-
        first LockRefused $
            mkLock rows manifest.contexts (itemsOf <$> manifest.installed)
    unlike <-
        concat
            <$> traverse (uncurry (notItsTexts manifest)) (Map.toList manifest.installed)
    pure (lock, unlike <> foldMap badPath (Map.toList stores))
  where
    badPath (path, (place, content)) = case content of
        Left why -> [Unreadable path place why]
        Right bytes -> [NoSuchText path place | Set.notMember bytes ours]
    -- By content: two of our files share a name.
    ours = Set.fromList [encodeUtf8 source.file | source <- Map.elems manifest.texts]

rowsOf :: Key -> SourceText Text -> Either Refusal [Row]
rowsOf key source = case source.kind of
    Table -> map entry . Map.toAscList <$> entries key source
    Markdown -> Right sections
    SkillFile -> Right sections
  where
    sections = map rowOf (split (canonicalSource source))
    entry (name, text) =
        rowOf Section {name = SectionName name, text = canonical sourceDir Nothing text}

-- | The texts of a table, by name.
entries :: Key -> SourceText Text -> Either Refusal (Map Text Text)
entries key source =
    first (NotATable key . Text.pack) (eitherDecodeStrict (encodeUtf8 source.file))

itemsOf :: Install file -> Set Item
itemsOf install =
    Set.fromList $
        [Reads name | InContext name <- map (.holds) install.files]
            <> map EveryAgent install.everyAgent

notItsTexts ::
    Manifest Text -> Flavor -> Install Text -> Either Refusal [Finding]
notItsTexts manifest flavor install = concat <$> traverse check install.files
  where
    check installed = case isItsTexts manifest install installed of
        Nothing -> Left (HoldsNoText flavor installed.path)
        Just True -> Right []
        Just False -> Right [NotItsTexts flavor installed.path installed.holds]

{- | A skill's file and a text installed alone are compared whole, frontmatter
included. A lead's or a role's file is our texts with one blank line between,
under a frontmatter the backend writes. Nothing when a text is not there.
-}
isItsTexts :: Manifest Text -> Install Text -> Installed Text -> Maybe Bool
isItsTexts manifest install installed = case installed.holds of
    OneText key -> isWhole <$> Map.lookup key manifest.texts
    InContext name -> do
        keys <- Map.lookup name manifest.contexts
        sources <- traverse (`Map.lookup` manifest.texts) keys
        pure $ case (name, sources) of
            (Skill _, [source]) -> isWhole source
            _ -> joined sources == trimmed (withoutFrontmatter (canonicalFile Nothing))
  where
    isWhole source = canonicalFile source.skill == canonicalSource source
    canonicalFile skill = canonical install.configDir skill installed.file
    joined = Text.intercalate "\n\n" . map (trimmed . body) . filter inFile
    inFile source = case install.client of
        ClaudeCode -> source.kind /= SkillFile
        OpenCode -> True
    body source = case source.kind of
        SkillFile -> withoutFrontmatter (canonicalSource source)
        Markdown -> canonicalSource source
        Table -> canonicalSource source
    trimmed = Text.dropAround (== '\n')

canonicalSource :: SourceText Text -> Text
canonicalSource source = canonical sourceDir source.skill source.file

data Finding
    = NotItsTexts Flavor FilePath Holds
    | -- | Its content is none of our texts, so no lock sees it change.
      NoSuchText StorePath Place
    | -- | With the system's words.
      Unreadable StorePath Place Text
    deriving stock (Eq, Show)

findingText :: Finding -> Text
findingText = \case
    NotItsTexts flavor path holds ->
        placeText (InInstalled flavor path) <> " is not " <> holdsText holds
    NoSuchText (StorePath path) place ->
        placeText place <> " names " <> path <> ", which is none of the texts"
    Unreadable (StorePath path) place why ->
        placeText place <> " names " <> path <> ", which cannot be read: " <> why
  where
    holdsText = \case
        InContext name -> "the texts of " <> nameText name
        OneText (Key key) -> key
    placeText = \case
        InSource (Key key) -> key
        InInstalled (Flavor flavor) path -> "flavor " <> flavor <> ": " <> Text.pack path

-- | Why a manifest is refused.
data Refusal
    = -- | With the JSON reader's words.
      NotAManifest Text
    | NotATable Key Text
    | -- | An installed file of a text or a context that is not there.
      HoldsNoText Flavor FilePath
    | LockRefused Lock.Refusal
    deriving stock (Eq, Show)

refusalText :: Refusal -> Text
refusalText = \case
    NotAManifest why -> "not a manifest: " <> why
    NotATable (Key key) why -> key <> " is no table of texts: " <> why
    HoldsNoText (Flavor flavor) path ->
        "flavor "
            <> flavor
            <> ": "
            <> Text.pack path
            <> " holds a text that is not there"
    LockRefused refusal -> Lock.refusalText refusal
