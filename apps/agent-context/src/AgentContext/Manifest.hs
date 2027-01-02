{- | The manifest: which texts exist, who gets which, and what each flavor
installs. @frontend/lib/manifest.nix@ writes it. From it, the lock is built and
the installed files are checked against their texts.

Nothing here reads a file: 'parse' gives the paths, the caller reads each.
-}
module AgentContext.Manifest (
    Manifest (..),
    SourceText (..),
    Kind (..),
    skillOf,
    Install (..),
    Installed (..),
    Holds (..),
    parse,
    held,
    installs,
    agentFile,
    entries,
    Stored (..),
    storePathsNamed,
    Place (..),
    build,
    Finding (..),
    findingText,
    Refusal (..),
    refusalText,
) where

import AgentContext.Canonical
import AgentContext.Client (Client (..), preloadsExactly, withoutFrontmatter)
import AgentContext.Lock hiding (Refusal, parse, refusalText)
import AgentContext.Lock qualified as Lock
import AgentContext.Section (Section (..), SectionName (..), split)
import Data.Aeson (
    eitherDecodeStrict,
    withObject,
    (.:),
    (.:?),
 )
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (isRight)
import Data.Foldable (asum, traverse_)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', encodeUtf8)

{- | Over each file's path first, then over its text. 'parse' gives only one
whose keys and names are all there: see 'refusals'.
-}
data Manifest file = Manifest
    { texts :: Map Key (SourceText file)
    , contexts :: Map Name [Key]
    , installed :: Map Flavor (Install file)
    }
    deriving stock (Eq, Foldable, Functor, Show, Traversable)

data SourceText file = SourceText
    { kind :: Kind
    , file :: file
    }
    deriving stock (Eq, Foldable, Functor, Show, Traversable)

data Kind
    = -- | With the skill in whose folder it is, if any.
      Markdown (Maybe SkillId)
    | -- | A @SKILL.md@.
      SkillFile SkillId
    | -- | A flat JSON of name -> text.
      Table
    deriving stock (Eq, Show)

-- | The skill whose file a text is.
skillOf :: Kind -> Maybe SkillId
skillOf = \case
    Markdown skill -> skill
    SkillFile skill -> Just skill
    Table -> Nothing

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
parse bytes = do
    manifest <-
        first (NotAManifest . Text.pack) $
            eitherDecodeStrict bytes >>= parseEither manifestIn
    traverse_ Left (refusals manifest)
    pure manifest
  where
    manifestIn = withObject "manifest" $ \o ->
        Manifest . withSkills
            <$> (Map.traverseWithKey sourceText =<< o .: "texts")
            <*> o .: "contexts"
            <*> (traverse install =<< o .: "installed")
    sourceText key = withObject "text" $ \o ->
        SourceText <$> (kindIn key =<< o .: "kind") <*> o .: "file"
    install = withObject "flavor" $ \o ->
        Install
            <$> (dirIn =<< o .: "configDir")
            <*> o .: "everyAgent"
            <*> (clientIn =<< o .: "client")
            <*> (traverse installedAt . Map.toList =<< o .: "files")
    installedAt (path, value) = do
        holds <- holdsIn value
        pure Installed {path, holds, file = path}
    holdsIn = withObject "installed file" $ \o ->
        ((,) <$> o .:? "context" <*> o .:? "text") >>= \case
            (Just name, Nothing) -> pure (InContext name)
            (Nothing, Just key) -> pure (OneText key)
            (Just _, Just _) -> fail "an installed file with a context and a text"
            (Nothing, Nothing) -> fail "an installed file with no context and no text"
    dirIn dir = maybe (fail ("no config dir: " <> show dir)) pure (configDir dir)

-- | 'withSkills' gives a Markdown text its skill.
kindIn :: Key -> Text -> Parser Kind
kindIn key = \case
    "markdown" -> pure (Markdown Nothing)
    "skill" ->
        maybe (fail ("a skill's file in no folder: " <> show key)) (pure . SkillFile) $
            skillId (snd (Text.breakOnEnd "/" (Text.dropEnd 1 (folderOf key))))
    "table" -> pure Table
    other -> fail ("no such kind: " <> show other)

-- | With the slash at its end.
folderOf :: Key -> Text
folderOf (Key key) = fst (Text.breakOnEnd "/" key)

-- | By its name in @adapters/agent-context.nix@.
clientIn :: Text -> Parser Client
clientIn = \case
    "claude" -> pure ClaudeCode
    "opencode" -> pure OpenCode
    "antigravity" -> pure Antigravity
    other -> fail ("no such client: " <> show other)

-- | A file belongs to the skill whose @SKILL.md@ is in a folder above it.
withSkills :: Map Key (SourceText file) -> Map Key (SourceText file)
withSkills texts = Map.mapWithKey owned texts
  where
    owned key source = case source.kind of
        Markdown _ -> source {kind = Markdown (above key)}
        SkillFile _ -> source
        Table -> source
    above (Key key) =
        listToMaybe [skill | (folder, skill) <- folders, folder `Text.isPrefixOf` key]
    folders =
        [ (folderOf key, skill)
        | (key, SourceText {kind = SkillFile skill}) <- Map.toList texts
        ]

{- | What a manifest names and lacks, or pairs wrongly. The lock's own rules on
its references are the manifest's too.
-}
refusals :: Manifest file -> [Refusal]
refusals manifest =
    either (pure . LockRefused) (const []) lock
        <> [ EveryAgentNotInstalled flavor key
           | (flavor, install) <- flavors
           , not (isInEachFile install.client)
           , key <- install.everyAgent
           , OneText key `notElem` map (.holds) install.files
           ]
        <> [ SkillNeedsOneLead flavor skill
           | (flavor, install) <- flavors
           , length (leadsIn install) /= 1
           , InContext (Skill skill) <- map (.holds) install.files
           ]
        <> [ RootWithoutRole mode role
           | RoleAsRoot mode role <- Map.keys manifest.contexts
           , Map.notMember (Role role) manifest.contexts
           ]
        <> [ HoldsOtherSkill skill key
           | (Skill skill, keys) <- Map.toList manifest.contexts
           , key <- keys
           , Just SourceText {kind = SkillFile other} <- [Map.lookup key manifest.texts]
           , other /= skill
           ]
  where
    lock =
        mkLock
            ([] <$ manifest.texts)
            manifest.contexts
            (provides <$> manifest.installed)
    flavors = Map.toList manifest.installed

-- | Whether each agent's file starts with the texts every agent gets.
isInEachFile :: Client -> Bool
isInEachFile = \case
    ClaudeCode -> False
    OpenCode -> False
    Antigravity -> True

-- | The leads whose sessions a flavor starts, each once.
leadsIn :: Install file -> [Name]
leadsIn install =
    nubOrd [Lead mode | InContext (Lead mode) <- map (.holds) install.files]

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
        Skill _ -> leadsIn install
        RoleAsRoot _ role -> [Role role]
        Role _ -> []
        Lead _ -> []

{- | Whether an agent of this name can start in a flavor. A role runs as the root
session from its own file, or from one of that name.
-}
installs :: Install file -> Name -> Bool
installs install name =
    has name || case name of
        RoleAsRoot mode role -> has (Lead mode) && has (Role role)
        Lead _ -> False
        Role _ -> False
        Skill _ -> False
  where
    has = (`elem` map (.holds) install.files) . InContext

{- | The file an agent of this name runs from, in a flavor that 'installs' it. A
skill runs in the lead's session.
-}
agentFile :: Install file -> Name -> Maybe (Installed file)
agentFile install name = asum (map fileOf candidates)
  where
    fileOf agent = find ((== InContext agent) . (.holds)) install.files
    candidates = case name of
        Skill _ -> leadsIn install
        RoleAsRoot _ role -> [name, Role role]
        Role _ -> [name]
        Lead _ -> [name]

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

-- | What a store path holds. A folder's files are by name.
data Stored = File ByteString | Folder (Map FilePath ByteString)
    deriving stock (Eq, Show)

{- | The lock of the texts, and what is wrong with the installed files. The store
paths are those of 'storePathsNamed', each with what it holds or why it cannot
be read.
-}
build ::
    Manifest Text ->
    Map StorePath (Place, Either Text Stored) ->
    Either Refusal (Lock, [Finding])
build manifest stores = do
    rows <- Map.traverseWithKey rowsOf manifest.texts
    lock <-
        first LockRefused $
            mkLock rows manifest.contexts (provides <$> manifest.installed)
    pure (lock, unlike <> foldMap badPath (Map.toList stores))
  where
    unlike =
        Map.foldMapWithKey
            (notItsTexts manifest <> notItsSkills manifest)
            manifest.installed
    badPath (path, (place, content)) = case content of
        Left why -> [Unreadable path place why]
        Right (File bytes) -> [NoSuchText path place | Set.notMember bytes ours]
        Right (Folder files) -> inFolder path place (Map.filter isText files)
    -- A file that is no text, such as a picture, can be none of ours. A folder
    -- of only those would hide a change, so it is found itself.
    inFolder path@(StorePath folder) place texts
        | Map.null texts = [NoSuchText path place]
        | otherwise =
            [ NoSuchText (StorePath (folder <> "/" <> Text.pack name)) place
            | (name, bytes) <- Map.toList texts
            , Set.notMember bytes ours
            ]
    isText = isRight . decodeUtf8'
    -- By content: two of our files share a name.
    ours = Set.fromList [encodeUtf8 source.file | source <- Map.elems manifest.texts]

rowsOf :: Key -> SourceText Text -> Either Refusal [Row]
rowsOf key source = case source.kind of
    Table -> map entry . Map.toAscList <$> entries key source.file
    Markdown _ -> Right sections
    SkillFile _ -> Right sections
  where
    sections = map rowOf (split (canonicalSource source))
    entry (name, text) =
        rowOf Section {name = SectionName name, text = canonical sourceDir Nothing text}

-- | The texts of a table, by name.
entries :: Key -> Text -> Either Refusal (Map Text Text)
entries key file =
    first (NotATable key . Text.pack) (eitherDecodeStrict (encodeUtf8 file))

provides :: Install file -> Provides
provides install =
    Provides
        { contexts = Set.fromList [name | InContext name <- holds]
        , everyAgent = Set.fromList install.everyAgent
        , files = Set.fromList [key | OneText key <- holds]
        }
  where
    holds = map (.holds) install.files

notItsTexts :: Manifest Text -> Flavor -> Install Text -> [Finding]
notItsTexts manifest flavor install =
    [ NotItsTexts flavor installed.path installed.holds
    | installed <- install.files
    , not (isItsTexts manifest install installed)
    ]

{- | The roles' files whose frontmatter does not name the skills of the role's
context. Only Claude Code reads that list: it sends those skills itself.
-}
notItsSkills :: Manifest Text -> Flavor -> Install Text -> [Finding]
notItsSkills manifest flavor install = case install.client of
    OpenCode -> []
    Antigravity -> []
    ClaudeCode ->
        [ NotItsSkills flavor installed.path role skills
        | installed <- install.files
        , InContext name@(Role role) <- [installed.holds]
        , let skills = [skill | SkillFile skill <- map (.kind) (sourcesOf manifest name)]
        , not (preloadsExactly skills installed.file)
        ]

{- | A skill's file and a text installed alone are compared whole, frontmatter
included. A lead's or a role's file is our texts with one blank line between,
under a frontmatter the backend writes: see 'notItsSkills' for its skills. A skill
too long for Antigravity is in parts, which join to its body.
-}
isItsTexts :: Manifest Text -> Install Text -> Installed Text -> Bool
isItsTexts manifest install installed = case installed.holds of
    OneText key -> any isWhole (Map.lookup key manifest.texts)
    InContext name -> case name of
        Skill skill
            | isPart installed ->
                withoutFrontmatter (wholeTexts name)
                    == foldMap (canonicalIn (Just skill)) (partsOf name)
            | otherwise -> wholeTexts name == canonicalFile (Just skill)
        Lead _ -> isJoined name
        RoleAsRoot _ _ -> isJoined name
        Role _ -> isJoined name
  where
    isWhole source = canonicalFile (skillOf source.kind) == canonicalSource source
    canonicalFile skill = canonicalIn skill installed
    canonicalIn skill file = canonical install.configDir skill file.file
    -- In the order of their paths, as 'parse' reads them from a map.
    partsOf name = filter (\file -> file.holds == InContext name && isPart file) install.files
    isPart file = case install.client of
        ClaudeCode -> False
        OpenCode -> False
        Antigravity -> "/references/FULL-" `Text.isInfixOf` Text.pack file.path
    -- Each text ends its last line, so one more newline is a blank line.
    wholeTexts = Text.intercalate "\n" . map canonicalSource . sourcesOf manifest
    isJoined name =
        Text.intercalate
            "\n\n"
            (mapMaybe (fmap trimmed . inFile) (everywhere <> sourcesOf manifest name))
            == trimmed (withoutFrontmatter (canonicalFile Nothing))
    everywhere
        | isInEachFile install.client =
            mapMaybe (`Map.lookup` manifest.texts) install.everyAgent
        | otherwise = []
    inFile source = case source.kind of
        Markdown _ -> Just (canonicalSource source)
        Table -> Just (canonicalSource source)
        SkillFile _ -> case install.client of
            ClaudeCode -> Nothing
            OpenCode -> Just (withoutFrontmatter (canonicalSource source))
            Antigravity -> Just (withoutFrontmatter (canonicalSource source))
    trimmed = Text.dropAround (== '\n')

-- | 'parse' has seen that each is there.
sourcesOf :: Manifest file -> Name -> [SourceText file]
sourcesOf manifest name =
    mapMaybe (`Map.lookup` manifest.texts) $
        Map.findWithDefault [] name manifest.contexts

canonicalSource :: SourceText Text -> Text
canonicalSource source = canonical sourceDir (skillOf source.kind) source.file

data Finding
    = NotItsTexts Flavor FilePath Holds
    | -- | With the skills of the role's context, which its file must preload.
      NotItsSkills Flavor FilePath RoleId [SkillId]
    | -- | Its content is none of our texts, so no lock sees it change.
      NoSuchText StorePath Place
    | -- | With the system's words.
      Unreadable StorePath Place Text
    deriving stock (Eq, Show)

findingText :: Finding -> Text
findingText = \case
    NotItsTexts flavor path holds ->
        placeText (InInstalled flavor path) <> " is not " <> holdsText holds
    NotItsSkills flavor path role skills ->
        placeText (InInstalled flavor path)
            <> ": its `skills:` is not ["
            <> Text.intercalate ", " (map (.text) skills)
            <> "], the skills of "
            <> nameText (Role role)
    NoSuchText (StorePath path) place ->
        placeText place <> " names " <> path <> ", which is none of the texts"
    Unreadable (StorePath path) place why ->
        placeText place <> " names " <> path <> ", which cannot be read: " <> why
  where
    holdsText = \case
        InContext name -> "the texts of " <> nameText name
        OneText (Key key) -> key

placeText :: Place -> Text
placeText = \case
    InSource (Key key) -> key
    InInstalled flavor path -> flavorText flavor <> ": " <> Text.pack path

-- | Why a manifest is refused.
data Refusal
    = -- | With the JSON reader's words.
      NotAManifest Text
    | NotATable Key Text
    | EveryAgentNotInstalled Flavor Key
    | -- | A skill is typed in a lead's session, so its flavor installs one lead.
      SkillNeedsOneLead Flavor SkillId
    | -- | A role run as the root session holds the role's texts too.
      RootWithoutRole Mode RoleId
    | -- | The context of a skill holds the @SKILL.md@ of another.
      HoldsOtherSkill SkillId Key
    | LockRefused Lock.Refusal
    deriving stock (Eq, Show)

refusalText :: Refusal -> Text
refusalText = \case
    NotAManifest why -> "not a manifest: " <> why
    NotATable (Key key) why -> key <> " is no table of texts: " <> why
    EveryAgentNotInstalled flavor (Key key) ->
        flavorText flavor
            <> " gives every agent "
            <> key
            <> ", but installs no file of it"
    SkillNeedsOneLead flavor skill ->
        flavorText flavor
            <> " installs "
            <> nameText (Skill skill)
            <> ", but not exactly one of lead/plain and lead/headless"
    RootWithoutRole mode role ->
        nameText (RoleAsRoot mode role)
            <> " has a context, but "
            <> nameText (Role role)
            <> " has none"
    HoldsOtherSkill skill (Key key) ->
        nameText (Skill skill) <> " holds " <> key <> ", the file of another skill"
    LockRefused refusal -> Lock.refusalText refusal
