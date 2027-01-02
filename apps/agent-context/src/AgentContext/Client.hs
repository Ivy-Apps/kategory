{- | What each client does to our texts on their way into a request, and what
varies in the lines it writes itself. Seen in captured requests of Claude Code
2.1.357, OpenCode and Antigravity's `agy`.
-}
module AgentContext.Client (
    Client (..),
    Source (..),
    expand,
    asBuilt,
    fileRead,
    withoutFrontmatter,
    skillDirIn,
    Listed (..),
    listing,
    description,
    DescriptionRefusal (..),
    isManualOnly,
    ToolName (..),
    isListedFor,
    Start (..),
    grantedTools,
    ownTools,
    preloadsExactly,
    clientMasks,
) where

import AgentContext.Lock (RoleId (..), SkillId (..))
import AgentContext.Section (Section (..))
import AgentContext.Section qualified as Section
import Control.Applicative (asum)
import Control.Monad (guard, zipWithM)
import Data.Aeson (FromJSON, Value (..), decodeStrictText)
import Data.Bifunctor (first)
import Data.Char (isHexDigit, isLower, isSpace, isUpper)
import Data.Char qualified as Char
import Data.List (find, tails, uncons)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text

data Client = ClaudeCode | OpenCode | Antigravity
    deriving stock (Bounded, Enum, Eq, Show)

-- | What a text is, with what a client may fill into it.
data Source
    = -- | A skill's @SKILL.md@.
      SkillFile
        { dir :: Maybe Text
        -- ^ Where the request says the skill is, when it does.
        , briefs :: [Text]
        -- ^ The arguments it may have been called with.
        }
    | OtherText
    deriving stock (Eq, Show)

{- | The forms our raw text may arrive in, trimmed at both ends, with no
repeats, a skill without its frontmatter. The newlines around a text are the
client's.

Claude Code also fills @$0@ and @$1@ in a skill. That is left out on purpose:
none of our skills wants it, so one it happens to must not pass.
-}
expand :: Client -> Source -> Text -> NonEmpty Text
expand client source text = case source of
    OtherText -> NonEmpty.singleton (Text.strip text)
    SkillFile {dir, briefs} -> case client of
        OpenCode -> NonEmpty.singleton (Text.strip body)
        Antigravity -> NonEmpty.singleton (Text.strip body)
        ClaudeCode ->
            NonEmpty.nub $ Text.strip . withArguments <$> noArguments :| briefs
          where
            -- The dir first: a brief is no place to fill it in.
            withArguments brief = Text.replace "$ARGUMENTS" brief withDir
            withDir = maybe body (\path -> Text.replace "${CLAUDE_SKILL_DIR}" path body) dir
  where
    body = withoutFrontmatter text
    noArguments = ""

{- | A raw system text with the sections of the agent's file as the file has them.

agy sends each level 1 section as @\<Title\>@, its text and @\</Title\>@, and what
stands before the first one under the title @System Prompt@. Only a section that
arrived exactly as built is undone, each copy of it: a cut one stays as it is, so
it counts as lost. agy drops a section with no text, so its heading is lost too.
-}
asBuilt :: Client -> Text -> Text -> Text
asBuilt client file system = case client of
    ClaudeCode -> system
    OpenCode -> system
    Antigravity -> foldl' undo system (sectionsOf file)
  where
    undo text (sent, built) = Text.replace sent built text
    sectionsOf =
        mapMaybe (tagged . Section.join . NonEmpty.toList)
            . NonEmpty.groupBy (\_ section -> not (startsTitle section.text))
            . Section.split
            . withoutFrontmatter

-- | A level 1 section as agy sends it, and as it is. None for one with no text.
tagged :: Text -> Maybe (Text, Text)
tagged section = (sent, section) <$ guard (not (Text.null body))
  where
    -- From the line: 'Section.SectionName' has no closing @#@, and agy keeps it.
    (title, text) = case Text.stripPrefix titleMark section of
        Just rest -> first Text.stripEnd (Text.breakOn "\n" rest)
        Nothing -> ("System Prompt", section)
    body =
        Text.stripEnd . Text.intercalate "\n" . dropWhile isBlank . Text.splitOn "\n" $
            text
    sent = "<" <> title <> ">\n" <> body <> "\n</" <> title <> ">\n"
    isBlank = Text.null . Text.strip

startsTitle :: Text -> Bool
startsTitle = Text.isPrefixOf titleMark

titleMark :: Text
titleMark = "# "

{- | The file a message holds as the result of agy's @read_file@: a line that says
which lines follow, then each with its number. None for a file read in part.
-}
fileRead :: Client -> Text -> Maybe Text
fileRead client message = case client of
    ClaudeCode -> Nothing
    OpenCode -> Nothing
    Antigravity -> do
        (header, numbered) <- uncons (Text.splitOn "\n" message)
        let size = Text.show (length numbered)
        guard (header == "Showing lines 1-" <> size <> " of " <> size)
        Text.unlines <$> zipWithM unnumbered [1 :: Int ..] numbered
  where
    unnumbered number = Text.stripPrefix (Text.show number <> ": ")

-- | Where the blocks of a raw request say a skill is.
skillDirIn :: SkillId -> [Text] -> Maybe Text
skillDirIn skill blocks =
    find ((== skill.text) . snd . Text.breakOnEnd "/") $
        foldMap (mapMaybe (Text.stripPrefix skillDirLine) . Text.lines) blocks

skillDirLine :: Text
skillDirLine = "Base directory for this skill: "

-- | A tool, as its client names it.
newtype ToolName = ToolName {text :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (FromJSON)

-- | A name in one of a client's lists.
data Listed
    = -- | With the tools its file grants.
      ListedRole RoleId [ToolName]
    | ListedSkill SkillId
    deriving stock (Eq, Show)

-- | A description as the client's list writes it.
listing :: Client -> Listed -> Text -> Text
listing client listed about = case (client, listed) of
    (ClaudeCode, ListedRole role tools) ->
        item role.text about
            <> " (Tools: "
            <> Text.intercalate ", " (map (.text) tools)
            <> ")"
    (OpenCode, ListedRole role _) -> item role.text about
    (Antigravity, ListedRole role _) -> item role.text about
    -- It escapes no @&@.
    (ClaudeCode, ListedSkill skill) ->
        item skill.text . Text.replace "<" "&lt;" . Text.replace ">" "&gt;" $ about
    (OpenCode, ListedSkill _) -> "<description>" <> about <> "</description>"
    -- With its path as 'AgentContext.Canonical.canonical' spells it.
    (Antigravity, ListedSkill skill) ->
        item (skill.text <> " (~/.claude/skills/" <> skill.text <> "/SKILL.md)") $
            Text.replace ">" "&gt;" about
  where
    item name shown = "- " <> name <> ": " <> shown

{- | Whether an agent gets the line of a list, from its file and the tools it was
sent. Nothing when its file does not say.

Claude Code and OpenCode send a list to who has its tool. agy lists the roles the
agent's file names, and every skill if the file names a plugin.
-}
isListedFor :: Client -> Text -> [ToolName] -> Listed -> Maybe Bool
isListedFor client file tools listed = case (client, listed) of
    (ClaudeCode, ListedRole _ _) -> has "Agent"
    (ClaudeCode, ListedSkill _) -> has "Skill"
    (OpenCode, ListedRole _ _) -> has "subagent"
    (OpenCode, ListedSkill _) -> has "skill"
    (Antigravity, ListedRole role _) -> elem ("./" <> role.text <> ".md") <$> listIn "agents: " file
    (Antigravity, ListedSkill _) -> not . null <$> listIn "plugins: " file
  where
    has tool = Just (ToolName tool `elem` tools)

-- | Why a skill's description is refused.
data DescriptionRefusal = NoDescription | NotOnePlainLine
    deriving stock (Eq, Show)

{- | The description in a @SKILL.md@. Only one plain line of YAML is read: any
other form needs a YAML parser to know what the client shows.
-}
description :: Text -> Either DescriptionRefusal Text
description text = case found of
    [] -> Left NoDescription
    [(value, next)] | isPlain value && not (goesOn next) -> Right value
    _ -> Left NotOnePlainLine
  where
    found =
        [ (Text.strip value, next)
        | line : next <- frontmatterTails text
        , Just value <- [Text.stripPrefix "description:" line]
        ]
    goesOn = any (Text.any isSpace . Text.take 1) . find (not . Text.null . Text.strip)

-- | Whether only a person can start the skill, so no client lists it.
isManualOnly :: Text -> Bool
isManualOnly = elem "disable-model-invocation: true" . frontmatterLines

-- | How a role's session starts.
data Start = Spawned | AsRoot
    deriving stock (Eq, Show)

{- | The tools a role's installed file grants. Only the one line our backend
writes is read: @tools:@ on Claude Code, @permission:@ on
OpenCode, a JSON list in @tools:@ on Antigravity.

OpenCode gives a GPT model @patch@ instead of @edit@ and @write@. The captures
run on no such model.
-}
grantedTools :: Client -> Text -> Maybe [ToolName]
grantedTools client file = case client of
    ClaudeCode -> map ToolName . Text.splitOn ", " <$> valueOf "tools: "
    OpenCode -> foldMap toolsOf . allowed <$> (decodeStrictText =<< valueOf "permission: ")
    Antigravity -> map ToolName <$> listIn "tools: " file
  where
    valueOf = (`fieldIn` file)
    allowed :: Map Text Value -> [Text]
    allowed = Map.keys . Map.filter (/= String "deny") . (`Map.withoutKeys` noTools)
    noTools = Set.fromList ["*", "external_directory"]
    toolsOf = \case
        "edit" -> [ToolName "edit", ToolName "write"]
        tool -> [ToolName tool]

-- | A JSON list in the frontmatter, by its key with the @: @ after it.
listIn :: Text -> Text -> Maybe [Text]
listIn key file = decodeStrictText =<< fieldIn key file

-- | The value on the one line of the frontmatter that starts so.
fieldIn :: Text -> Text -> Maybe Text
fieldIn key file =
    case mapMaybe (Text.stripPrefix key) (frontmatterLines file) of
        [value] | not (Text.null value) -> Just value
        _ -> Nothing

-- | The tools a client gives an agent, whether its file grants them or not.
ownTools :: Client -> Start -> [ToolName]
ownTools client start = case (client, start) of
    (ClaudeCode, Spawned) -> [ToolName "SubagentHandback"]
    (ClaudeCode, AsRoot) -> [ToolName "DeferredToolPlaceholder"]
    (OpenCode, Spawned) -> []
    (OpenCode, AsRoot) -> []
    (Antigravity, Spawned) -> messaging
    (Antigravity, AsRoot) -> messaging
  where
    messaging = map ToolName ["send_message", "manage_task"]

-- | Whether YAML reads the line's value as it is written.
isPlain :: Text -> Bool
isPlain value =
    not
        (Text.null value || startsOther || holdsOther || ":" `Text.isSuffixOf` value)
  where
    startsOther = Text.any (`Text.elem` "-?:,[]{}#&*!|>'\"%@`") (Text.take 1 value)
    holdsOther = any (`Text.isInfixOf` value) [": ", " #"]

{- | Whether a role's file has Claude Code preload these skills, in this order.
Only the lines our backend writes are read, and no @skills:@ for no skill: any
other form of the list is no match, as it needs a YAML parser.
-}
preloadsExactly :: [SkillId] -> Text -> Bool
preloadsExactly skills text = found == expected
  where
    expected = ["skills:" | not (null skills)] <> map (("  - " <>) . (.text)) skills
    found =
        [ line
        | key : next <- frontmatterTails text
        , isSkills key
        , line <- key : takeWhile (not . startsKey) next
        ]
    -- However YAML lets the key be spelled.
    isSkills = (== "skills") . Text.dropAround (`Text.elem` " \"'") . fst . Text.breakOn ":"
    startsKey = Text.any Char.isAlpha . Text.take 1

-- | Each line of the frontmatter with the lines after it.
frontmatterTails :: Text -> [[Text]]
frontmatterTails = tails . frontmatterLines

-- | None for a text with no frontmatter.
frontmatterLines :: Text -> [Text]
frontmatterLines = foldMap fst . frontmatter

withoutFrontmatter :: Text -> Text
withoutFrontmatter text = maybe text snd (frontmatter text)

-- | The lines between the @---@ at the top, and the text after them.
frontmatter :: Text -> Maybe ([Text], Text)
frontmatter text = case Text.splitOn "\n" text of
    "---" : rest
        | (front, "---" : body) <- break (== "---") rest ->
            Just (front, Text.intercalate "\n" body)
    _ -> Nothing

{- | Masks what differs between two captures of the same setup, in the client's
own lines: raw ones and 'AgentContext.Canonical.canonical' ones. Never for a
text of ours, where a changed date is a change. Twice equals once.
-}
clientMasks :: Client -> Text -> Text
clientMasks client = Text.intercalate "\n" . map maskLine . Text.splitOn "\n"
  where
    maskLine line = fromMaybe line (asum (map (`masked` line) (masks client)))

{- | A line that varies: how it starts, its value with the varying part masked
if it is such a value, and how it ends.
-}
data Mask = Mask Text (Text -> Maybe Text) Text

masked :: Mask -> Text -> Maybe Text
masked (Mask prefix value suffix) line = do
    inner <- Text.stripSuffix suffix =<< Text.stripPrefix prefix line
    shown <- value inner
    pure (prefix <> shown <> suffix)

masks :: Client -> [Mask]
masks = \case
    ClaudeCode ->
        [ Mask "x-anthropic-billing-header: cc_version=" buildOfVersion ""
        , Mask "<system-reminder id=\"" reminderId "\">"
        , Mask "</system-reminder id=\"" reminderId "\">"
        , Mask " - Primary working directory: " anyDir ""
        , Mask " - OS Version: Linux " (named "<release>" isWord) ""
        , Mask "Today's date is " (named "<date>" (shaped "0000-00-00")) "."
        , Mask
            "Contents of "
            inConfigDir
            "/CLAUDE.md (user's private global instructions for all projects):"
        , Mask skillDirLine inConfigDir ""
        ]
    OpenCode ->
        [ Mask "Today's date: " (named "<date>" (shaped "Aaa Aaa 00 0000")) ""
        , Mask "  Working directory: " anyDir ""
        , Mask "  Workspace root folder: " anyDir ""
        , Mask
            "Prefer "
            (named "<tmp>" ("/" `Text.isPrefixOf`))
            "/opencode over generic system temporary directories such as /tmp;\
            \ it is pre-created and approved for external access."
        , -- In the description of @websearch@.
          Mask
            "The current year is "
            (named "<year>" (shaped "0000"))
            ". Use this year when searching for recent information or current events."
        ]
    Antigravity ->
        [ Mask "The USER's OS version is " (named "<os>" isWord) "."
        , Mask "- " projectDir ""
        , Mask "Command Working Directory: " projectDir ""
        , Mask "App Data Directory: " inHome ""
        , Mask "Conversation ID: " (named "<id>" isUuid) ""
        , Mask "Artifact Directory Path: " brainDir ""
        , Mask "The current local time is: " (named "<time>" isTime) "."
        , Mask
            "[Message] timestamp="
            (upTo " sender=" (named "<time>" isTime) (upTo " " (named "<id>" isUuid) Just))
            ""
        , Mask
            "You are running as a subagent, invoked by a caller agent (name: \"parent\", id: \""
            (upTo "\"" (named "<id>" isUuid) Just)
            ""
        , -- In the description of @run_command@.
          Mask
            "Execute a command in the workspace. Operating System: "
            (upTo ". Shell: " (named "<os>" isWord) (upTo ". " (named "<shell>" isWord) Just))
            ""
        ]
  where
    reminderId = named "<id>" (isHex 16)
    anyDir = named "<dir>" (not . Text.null)
    isWord value = not (Text.null value || Text.any isSpace value)

-- | The project folder a capture runs in.
projectDir :: Text -> Maybe Text
projectDir = named "<dir>/home/project" $ \path ->
    "/" `Text.isPrefixOf` path && "/home/project" `Text.isSuffixOf` path

-- | A folder in a capture's home. What follows the home stays.
inHome :: Text -> Maybe Text
inHome path =
    "<dir>" <> inDir <$ guard ("/" `Text.isPrefixOf` dir && not (Text.null inDir))
  where
    (dir, inDir) = Text.breakOn "/home/." path

-- | A conversation's own folder in a capture's home.
brainDir :: Text -> Maybe Text
brainDir path = do
    let (dir, conversation) = Text.breakOnEnd "/" path
    guard ("/brain/" `Text.isSuffixOf` dir)
    (<>) <$> inHome dir <*> named "<id>" isUuid conversation

{- | Masks the value before a mark, and what follows the mark. The mark must be
there.
-}
upTo ::
    Text -> (Text -> Maybe Text) -> (Text -> Maybe Text) -> Text -> Maybe Text
upTo end value after text = do
    let (before, found) = Text.breakOn end text
    rest <- Text.stripPrefix end found
    shown <- value before
    ((shown <> end) <>) <$> after rest

-- | RFC 3339 in UTC, the time zone of a capture.
isTime :: Text -> Bool
isTime = shaped "0000-00-00A00:00:00A"

-- | RFC 9562, section 4.
isUuid :: Text -> Bool
isUuid text =
    map Text.length groups == [8, 4, 4, 4, 12] && all (Text.all isHexDigit) groups
  where
    groups = Text.splitOn "-" text

-- | The placeholder, for a value that passes the test.
named :: Text -> (Text -> Bool) -> Text -> Maybe Text
named placeholder test value = placeholder <$ guard (test value)

{- | @2.1.357.\<build\>; ...@. The version stays, as a new one is a change, also
where no build follows it.
-}
buildOfVersion :: Text -> Maybe Text
buildOfVersion value = case Text.splitOn "." version of
    [major, minor, patch, build]
        | isHex 3 build ->
            Just (Text.intercalate "." [major, minor, patch, "<build>"] <> rest)
    _ -> Nothing
  where
    (version, rest) = Text.breakOn ";" value

{- | A config dir, or a skill in it. The config dir keeps its own name, as another
one is a change.
-}
inConfigDir :: Text -> Maybe Text
inConfigDir path = "<dir>/" <> name <> inDir <$ guard (not (Text.null home || Text.null name))
  where
    (dir, inDir) = Text.breakOn "/skills/" path
    (home, name) = Text.breakOnEnd "/" dir

isHex :: Int -> Text -> Bool
isHex size text = Text.length text == size && Text.all isHexDigit text

-- | Whether a value has the shape: @0@ is a digit, @A@ and @a@ are letters.
shaped :: Text -> Text -> Bool
shaped shape = (== shape) . Text.map kind
  where
    kind c
        | Char.isDigit c = '0'
        | isUpper c = 'A'
        | isLower c = 'a'
        | otherwise = c
