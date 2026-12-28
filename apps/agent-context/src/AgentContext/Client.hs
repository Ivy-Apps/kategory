{- | What each client does to our texts on their way into a request, and what
varies in the lines it writes itself. Seen in captured requests of Claude Code
2.1.357 and OpenCode.
-}
module AgentContext.Client (
    Client (..),
    Source (..),
    expand,
    withoutFrontmatter,
    skillDirIn,
    Listed (..),
    listing,
    description,
    DescriptionRefusal (..),
    isManualOnly,
    ToolName (..),
    listTool,
    Start (..),
    grantedTools,
    ownTools,
    preloadsExactly,
    clientMasks,
) where

import AgentContext.Lock (RoleId (..), SkillId (..))
import Control.Applicative (asum)
import Control.Monad (guard)
import Data.Aeson (FromJSON, Value (..), decodeStrictText)
import Data.Char (isHexDigit, isLower, isSpace, isUpper)
import Data.Char qualified as Char
import Data.List (find, tails)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text

data Client = ClaudeCode | OpenCode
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
        ClaudeCode ->
            NonEmpty.nub $ Text.strip . withArguments <$> noArguments :| briefs
          where
            -- The dir first: a brief is no place to fill it in.
            withArguments brief = Text.replace "$ARGUMENTS" brief withDir
            withDir = maybe body (\path -> Text.replace "${CLAUDE_SKILL_DIR}" path body) dir
  where
    body = withoutFrontmatter text
    noArguments = ""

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
    -- It escapes no @&@.
    (ClaudeCode, ListedSkill skill) ->
        item skill.text . Text.replace "<" "&lt;" . Text.replace ">" "&gt;" $ about
    (OpenCode, ListedSkill _) -> "<description>" <> about <> "</description>"
  where
    item name shown = "- " <> name <> ": " <> shown

-- | The tool a list is for. A client sends the list to who has the tool.
listTool :: Client -> Listed -> ToolName
listTool client listed = ToolName $ case (client, listed) of
    (ClaudeCode, ListedRole _ _) -> "Agent"
    (ClaudeCode, ListedSkill _) -> "Skill"
    (OpenCode, ListedRole _ _) -> "subagent"
    (OpenCode, ListedSkill _) -> "skill"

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
writes is read: @tools:@ on Claude Code, @permission:@ on OpenCode.

OpenCode gives a GPT model @patch@ instead of @edit@ and @write@. The captures
run on no such model.
-}
grantedTools :: Client -> Text -> Maybe [ToolName]
grantedTools client file = case client of
    ClaudeCode -> map ToolName . Text.splitOn ", " <$> valueOf "tools: "
    OpenCode -> foldMap toolsOf . allowed <$> (decodeStrictText =<< valueOf "permission: ")
  where
    valueOf key =
        case mapMaybe (Text.stripPrefix key) (frontmatterLines file) of
            [value] | not (Text.null value) -> Just value
            _ -> Nothing
    allowed :: Map Text Value -> [Text]
    allowed = Map.keys . Map.filter (/= String "deny") . (`Map.withoutKeys` noTools)
    noTools = Set.fromList ["*", "external_directory"]
    toolsOf = \case
        "edit" -> [ToolName "edit", ToolName "write"]
        tool -> [ToolName tool]

-- | The tools a client gives a role on top of those its file grants.
ownTools :: Client -> Start -> [ToolName]
ownTools client start = case (client, start) of
    (ClaudeCode, Spawned) -> [ToolName "SubagentHandback"]
    (ClaudeCode, AsRoot) -> [ToolName "DeferredToolPlaceholder"]
    (OpenCode, Spawned) -> []
    (OpenCode, AsRoot) -> []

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
  where
    reminderId = named "<id>" (isHex 16)
    anyDir = named "<dir>" (not . Text.null)
    isWord value = not (Text.null value || Text.any isSpace value)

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
