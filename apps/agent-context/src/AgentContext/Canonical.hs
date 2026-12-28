{- | One spelling for a text, wherever it is installed. Our text and its
installed copy then differ only where someone changed one of them.
-}
module AgentContext.Canonical (
    ConfigDir,
    configDir,
    sourceDir,
    canonical,
    StorePath (..),
    storePaths,
) where

import AgentContext.Lock (SkillId (..))
import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Foldable (toList)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text

-- | Where a flavor's config is installed.
data ConfigDir
    = -- | The path after @~/@.
      UnderHome Text
    | Absolute Text
    deriving stock (Eq, Show)

{- | Reads @~/dir@ or @/dir@, with no slash at the end. A folder inside
@~/.claude@ is refused: undoing its rewrite could make a new match, so
'canonical' twice would not equal once.
-}
configDir :: Text -> Maybe ConfigDir
configDir path = underHome <|> absolute
  where
    underHome = do
        dir <- Text.stripPrefix "~/" path
        guard (named dir && not (".claude/" `Text.isPrefixOf` dir))
        pure (UnderHome dir)
    absolute = Absolute path <$ guard ("/" `Text.isPrefixOf` path && named path)
    named dir = not (Text.null dir || "/" `Text.isSuffixOf` dir)

-- | The config dir our own texts name.
sourceDir :: ConfigDir
sourceDir = UnderHome ".claude"

{- | Undoes what an install rewrites in a text (@relocate.sh@ in @backends/@),
and masks the hash of each store path. Twice equals once.

The skill is the one whose file this is. A role's file can
hold several, so it has none, and @${CLAUDE_SKILL_DIR}@ stays.

Two edits do not show: @$HOME/.claude/@ for @~/.claude/@, which one install
merges, and the skill dir variable for its value.
-}
canonical :: ConfigDir -> Maybe SkillId -> Text -> Text
canonical dir skill = maskHashes . undoRewrites
  where
    -- Before the hashes: a config dir in the store holds one.
    undoRewrites text = foldl' undo text (rewrites dir <> toList skillDir)
    undo text (installed, source) = Text.replace installed source text
    skillDir = ("${CLAUDE_SKILL_DIR}",) . ("~/.claude/skills/" <>) . (.text) <$> skill

-- | Each installed spelling of the config dir, and the one it becomes.
rewrites :: ConfigDir -> [(Text, Text)]
rewrites dir = moved <> [("$HOME/.claude/", "~/.claude/")]
  where
    moved = case dir of
        UnderHome name ->
            [ ("Path.home() / \"" <> name <> "\"", pythonDir)
            , ("~/" <> name <> "/", "~/.claude/")
            , ("$HOME/" <> name <> "/", "~/.claude/")
            ]
        Absolute path ->
            [ ("Path(\"" <> path <> "\")", pythonDir)
            , (path <> "/", "~/.claude/")
            ]
    pythonDir = "Path.home() / \".claude\""

{- | A placeholder, not a deletion: in @\<hash\>-\<hash\>-name@ a deleted hash
would bring up the next one.
-}
maskHashes :: Text -> Text
maskHashes text = before <> foldMap mask (drop 1 (Text.splitOn storeDir found))
  where
    (before, found) = Text.breakOn storeDir text
    mask path = storeDir <> maybe path ("<hash>-" <>) (afterHash path)

-- | @/nix/store/\<hash\>-name@, and the path below it, if any.
newtype StorePath = StorePath Text
    deriving stock (Eq, Ord, Show)

{- | The store paths a raw text names, in order, repeats kept, but none in the
config dir. 'canonical' hides a change of their hash, so the caller must look
at what they hold.
-}
storePaths :: ConfigDir -> Text -> [StorePath]
storePaths dir text =
    [ StorePath path
    | (_, found) <- Text.breakOnAll storeDir text
    , isJust (afterHash =<< Text.stripPrefix storeDir found)
    , let path = pathAtStart found
    , not (isInside dir path)
    ]
  where
    -- A dot or question mark at the end is the sentence's.
    pathAtStart = Text.dropWhileEnd (`elem` ['.', '?']) . Text.takeWhile inPath
    inPath c = c `Text.elem` pathChars

isInside :: ConfigDir -> Text -> Bool
isInside dir path = case dir of
    UnderHome _ -> False
    Absolute root -> path == root || (root <> "/") `Text.isPrefixOf` path

storeDir :: Text
storeDir = "/nix/store/"

-- | What follows a store path's hash and its dash.
afterHash :: Text -> Maybe Text
afterHash path = do
    let (hash, rest) = Text.splitAt 32 path
    guard (Text.all (`Text.elem` base32) hash)
    Text.stripPrefix "-" rest

-- | Nix's own alphabet: no @e@, @o@, @t@ or @u@.
base32 :: Text
base32 = "0123456789abcdfghijklmnpqrsvwxyz"

-- | What a Nix store name may hold, and the slash.
pathChars :: Text
pathChars = Text.pack (['0' .. '9'] <> ['a' .. 'z'] <> ['A' .. 'Z']) <> "+-._?=/"
