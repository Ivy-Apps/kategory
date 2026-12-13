{- | The marker language of the standard: what in a repository's git tree
shows that it has an item of the standard or uses a stack. A marker is plain
data over two kinds of predicate, so 'linesRead' can walk it and the shell
reads only the files some 'Line' marker looks into.
-}
module Upgrader.Detect.Marker (
    -- * The tree
    RepoPath,
    repoPath,
    toFilePath,
    Tree,
    treeFrom,

    -- * Markers
    Marker (..),
    Glob,
    LineMatch,
    holds,
    linesRead,

    -- * Globs
    file,
    namedIn,
    inDirNamed,
    directlyIn,
    under,

    -- * Line matches
    exactly,
    recipe,
    command,
) where

import Data.ByteString (ByteString)
import Data.Char (isAlphaNum, toLower)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import System.FilePath.Posix (
    isAbsolute,
    splitDirectories,
    takeDirectory,
    takeExtension,
    takeFileName,
 )

{- | A path as @git ls-files@ names it: relative to the repository's root,
@/@-separated, never empty.
-}
newtype RepoPath = RepoPath FilePath
    deriving stock (Eq, Ord, Show)

{- | Nothing for what no git path is: the empty record after @-z@'s last NUL,
or an absolute path.
-}
repoPath :: FilePath -> Maybe RepoPath
repoPath = \case
    "" -> Nothing
    path
        | isAbsolute path -> Nothing
        | otherwise -> Just (RepoPath path)

toFilePath :: RepoPath -> FilePath
toFilePath (RepoPath path) = path

{- | Every tracked path, each with its content when the shell read it. Paths
form a set, so neither their order nor a repeat can change a report.
-}
newtype Tree = Tree (Map RepoPath Content)

-- | Unread: no 'Line' marker looks into the file, or it could not be read.
data Content = Unread | Loaded Text

{- | The tree of these paths, with the bytes read for some of them, decoded
as UTF-8 with each invalid byte replaced. Bytes for a path not listed are
dropped: the tree is the paths git tracks.
-}
treeFrom :: [RepoPath] -> [(RepoPath, ByteString)] -> Tree
treeFrom paths contents =
    Tree (Map.fromList [(path, contentOf path) | path <- paths])
  where
    loaded = Map.fromList contents
    contentOf path = maybe Unread (Loaded . decodeUtf8Lenient) (Map.lookup path loaded)

{- | A path holds a 'Path' marker when its glob matches; a file holds a
'Line' marker when its glob matches and one of its lines that is not a
comment does.
-}
data Marker
    = Path Glob
    | Line Glob LineMatch
    | AllOf [Marker]
    | AnyOf [Marker]

type Glob = RepoPath -> Bool

type LineMatch = Text -> Bool

holds :: Tree -> Marker -> Bool
holds tree@(Tree files) = \case
    Path glob -> any glob (Map.keys files)
    Line glob match ->
        or
            [ any match (codeLines text)
            | (path, Loaded text) <- Map.toList files
            , glob path
            ]
    AllOf markers -> all (holds tree) markers
    AnyOf markers -> any (holds tree) markers

{- | A line that is a comment in the shell, YAML, TOML, Nix, Haskell or a
C-like language never counts: a comment that mentions @just check@ runs
nothing. The cost is a YAML block line that starts with @--@ or @#@.
-}
codeLines :: Text -> [Text]
codeLines = filter (not . comment) . Text.lines
  where
    comment line = any (`Text.isPrefixOf` Text.stripStart line) ["#", "//", "--"]

-- | The globs of the files whose content some marker reads.
linesRead :: [Marker] -> [Glob]
linesRead = concatMap $ \case
    Path _ -> []
    Line glob _ -> [glob]
    AllOf markers -> linesRead markers
    AnyOf markers -> linesRead markers

-- | The file at exactly this path from the root.
file :: FilePath -> Glob
file wanted (RepoPath path) = path == wanted

{- | A file directly in one of the directories (@""@ is the root) whose name
is one of the names in any case.
-}
namedIn :: [FilePath] -> [FilePath] -> Glob
namedIn dirs names (RepoPath path) =
    directory path `elem` dirs && folded (takeFileName path) `elem` map folded names

{- | Any file directly in a directory of this name, in any case, which is
itself directly in one of the directories (@""@ is the root).
-}
inDirNamed :: [FilePath] -> FilePath -> Glob
inDirNamed dirs name (RepoPath path) =
    namedIn dirs [name] (RepoPath (takeDirectory path))

-- | A file directly in the directory with one of the extensions (@.yml@).
directlyIn :: FilePath -> [String] -> Glob
directlyIn dir extensions (RepoPath path) =
    directory path == dir && takeExtension path `elem` extensions

-- | A file at any depth below the directory with the extension (@.md@).
under :: FilePath -> String -> Glob
under dir extension (RepoPath path) =
    splitDirectories dir `isPrefixOf` splitDirectories (takeDirectory path)
        && takeExtension path == extension

-- | The directory a path is directly in, @""@ for the root.
directory :: FilePath -> FilePath
directory path = case takeDirectory path of
    "." -> ""
    dir -> dir

folded :: String -> String
folded = map toLower

-- | The line is this text, but for the white space around it.
exactly :: Text -> LineMatch
exactly wanted line = Text.strip line == wanted

{- | The header of the just recipe of this name: in column one, an optional
@\@@, the name, then parameters up to a @:@ that is not @:=@ (just's
GRAMMAR.md). @check := x@ is an assignment, @checkout:@ another recipe.
-}
recipe :: Text -> LineMatch
recipe name line = case Text.stripPrefix name (unquiet line) of
    Just rest -> separated rest && header rest
    Nothing -> False
  where
    unquiet text = fromMaybe text (Text.stripPrefix "@" text)
    separated = maybe False ((`elem` [':', ' ', '\t']) . fst) . Text.uncons
    header rest =
        let colon = snd (Text.breakOn ":" rest)
         in not (Text.null colon) && not (":=" `Text.isPrefixOf` colon)

{- | The words appear as a command of their own: no name character just
before or after them, so @just check-docs@ is another command.
-}
command :: Text -> LineMatch
command phrase line = any bounded (Text.breakOnAll phrase line)
  where
    bounded (before, match) =
        not (endsInName before)
            && not (startsWithName (Text.drop (Text.length phrase) match))
    endsInName = maybe False (nameChar . snd) . Text.unsnoc
    startsWithName = maybe False (nameChar . fst) . Text.uncons
    nameChar c = isAlphaNum c || c == '-' || c == '_'
