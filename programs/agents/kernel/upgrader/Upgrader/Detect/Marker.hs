{- | The marker language of the standard: what in a repository's git tree
shows that it has an item of the standard or uses a stack. A marker is plain
data over three kinds of predicate, on a path, on a file's lines and on a set
of files, so 'linesRead' can walk it and the shell reads only the files some
'Line' or 'Files' marker looks into.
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
    named,
    nameWith,
    extension,
    within,
    both,
    oneOf,

    -- * Line matches
    exactly,
    recipe,
    command,
    contains,
    key,
    assigns,
    starts,
) where

import Data.ByteString (ByteString)
import Data.Char (isAlphaNum, toLower)
import Data.List (isPrefixOf, isSuffixOf, tails)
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

-- | Unread: no 'Line' or 'Files' marker looks into the file, or it could not be read.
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
comment does; the tree holds a 'Files' marker when the files its glob
matches, each with its whole text, hold the predicate.
-}
data Marker
    = Path Glob
    | Line Glob LineMatch
    | Files Glob ([(RepoPath, Text)] -> Bool)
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
    Files glob check ->
        check [(path, text) | (path, Loaded text) <- Map.toList files, glob path]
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
    Files glob _ -> [glob]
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
under dir wanted (RepoPath path) =
    splitDirectories dir `isPrefixOf` splitDirectories (takeDirectory path)
        && takeExtension path == wanted

-- | A file at any depth with exactly one of these names.
named :: [FilePath] -> Glob
named names (RepoPath path) = takeFileName path `elem` names

{- | A file at any depth whose name starts with the first text and ends with
the second: @nameWith "test_" ".py"@, @nameWith ".eslintrc" ""@.
-}
nameWith :: String -> String -> Glob
nameWith prefix suffix (RepoPath path) =
    prefix `isPrefixOf` name
        && suffix `isSuffixOf` name
        && length name >= length prefix + length suffix
  where
    name = takeFileName path

-- | A file at any depth with one of the extensions (@.md@).
extension :: [String] -> Glob
extension extensions (RepoPath path) = takeExtension path `elem` extensions

{- | A file at any depth below a run of directories, one after the other,
that the tests match in order: @within [(== "src"), const True, (==
"screenshots")]@ is any @src/<variant>/screenshots/@.
-}
within :: [FilePath -> Bool] -> Glob
within tests (RepoPath path) = any run (tails (splitDirectories (takeDirectory path)))
  where
    run dirs = length dirs >= length tests && and (zipWith ($) tests dirs)

-- | A file both globs match.
both :: Glob -> Glob -> Glob
both first second path = first path && second path

-- | A file one of the globs matches.
oneOf :: [Glob] -> Glob
oneOf globs path = any ($ path) globs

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

-- | The text appears anywhere in the line.
contains :: Text -> LineMatch
contains = Text.isInfixOf

{- | The name is a JSON object key: quoted, then a @:@. A package's name in
its @description@ or a dependency's version is not one.
-}
key :: Text -> LineMatch
key name line = any keyed (Text.breakOnAll quoted line)
  where
    quoted = "\"" <> name <> "\""
    keyed (_, match) =
        ":" `Text.isPrefixOf` Text.stripStart (Text.drop (Text.length quoted) match)

{- | The line sets the Nix attribute of this name, or one below it:
@formatter = ...@ or @formatter.x86_64-linux = ...@, never @formatters = ...@.
-}
assigns :: Text -> LineMatch
assigns name line = case Text.stripPrefix name (Text.stripStart line) of
    Just rest -> any (`Text.isPrefixOf` Text.stripStart rest) ["=", "."]
    Nothing -> False

-- | The line starts with the text, in any case, after its indent.
starts :: Text -> LineMatch
starts prefix line =
    Text.toCaseFold prefix `Text.isPrefixOf` Text.toCaseFold (Text.stripStart line)
