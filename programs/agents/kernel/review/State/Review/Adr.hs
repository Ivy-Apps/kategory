{- | The repository's architecture decision records (ADRs) at a PR's head,
as a small index every reviewer reads: which files are ADRs, what each one
is called and whether it still holds. The pure core of the gather's ADR
read: the shell lists the tree, reads the blobs this module picks and logs
the body it builds. Every function here is total, as any repository's text
reaches it.
-}
module State.Review.Adr (
    -- * The tree listing
    Mode (..),
    BlobId (..),
    Listed (..),
    Spec (..),
    pathspec,
    parseListing,

    -- * Discovery
    firstSpecs,
    Configs (..),
    configsOf,
    Discovery (..),
    discover,
    adrFiles,
    glossaries,
    yamlValue,

    -- * One ADR
    Status (..),
    Entry (..),
    parse,

    -- * The index
    Picked (..),
    pick,
    maxRead,
    indexBody,
) where

import Control.Applicative ((<|>))
import Data.Char (
    GeneralCategory (Format, LineSeparator, ParagraphSeparator),
    generalCategory,
    isControl,
    isDigit,
    isHexDigit,
    isLetter,
    isSpace,
 )
import Data.List (find, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import State.Review.BodyKind (bodyCap)
import State.Review.Conversation (leftOutLine)
import State.Review.Finding (Path, parsePath, pathText)
import State.Review.Log (shardPath)

-- * The tree listing

-- | A blob's file mode as git stores it. Trees and submodules are not blobs.
data Mode = Regular | Executable | Symlink
    deriving stock (Eq, Show, Enum, Bounded)

-- | A blob's object name, as @git ls-tree@ prints it.
newtype BlobId = BlobId Text
    deriving stock (Eq, Show)

-- | One blob of a tree listing, with its size in bytes.
data Listed = Listed {path :: Path, mode :: Mode, blob :: BlobId, size :: Int}
    deriving stock (Eq, Show)

{- | What one listing asks for. The root has no 'Path', so a root file is
asked for by its exact name.
-}
data Spec
    = -- | The entry of exactly this name.
      Exact Path
    | -- | The entries directly in this directory.
      Children Path
    deriving stock (Eq, Show)

-- | The spec as a literal git pathspec: a trailing @/@ lists a directory's entries.
pathspec :: Spec -> Text
pathspec = \case
    Exact path -> pathText path
    Children dir -> pathText dir <> "/"

{- | The blobs of @git ls-tree -z -l@ output, records of
@\<mode> \<type> \<object> \<size>\\t\<name>@ ended by NUL. Trees,
submodules and any record that does not read, a name 'parsePath' refuses
among them, are dropped.
-}
parseListing :: Text -> [Listed]
parseListing = mapMaybe listed . Text.splitOn "\NUL"

listed :: Text -> Maybe Listed
listed record = do
    name <- Text.stripPrefix "\t" rest
    [modeText, "blob", object, sizeText] <- pure (Text.words meta)
    Listed
        <$> parsePath name
        <*> modeOf modeText
        <*> blobIdOf object
        <*> sizeOf sizeText
  where
    (meta, rest) = Text.breakOn "\t" record

modeOf :: Text -> Maybe Mode
modeOf = \case
    "100644" -> Just Regular
    "100755" -> Just Executable
    "120000" -> Just Symlink
    _ -> Nothing

blobIdOf :: Text -> Maybe BlobId
blobIdOf object
    | not (Text.null object) && Text.all isHexDigit object = Just (BlobId object)
    | otherwise = Nothing

-- | Digits only, and few enough that an 'Int' holds them.
sizeOf :: Text -> Maybe Int
sizeOf text
    | not (Text.null text) && Text.length text <= 18 && Text.all isDigit text =
        Just (read (Text.unpack text))
    | otherwise = Nothing

-- * Discovery

{- | The first listing: the config files and the glossary at the root, and
every fallback directory's entries, in one @ls-tree@.
-}
firstSpecs :: NonEmpty Spec
firstSpecs =
    Exact (literal adrDirName)
        :| ( [Exact (literal log4brainsName)]
                <> map (Exact . literal) glossaryNames
                <> [Children (literal dir) | (dir, _) <- fallbackDirs]
           )

-- | adr-tools' config: one line, the ADR directory.
adrDirName :: Text
adrDirName = ".adr-dir"

-- | log4brains' config: @project.adrFolder@ names the ADR directory.
log4brainsName :: Text
log4brainsName = ".log4brains.yml"

-- | The glossary files a repository keeps at its root, listed and never read.
glossaryNames :: [Text]
glossaryNames = ["GLOSSARY.md", "GLOSSARY-MAP.md", "CONTEXT.md", "CONTEXT-MAP.md"]

{- | Where ADRs live when no config says, in the order tried, each with
the names its ADRs take. Separate from the upgrader's
'Upgrader.Detect.Item.adrDirs', which detects any ADR directory to scan
for references: that program must not depend on this one, and the lists
differ by purpose.
-}
fallbackDirs :: [(Text, Names)]
fallbackDirs =
    [ ("doc/adr", Numbered)
    , ("docs/adr", Numbered)
    , ("docs/adrs", Numbered)
    , ("docs/decisions", Numbered)
    , ("docs/architecture/decisions", Numbered)
    , -- Nygard's original post keeps @doc/arch/adr-NNN.md@ beside other docs.
      ("doc/arch", AdrPrefixed)
    ]

-- | The names an ADR file takes in a directory.
data Names
    = -- | A number first, optionally after @adr-@: @NNNN-@, @YYYYMMDD-@, @adr-N@.
      Numbered
    | -- | @adr-@ and a number.
      AdrPrefixed

{- | A path this module spells as a literal, which 'parsePath' takes. A
refused one is a bug in the literal, so it throws, as the specs would show.
-}
literal :: Text -> Path
literal text = fromMaybe (error ("not a path: " <> show text)) (parsePath text)

-- | The two config files, or what each holds.
data Configs a = Configs {adrDir :: Maybe a, log4brains :: Maybe a}
    deriving stock (Eq, Show, Functor, Foldable, Traversable)

-- | The config files the first listing found, small enough to read.
configsOf :: [Listed] -> Configs BlobId
configsOf listing =
    Configs {adrDir = readable adrDirName, log4brains = readable log4brainsName}
  where
    readable name = (.blob) <$> find small (named name listing)

-- | The listing's entries at this path from the top.
named :: Text -> [Listed] -> [Listed]
named name = filter ((== name) . pathText . (.path))

-- | Where the ADRs are, as the first listing and the config files say.
data Discovery
    = {- | A config names this directory: list its entries, then keep its
      'adrFiles'.
      -}
      Configured Path
    | -- | No config names one: the first fallback directory's ADRs, or none.
      Fallback [Listed]
    deriving stock (Eq, Show)

{- | @.adr-dir@ first, then @.log4brains.yml@, then the fallback
directories. A config naming a path 'shardPath' refuses, such as @../x@,
counts as no config.
-}
discover :: Configs Text -> [Listed] -> Discovery
discover configs listing =
    case (configs.adrDir >>= adrDirValue >>= configDir)
        <|> (configs.log4brains >>= adrFolderValue >>= configDir) of
        Just dir -> Configured dir
        Nothing ->
            Fallback
                ( fromMaybe [] $
                    find
                        (not . null)
                        [filter (isAdr names (literal dir)) listing | (dir, names) <- fallbackDirs]
                )

-- | The first non-blank line, as adr-tools reads it.
adrDirValue :: Text -> Maybe Text
adrDirValue = find (not . Text.null) . map Text.strip . fileLines

{- | @project.adrFolder@, read line by line: a key at the indentation of the
first key under @project:@. @packages[].adrFolder@ sits deeper and is not
followed. A YAML list or multi-line value reads as its first line.
-}
adrFolderValue :: Text -> Maybe Text
adrFolderValue text = case dropWhile ((/= "project:") . Text.stripEnd) (fileLines text) of
    _ : rest -> case filter (not . blank) (takeWhile (\l -> blank l || indent l > 0) rest) of
        first : keys ->
            listToMaybe
                [ yamlValue value
                | key <- first : keys
                , indent key == indent first
                , Just value <- [Text.stripPrefix "adrFolder:" (Text.strip key)]
                ]
        [] -> Nothing
    [] -> Nothing
  where
    blank = Text.null . Text.strip
    indent = Text.length . Text.takeWhile (== ' ')

-- | A config's directory: one leading @./@ dropped, as log4brains writes @./docs/adr@.
configDir :: Text -> Maybe Path
configDir raw = shardPath (fromMaybe raw (Text.stripPrefix "./" raw))

{- | A YAML scalar as one line holds it: quotes stripped, or a trailing
@ # comment@ when unquoted.
-}
yamlValue :: Text -> Text
yamlValue raw = case Text.uncons value of
    Just (quote, rest) | quote `elem` ['"', '\''] -> Text.takeWhile (/= quote) rest
    _ -> Text.strip (fst (Text.breakOn " #" value))
  where
    value = Text.strip raw

-- | The entries of a configured directory's listing that are ADRs.
adrFiles :: Path -> [Listed] -> [Listed]
adrFiles dir = filter (isAdr Numbered dir)

{- | A small regular Markdown file directly in the directory, its name
numbered. The one numbered file that is no ADR is kategory's index,
@0000-index.md@; MADR's @0000-use-markdown-...@ is an ADR.
-}
isAdr :: Names -> Path -> Listed -> Bool
isAdr names dir file =
    parent == pathText dir
        && small file
        && ".md" `Text.isSuffixOf` name
        && name /= "0000-index.md"
        && numbered names name
  where
    (parent, name) = Text.toLower <$> splitName file.path

numbered :: Names -> Text -> Bool
numbered names name = case names of
    Numbered -> startsWithDigit (numberFirst name)
    AdrPrefixed -> maybe False startsWithDigit (Text.stripPrefix "adr-" name)
  where
    startsWithDigit = maybe False (isDigit . fst) . Text.uncons

-- | A file name from where its number starts: an optional @adr-@ dropped.
numberFirst :: Text -> Text
numberFirst name = fromMaybe name (Text.stripPrefix "adr-" name)

-- | Not a symlink, and small enough that reading it costs little.
small :: Listed -> Bool
small file = file.mode /= Symlink && file.size <= maxBytes

-- | The largest file read, in bytes: a larger one is left out of the index.
maxBytes :: Int
maxBytes = 64 * 1024

-- | The root's glossary files the first listing found.
glossaries :: [Listed] -> [Path]
glossaries listing =
    [ file.path
    | name <- glossaryNames
    , Just file <- [find ((/= Symlink) . (.mode)) (named name listing)]
    ]

-- | The directory and the name of a path.
splitName :: Path -> (Text, Text)
splitName path = case Text.breakOnEnd "/" (pathText path) of
    (dir, name) -> (fromMaybe dir (Text.stripSuffix "/" dir), name)

-- * One ADR

{- | Whether an ADR still holds. 'Current' keeps its first status word to
show, such as @proposed@; none is written in many formats.
-}
data Status = Current (Maybe Text) | Dropped
    deriving stock (Eq, Show)

-- | One ADR as the index lists it.
data Entry = Entry {path :: Path, title :: Text, status :: Status}
    deriving stock (Eq, Show)

{- | An ADR's title and status, from any text. The title is the first @# @
heading after the front matter, else the file's name. A status line is a
front matter or bullet @status:@ line before the first @##@ heading, or a
line of the @## Status@ section; any of them reading superseded,
deprecated or rejected drops the ADR. Covers adr-tools, MADR v2 to v4,
log4brains and grill-with-docs. A @#@ line in a code block before the
title reads as the title: rare enough to accept.
-}
parse :: Path -> Text -> Entry
parse path text =
    Entry
        { path
        , title =
            fromMaybe (stem path) (find (not . Text.null) [sanitize h | (1, h) <- headings])
        , status = statusOf (statusFields (front <> beforeSections) <> statusSection body)
        }
  where
    (front, body) = frontMatter (fileLines text)
    headings = mapMaybe heading body
    beforeSections = takeWhile (maybe True ((< 2) . fst) . heading) body

-- | Lines as an editor shows them: a byte order mark and each line's @\\r@ dropped.
fileLines :: Text -> [Text]
fileLines text =
    map (\l -> fromMaybe l (Text.stripSuffix "\r" l)) $
        Text.lines (fromMaybe text (Text.stripPrefix "\xFEFF" text))

-- | YAML front matter and the rest: only when line 1 is @---@ and a closing @---@ follows.
frontMatter :: [Text] -> ([Text], [Text])
frontMatter = \case
    first : rest
        | fence first
        , (inside, _ : after) <- break fence rest ->
            (inside, after)
    lines' -> ([], lines')
  where
    fence = (== "---") . Text.stripEnd

{- | An ATX heading's level and text, as CommonMark reads one: up to three
spaces, one to six @#@, then a space or the line's end; a closing run of
@#@ after a space dropped.
-}
heading :: Text -> Maybe (Int, Text)
heading line
    | Text.length indent <= 3
    , level >= 1 && level <= 6
    , maybe True (isSpace . fst) (Text.uncons after) =
        Just (level, closed (Text.strip after))
    | otherwise = Nothing
  where
    (indent, rest) = Text.span (== ' ') line
    (hashes, after) = Text.span (== '#') rest
    level = Text.length hashes
    closed text = case Text.dropWhileEnd (== '#') text of
        open
            | Text.null (Text.strip open) -> ""
            | isSpace (Text.last open) -> Text.strip open
            | otherwise -> text

-- | The values of the lines that read @status: <value>@.
statusFields :: [Text] -> [Text]
statusFields = mapMaybe (\l -> yamlValue . unmarked <$> stripKey (unmarked l))
  where
    stripKey l = case Text.splitAt 7 l of
        (key, value) | Text.toLower key == "status:" -> Just value
        _ -> Nothing

-- | The non-blank lines of the first @## Status@ section.
statusSection :: [Text] -> [Text]
statusSection lines' = case dropWhile ((/= Just (2, "status")) . fmap (fmap Text.toLower) . heading) lines' of
    _ : section ->
        filter
            (not . Text.null)
            (map unmarked (takeWhile ((== Nothing) . heading) section))
    [] -> []

-- | A line without its bullet and emphasis: @* **Status:** x@ reads @Status: x@.
unmarked :: Text -> Text
unmarked line =
    Text.strip
        (Text.filter (`notElem` ['*', '_', '`']) (dropBullet (Text.strip line)))
  where
    dropBullet l = fromMaybe l (Text.stripPrefix "- " l <|> Text.stripPrefix "+ " l)

{- | Dropped when any line starts with a dropping word, past tense only:
adr-tools writes @Supercedes@ for an ADR that still holds. No line is
current.
-}
statusOf :: [Text] -> Status
statusOf lines'
    | any (\w -> any (`Text.isPrefixOf` w) droppingWords) words' = Dropped
    | otherwise =
        Current
            ( find
                (not . Text.null)
                (map (Text.take 20 . Text.takeWhile isLetter) (take 1 words'))
            )
  where
    words' = map (Text.toLower . Text.dropWhile (not . isLetter)) lines'

-- | adr-tools spells @superceded@; MADR and Nygard, the rest.
droppingWords :: [Text]
droppingWords = ["superseded", "superceded", "deprecated", "rejected"]

{- | Text safe on one line of a prompt: control and format (bidi, zero
width) characters and line separators stripped, white space folded to
one space, at most 120 characters.
-}
sanitize :: Text -> Text
sanitize = Text.take 120 . Text.unwords . Text.words . Text.filter (not . unsafe)
  where
    unsafe c =
        (isControl c && not (isSpace c))
            || generalCategory c `elem` [Format, LineSeparator, ParagraphSeparator]

-- | The file's name without @.md@, the title of an ADR with none.
stem :: Path -> Text
stem path = fromMaybe name (Text.stripSuffix ".md" name)
  where
    name = snd (splitName path)

-- * The index

-- | The ADRs to read, newest first, and the paths of the older ones left unread.
data Picked a = Picked {chosen :: [a], unread :: [Path]}
    deriving stock (Eq, Show, Functor, Foldable, Traversable)

{- | The newest 'maxRead' ADR files, so a directory of thousands costs a
bounded number of blob reads.
-}
pick :: [Listed] -> Picked Listed
pick files = Picked {chosen, unread = map (.path) rest}
  where
    (chosen, rest) = splitAt maxRead (sortOn (newestFirst . (.path)) files)

{- | The most ADR files read. Twice the entries 'bodyCap' holds at about 40
characters a line, so the cap, not this, cuts an index unless most read
ADRs are dropped.
-}
maxRead :: Int
maxRead = 200

{- | The index body: the current ADRs newest first, then the glossary,
within 'bodyCap', cut at an entry with a line saying how many were left
out. Nothing when there is nothing to list, or too little room for even
the heading. The cut line counts each unread ADR too, though one may be
dropped: reading it to know would cost the read 'pick' saved.
-}
indexBody :: Set Path -> Picked Entry -> [Path] -> Maybe Text
indexBody changed picked glossary = case (lines', picked.unread, glossary) of
    ([], [], []) -> Nothing
    _ -> render <$> listToMaybe (reverse (filter fits [0 .. length lines']))
  where
    current =
        sortOn
            (newestFirst . (.path) . fst)
            [(e, word) | e@Entry {status = Current word} <- picked.chosen]
    lines' = map (uncurry (entryLine changed)) current
    render kept = Text.intercalate "\n" (allLines kept)
    allLines kept =
        [indexHeading]
            <> take kept lines'
            <> cutLine (map ((.path) . fst) (drop kept current) <> picked.unread)
            <> [glossaryLine | not (null glossary)]
    fits kept = sum (map ((+ 1) . Text.length) (allLines kept)) - 1 <= bodyCap
    cutLine = \case
        [] -> []
        left@(first : _) ->
            leftOutLine
                (fromIntegral (length left))
                ("ADR in " <> dirOf first)
                ("ADRs in " <> dirOf first)
    dirOf = fst . splitName
    glossaryLine = "Glossary: " <> Text.intercalate ", " (map pathText glossary)

indexHeading :: Text
indexHeading =
    "ADRs at the PR head: read one at the head before raising a finding on it; raise a deviation as `Rule <path>`."

entryLine :: Set Path -> Entry -> Maybe Text -> Text
entryLine changed entry word =
    "- "
        <> pathText entry.path
        <> " - "
        <> entry.title
        <> maybe "" (\w -> " (" <> w <> ")") word
        <> (if Set.member entry.path changed then " [changed in this PR]" else "")

{- | The one order of ADRs: the leading number, after an optional @adr-@,
as an integer descending, then the path.
-}
newestFirst :: Path -> (Down (Maybe Integer), Text)
newestFirst path = (Down number, pathText path)
  where
    name = Text.toLower (snd (splitName path))
    digits = Text.takeWhile isDigit (numberFirst name)
    number
        | Text.null digits = Nothing
        | otherwise = Just (read (Text.unpack digits))
