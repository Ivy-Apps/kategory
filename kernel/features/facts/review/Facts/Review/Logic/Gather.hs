{- | A review's diff index: the changed files, their sections and their hunks,
read from the folder @ctx diff@ writes. The shell runs ctx; nothing here does
IO.
-}
module Facts.Review.Logic.Gather (
    DiffFolder (..),
    diffIndex,
    DiffSection (..),
    diffSections,
    hunkSections,
    hunkOf,
) where

import Control.Monad (when, zipWithM)
import Data.ByteString qualified as ByteString
import Data.Char (isOctDigit, ord)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Data.Text.Read (decimal)
import Facts.Review.Data.Stored.Source (
    Change (..),
    DiffFile (..),
    Hunk (..),
 )
import Facts.Review.Logic.Noise (
    Attr (TestAttr),
    Defaults (..),
    attrState,
    attrs,
    classify,
    parseAttributes,
 )
import Facts.Review.Logic.TestCode (HunkText (..), readMarks)
import Numeric (readOct)
import Shared.Stored.FilePath (parsePath)

{- | The files of a @ctx diff@ folder the diff index reads. @attributes@ is
@git check-attr -a -z@ on the changed paths, as 'parseAttributes' reads it.
-}
data DiffFolder = DiffFolder
    { index :: Text
    , status :: Text
    , diff :: Text
    , attributes :: Text
    }
    deriving stock (Eq, Show)

{- | The diff's files: paths from @index@ (from @--name-only -z@, so never
quoted), each change from @status@, row for row in the same order, and the
hunks from the @\@\@@ headers inside each file's range of @diff@. Its filter
is the one 'classify' gives from its attributes and its change's 'Defaults';
its marks, the ones 'readMarks' reads from its attributes and hunks. A folder
whose files disagree is a bug: 'Left'.

A path 'parsePath' refuses, with a space or a colon, is left out: no finding
can name it, and the reviewers still read it in the diff.
-}
diffIndex :: DiffFolder -> Either String [DiffFile]
diffIndex folder = do
    sections <- diffSections folder
    changes <- traverse changeOf (Text.lines folder.status)
    when (length sections /= length changes) $
        Left
            ( show (length sections)
                <> " index rows for "
                <> show (length changes)
                <> " status rows"
            )
    byPath <- parseAttributes folder.attributes
    catMaybes <$> zipWithM (file byPath) sections changes
  where
    file byPath section change = do
        (hunks, texts) <- unzip <$> traverse hunkText (hunkSections section.body)
        pure $ do
            path <- parsePath section.path
            change' <- change
            let given = Map.findWithDefault (attrs []) path byPath
            pure
                DiffFile
                    { path
                    , change = change'
                    , filtered = classify given path (defaultsOf change' section.body)
                    , marks = readMarks (attrState TestAttr given) path texts
                    , hunks
                    }

-- | A file's section of the @diff@ file.
data DiffSection = DiffSection
    { path :: Text
    -- ^ As @index@ writes it, never quoted.
    , first :: Int
    -- ^ Its first line's number in @diff@, from 1.
    , body :: [Text]
    }
    deriving stock (Eq, Show)

-- | Each file's section, in @index@'s order.
diffSections :: DiffFolder -> Either String [DiffSection]
diffSections folder = map section <$> traverse indexRow (Text.lines folder.index)
  where
    diffLines = Text.lines folder.diff
    section (path, first, final) =
        DiffSection
            { path
            , first
            , body = take (final - first + 1) (drop (first - 1) diffLines)
            }

{- | What the default rules may read of a file with this change and diff
section. An added file's header is its first 40 lines, the @+@ lines of its one
hunk. A renamed or copied file gets no default: a PR that moves an edited file
into vendor\/ must not hide its edits, as git shows no deletion beside it.
-}
defaultsOf :: Change -> [Text] -> Defaults
defaultsOf = \case
    Added ->
        PathAndHeader
            . take 40
            . mapMaybe (Text.stripPrefix "+")
            . drop 1
            . dropWhile (not . isHunkHeader)
    Modified -> const PathRules
    Deleted -> const PathRules
    TypeChanged -> const PathRules
    Renamed _ -> const NoDefaults
    Copied _ -> const NoDefaults

-- | @<path> <first> <last>@, read from the right: the path may hold spaces.
indexRow :: Text -> Either String (Text, Int, Int)
indexRow row = case reverse (Text.splitOn " " row) of
    final : first : path@(_ : _)
        | Right (f, "") <- decimal first
        , Right (l, "") <- decimal final ->
            Right (Text.intercalate " " (reverse path), f, l)
    _ -> Left ("not an index row: " <> Text.unpack row)

{- | A @git diff --name-status@ row's change. 'Right' 'Nothing' for a rename
or copy whose source path 'parsePath' refuses.
-}
changeOf :: Text -> Either String (Maybe Change)
changeOf row = case Text.splitOn "\t" row of
    [code, _] -> case code of
        "A" -> Right (Just Added)
        "M" -> Right (Just Modified)
        "D" -> Right (Just Deleted)
        "T" -> Right (Just TypeChanged)
        _ -> unknown
    [code, from, _] -> case Text.uncons code of
        Just ('R', _) -> Right (Renamed <$> (gitPath from >>= parsePath))
        Just ('C', _) -> Right (Copied <$> (gitPath from >>= parsePath))
        _ -> unknown
    _ -> unknown
  where
    unknown = Left ("not a status row: " <> Text.unpack row)

-- | Each hunk of a file's diff section: its @\@\@@ header and the lines up to the next.
hunkSections :: [Text] -> [(Text, [Text])]
hunkSections section = case dropWhile (not . isHunkHeader) section of
    [] -> []
    header : rest ->
        let (body, next) = break isHunkHeader rest in (header, body) : hunkSections next

isHunkHeader :: Text -> Bool
isHunkHeader = Text.isPrefixOf "@@ "

{- | A hunk's range from its header, and its text: the funcname git prints
after the header's closing @\@\@@ and one space, and the body.
-}
hunkText :: (Text, [Text]) -> Either String (Hunk, HunkText)
hunkText (header, body) = do
    hunk <- hunkOf header
    let closed = Text.drop 3 (snd (Text.breakOn " @@" (Text.drop 3 header)))
    pure
        ( hunk
        , HunkText
            { newStart = hunk.start
            , funcname = fromMaybe closed (Text.stripPrefix " " closed)
            , body
            }
        )

{- | A hunk header, @\@\@ -a[,b] +c[,d] \@\@@: the new side's range from @c@,
@d@ lines long, 1 when @d@ is left out (GNU diffutils unified format).
-}
hunkOf :: Text -> Either String Hunk
hunkOf header = maybe (Left ("not a hunk header: " <> Text.unpack header)) Right $ do
    rest <- Text.stripPrefix "@@ -" header
    range <-
        Text.takeWhile (/= ' ') <$> Text.stripPrefix " +" (snd (Text.breakOn " +" rest))
    case Text.splitOn "," range of
        [start] -> Hunk <$> natural start <*> pure 1
        [start, count] -> Hunk <$> natural start <*> natural count
        _ -> Nothing
  where
    natural raw = case decimal raw of
        Right (n, "") -> Just n
        _ -> Nothing

{- | A path as git prints it under @core.quotePath@: as is, or in double
quotes with C escapes and each byte past ASCII in octal. 'Nothing' for
quoting git never writes, or bytes that are not UTF-8.
-}
gitPath :: Text -> Maybe Text
gitPath raw = case Text.stripPrefix "\"" raw >>= Text.stripSuffix "\"" of
    Nothing -> Just raw
    Just quoted ->
        bytes (Text.unpack quoted)
            >>= either (const Nothing) Just . decodeUtf8' . ByteString.pack
  where
    bytes = \case
        [] -> Just []
        '\\' : a : b : c : rest
            | all isOctDigit [a, b, c]
            , [(n, "")] <- readOct [a, b, c] ->
                (fromIntegral (n :: Int) :) <$> bytes rest
        '\\' : c : rest -> lookup c escapes >>= \e -> (fromIntegral (ord e) :) <$> bytes rest
        c : rest -> (ByteString.unpack (encodeUtf8 (Text.singleton c)) <>) <$> bytes rest
    escapes =
        [ ('a', '\a')
        , ('b', '\b')
        , ('t', '\t')
        , ('n', '\n')
        , ('v', '\v')
        , ('f', '\f')
        , ('r', '\r')
        , ('"', '"')
        , ('\\', '\\')
        ]
