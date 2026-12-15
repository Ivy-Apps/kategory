{- | Whether a repository's ADRs hold only current decisions: every reference
to an ADR names one that exists, no ADR keeps a Status line, a History
heading or a "supersede", no two ADRs in a directory share a number, and each
ADR directory's index, its ADR @0000@, names every other ADR beside it and a
@Next number: NNNN@ above all of theirs. Pure and generic: it holds no repository's
exceptions, since @upgrader-detect@ runs it on any repository and
@adr-check@ on kategory's own tree.

The reference grammar: a path whose file is @NNNN-<slug>.md@ in an ADR
directory, read from the root or from the file's own directory, and @ADR
NNNN@ or a list @ADRs NNNN, NNNN and NNNN@. Four digits only; a URL is never
a reference, since it may name another repository's ADR.
-}
module Upgrader.Adr (
    AdrNumber,
    LineNo (..),
    Ref (..),
    Stale (..),
    AdrProblem (..),
    checkAdrs,
    renderProblem,
) where

import Control.Monad (foldM)
import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.Foldable (asum, toList)
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read (decimal)
import System.FilePath.Posix (
    splitDirectories,
    takeDirectory,
    takeFileName,
    (</>),
 )
import Upgrader.Detect.Marker (RepoPath, repoPath, toFilePath)

-- | An ADR's number, @0000@ to @9999@: its file name's four leading digits.
newtype AdrNumber = AdrNumber Int
    deriving stock (Eq, Ord, Show)

-- | A line's number in its file, the first line 1.
newtype LineNo = LineNo Int
    deriving stock (Eq, Ord, Show)

-- | What a reference names: an ADR's file, or an ADR by its number.
data Ref = RefPath RepoPath | RefNumber AdrNumber
    deriving stock (Eq, Ord, Show)

-- | A line that only a superseded or dated ADR has.
data Stale = StatusLine | HistoryHeading | Supersedes
    deriving stock (Eq, Ord, Show)

{- | An index line naming a missing ADR is a 'DanglingRef'; a directory with
no index has every ADR 'IndexMissing'.
-}
data AdrProblem
    = DanglingRef RepoPath LineNo Ref
    | StaleLine RepoPath LineNo Stale
    | -- | The ADR its directory's index does not name.
      IndexMissing RepoPath
    | -- | An ADR, and the others in its directory with its number.
      DuplicateNumber RepoPath (NonEmpty RepoPath)
    | -- | An index with no @Next number: NNNN@ line.
      NextNumberMissing RepoPath
    | {- | An index whose next number, on that line, is not above the highest
      ADR number in its directory, the one given.
      -}
      NextNumberTaken RepoPath LineNo AdrNumber
    deriving stock (Eq, Ord, Show)

{- | The problems of these files, the ADRs among them, in the ADR
directories given. Each path once: the files are a set, so their order never
changes the problems.
-}
checkAdrs :: [RepoPath] -> [(RepoPath, Text)] -> [AdrProblem]
checkAdrs dirs files =
    Set.toAscList . Set.fromList $
        concatMap fileProblems (Map.toList texts)
            <> indexProblems
            <> duplicateProblems
            <> concatMap nextNumberProblems (Map.toList texts)
  where
    texts = Map.fromList files
    adrs =
        Map.fromList [(path, n) | path <- Map.keys texts, Just n <- [adrFile dirs path]]
    byNumber =
        Map.fromListWith
            (flip (<>))
            [((takeDirectory (toFilePath path), n), [path]) | (path, n) <- Map.toList adrs]
    duplicateProblems =
        [ DuplicateNumber first (second :| rest)
        | first : second : rest <- Map.elems byNumber
        ]
    nextNumberProblems (index, text) = case Map.lookup index adrs of
        Just (AdrNumber 0) ->
            let highest =
                    maximum
                        ( AdrNumber 0
                            : [ n
                              | ((dir, n), _) <- Map.toList byNumber
                              , dir == takeDirectory (toFilePath index)
                              ]
                        )
             in case listToMaybe (mapMaybe nextNumber (zip (map LineNo [1 ..]) (Text.lines text))) of
                    Nothing -> [NextNumberMissing index]
                    Just (lineNo, next)
                        | next > highest -> []
                        | otherwise -> [NextNumberTaken index lineNo highest]
        _ -> []
    nextNumber (lineNo, line) =
        let (_, match) = Text.breakOn "Next number:" line
         in (,) lineNo . fst
                <$> (Text.stripPrefix "Next number:" match >>= fourDigits . Text.stripStart)
    numbers = Set.fromList (Map.elems adrs)
    refsIn = refs dirs (`Map.member` adrs)
    fileProblems (path, text) =
        [ problem
        | (lineNo, line) <- zip (map LineNo [1 ..]) (Text.lines text)
        , problem <-
            [DanglingRef path lineNo ref | ref <- refsIn path line, dangles ref]
                <> [ StaleLine path lineNo stale
                   | Map.member path adrs
                   , Just stale <- [staleLine line]
                   ]
        ]
    dangles = \case
        RefPath target -> not (Map.member target adrs)
        RefNumber n -> not (Set.member n numbers)
    indexed =
        Set.fromList
            [ target
            | (path, text) <- Map.toList texts
            , Map.lookup path adrs == Just (AdrNumber 0)
            , line <- Text.lines text
            , RefPath target <- refsIn path line
            ]
    indexProblems =
        [ IndexMissing path
        | (path, n) <- Map.toList adrs
        , n /= AdrNumber 0
        , not (Set.member path indexed)
        ]

-- | @path:line: problem@, or @path: problem@ for an ADR the index lacks.
renderProblem :: AdrProblem -> Text
renderProblem = \case
    DanglingRef path line ref ->
        located path line <> "no such ADR: " <> case ref of
            RefPath target -> pathText target
            RefNumber n -> "ADR " <> numberText n
    StaleLine path line stale ->
        located path line
            <> case stale of
                StatusLine -> "a Status line"
                HistoryHeading -> "a History heading"
                Supersedes -> "a supersede"
            <> ": an ADR states only its current decision"
    IndexMissing path ->
        pathText path <> ": not in its directory's index, ADR 0000"
    DuplicateNumber path others ->
        pathText path
            <> ": its number is also on "
            <> Text.intercalate ", " (map pathText (toList others))
    NextNumberMissing path ->
        pathText path <> ": no \"Next number: NNNN\" line"
    NextNumberTaken path line highest ->
        located path line
            <> "the next number is not above the highest ADR, "
            <> numberText highest
  where
    pathText = Text.pack . toFilePath
    located path (LineNo line) = pathText path <> ":" <> Text.pack (show line) <> ": "
    numberText (AdrNumber n) = Text.justifyRight 4 '0' (Text.pack (show n))

-- | The number of an ADR's file: @NNNN-<slug>.md@ directly in an ADR directory.
adrFile :: [RepoPath] -> RepoPath -> Maybe AdrNumber
adrFile dirs path
    | maybe False (`elem` dirs) (repoPath (takeDirectory (toFilePath path))) =
        adrName (Text.pack (takeFileName (toFilePath path)))
    | otherwise = Nothing

{- | The number of @NNNN-<slug>.md@. A date-named file, @YYYY-MM-DD-<slug>.md@
as some MADR repositories name theirs, has none: its year is no number.
-}
adrName :: Text -> Maybe AdrNumber
adrName name = do
    (n, rest) <- fourDigits name
    slug <- Text.stripPrefix "-" rest >>= Text.stripSuffix ".md"
    if not (Text.null slug) && Text.all slugChar slug && not (dated slug)
        then Just n
        else Nothing
  where
    slugChar c = isAlphaNum c || c `elem` ("-_." :: String)
    dated slug = case Text.splitOn "-" slug of
        month : day : _ -> all twoDigits [month, day]
        _ -> False
    twoDigits part = Text.length part == 2 && Text.all isDigit part

{- | The references on a line of the file at the path. A path names the ADR
it reaches from the root or from the file's directory, the existing one
first; one that reaches no ADR file name is no reference.
-}
refs :: [RepoPath] -> (RepoPath -> Bool) -> RepoPath -> Text -> [Ref]
refs dirs exists from line =
    mapMaybe pathRef (pathTokens line) <> map RefNumber (numberRefs line)
  where
    pathRef token =
        let candidates =
                filter
                    (isJust . adrFile dirs)
                    (mapMaybe normalised [takeDirectory (toFilePath from) </> token, token])
         in RefPath <$> listToMaybe (filter exists candidates <> candidates)

-- | The words of a line that may be a path to a Markdown file.
pathTokens :: Text -> [FilePath]
pathTokens = mapMaybe candidate . Text.split separator
  where
    separator c = isSpace c || c `elem` ("()[]<>`'\"|,;*" :: String)
    candidate token
        | "://" `Text.isInfixOf` token = Nothing
        | otherwise =
            -- Without its #anchor or :line, and a sentence's last dot.
            let path =
                    Text.dropWhileEnd (`elem` (".!?" :: String)) $
                        Text.takeWhile (`notElem` ("#:" :: String)) token
             in if ".md" `Text.isSuffixOf` path then Just (Text.unpack path) else Nothing

{- | The path with its @.@ and @..@ resolved; Nothing when it climbs above
the root.
-}
normalised :: FilePath -> Maybe RepoPath
normalised path =
    foldM step [] (splitDirectories path) >>= repoPath . intercalate "/" . reverse
  where
    step kept = \case
        "/" -> Just kept
        "." -> Just kept
        ".." -> case kept of
            [] -> Nothing
            _ : above -> Just above
        dir -> Just (dir : kept)

-- | The numbers after each @ADR@ or @ADRs@ on the line.
numberRefs :: Text -> [AdrNumber]
numberRefs line =
    concat
        [ listAfter (Text.drop 3 match)
        | (before, match) <- Text.breakOnAll "ADR" line
        , maybe True (not . isAlphaNum . snd) (Text.unsnoc before)
        ]
  where
    listAfter rest =
        case Text.uncons (fromMaybe rest (Text.stripPrefix "s" rest)) of
            Just (c, more) | isSpace c -> numbers (Text.stripStart more)
            _ -> []
    numbers text = case fourDigits text of
        Just (n, more) | not (startsWord more) -> n : maybe [] numbers (separated more)
        _ -> []
    startsWord = maybe False (isAlphaNum . fst) . Text.uncons
    -- ", ", " and ", ", and ", " or ", " & " or "/" before the next number.
    separated text =
        let rest = Text.stripStart text
            conjunction after =
                asum
                    [ Text.stripStart <$> Text.stripPrefix word after
                    | word <- ["and ", "or ", "& ", "/"]
                    ]
         in case Text.stripPrefix "," rest of
                Just afterComma ->
                    let next = Text.stripStart afterComma
                     in Just (fromMaybe next (conjunction next))
                Nothing -> conjunction rest

-- | Exactly four digits at the start, and the text after them.
fourDigits :: Text -> Maybe (AdrNumber, Text)
fourDigits text =
    let (digits, rest) = Text.span isDigit text
     in case (Text.length digits, decimal digits) of
            (4, Right (n, _)) -> Just (AdrNumber n, rest)
            _ -> Nothing

{- | A Status line (@Status: x@, @## Status@, @**Status:**@), a History
heading or any line with "supersede", in any case.
-}
staleLine :: Text -> Maybe Stale
staleLine line
    | status = Just StatusLine
    | history = Just HistoryHeading
    | "supersede" `Text.isInfixOf` folded = Just Supersedes
    | otherwise = Nothing
  where
    folded = Text.toCaseFold (Text.strip line)
    bare =
        Text.dropWhile
            (`elem` ("#*_->" :: String))
            (Text.filter (/= ' ') (Text.take 12 folded))
    status =
        bare == "status"
            || any (`Text.isPrefixOf` bare) ["status:", "status*", "status_"]
    history =
        "#" `Text.isPrefixOf` folded
            && "history" `Text.isPrefixOf` Text.stripStart (Text.dropWhile (== '#') folded)
