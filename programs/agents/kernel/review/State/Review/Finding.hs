{-# LANGUAGE DerivingVia #-}

{- | A review's findings: where each sits, how bad it is, what the lead
decided, and the merge verdict the kept ones give, or why the review gives none. Also the marker a posted
comment carries, so a later round reads its own threads back.
-}
module State.Review.Finding (
    Severity (..),
    severityText,
    parseSeverity,
    severityName,
    Blocking (..),
    NonBlocking (..),
    blocking,
    Exposure (..),
    exposureText,
    exposureName,
    exposureOf,
    Stated (..),
    statedName,
    bareWord,
    Round,
    roundFrom,
    firstRound,
    nextRound,
    roundNumber,
    roundText,
    parseRound,
    FindingNo,
    findingNoFrom,
    findingNosPast,
    findingNoPast,
    findingNoText,
    parseFindingNo,
    Line,
    lineFrom,
    lineNumber,
    lineText,
    parseLine,
    Path,
    pathText,
    parsePath,
    pathFromTop,
    FileAt (..),
    LineCount (..),
    lineAt,
    Lines,
    spanning,
    oneLine,
    linesStart,
    linesEnd,
    rangeEnd,
    linesText,
    Location (..),
    atLine,
    locationPath,
    locationText,
    parseLocation,
    readLocation,
    PlaceRead (..),
    readPlace,
    readLines,
    FindingId (..),
    findingIdText,
    parseFindingId,
    ConcernId (..),
    concernIdText,
    parseConcernId,
    Undecided (..),
    undecidedText,
    parseUndecided,
    Origin (..),
    origin,
    Finding (..),
    lane,
    Decision (..),
    DecisionCase (..),
    decisionCase,
    decisionCaseText,
    DropReason (..),
    Discard (..),
    DiscardReason (..),
    DropReasonCase (..),
    dropReasonCase,
    dropsOutside,
    discarding,
    dropReasonCaseText,
    dropReasonCaseLabel,
    NewDecision (..),
    newDecision,
    parseNewDecision,
    Category (..),
    Confidence (..),
    categoryConfidence,
    confirmed,
    confidenceText,
    parseConfidence,
    CweId,
    cweIdFrom,
    cweNumber,
    cweIdText,
    parseCweId,
    CategoryCase (..),
    categoryCase,
    categoryCaseText,
    categoryLabel,
    parseCategoryLabel,
    Group (..),
    group,
    MergeVerdict (..),
    severityVerdict,
    judgementVerdict,
    mergeVerdict,
    Verdict (..),
    verdictFrom,
    Shortfall (..),
    Coverage (..),
    enoughCoverage,
    coveragePercent,
    Stage (..),
    stageName,
    parseStage,
    Progress (..),
    PartIndex,
    partIndex,
    partIndices,
    partNumber,
    partTotal,
    PartComments (..),
    Marker (..),
    markerRound,
    renderMarker,
    parseMarker,
    Fingerprint,
    fingerprintText,
    fingerprint,
    TitleKey,
    titleKey,
    titleKeyText,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Bifunctor qualified as Bifunctor
import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.List (elemIndex, genericDrop)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Semigroup qualified as Semigroup
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Numeric.Natural (Natural)
import State.Artifact (Sha256, sha256Of, sha256Text)
import State.Category.Fuel (parseByName, parseByNameAnyCase)
import State.Requirement.Id (RequirementId)
import State.Review.Reviewer (
    ReviewerId,
    parseReviewerId,
    reviewerIdText,
    ruleText,
 )
import State.Review.Slot (Slot)
import State.Show (parsePositive, tshow)
import State.Step.Artifact (
    Judgement (..),
    NonBlank,
    Sha,
    breaksLine,
    nonBlankText,
    parseSha,
    shaText,
 )

-- | Ordered best to worst, like 'MergeVerdict', so the worst is the 'max'.
data Severity = Nit | Minor | Major | Blocker
    deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | As a hand-back and the posted review spell it: @Major@.
severityText :: Severity -> Text
severityText = \case
    Nit -> "Nit"
    Minor -> "Minor"
    Major -> "Major"
    Blocker -> "Blocker"

-- | The exact word in any case: @major@ reads as 'Major', @maj@ as nothing.
parseSeverity :: Text -> Maybe Severity
parseSeverity = parseByNameAnyCase severityText

-- | As the log and the store spell it, lowercase: @major@.
severityName :: Severity -> Text
severityName = Text.toLower . severityText

-- | The severities that would block a merge, had they been proven.
data Blocking = BlockingBlocker | BlockingMajor
    deriving stock (Eq, Show)

-- | The severities that never block a merge.
data NonBlocking = NonBlockingMinor | NonBlockingNit
    deriving stock (Eq, Show)

-- | Whether a severity would block a merge, had it been proven: the one place that says which do.
blocking :: Severity -> Either NonBlocking Blocking
blocking = \case
    Blocker -> Right BlockingBlocker
    Major -> Right BlockingMajor
    Minor -> Left NonBlockingMinor
    Nit -> Left NonBlockingNit

{- | Who the flaw reaches if it ships, as the reviewer judged it. Clamp caps
the severity by it; the first case that holds wins, in this order.
-}
data Exposure
    = -- | Only test code: no build ships it.
      Unshipped
    | -- | An outsider with no repo access or secrets can trigger it or read the leak.
      Exposed
    | -- | Data outlives the process: a database, file, device storage, queue or log.
      Stored
    | -- | Outside code or an older deployed build calls or parses it: an HTTP API, events, a public library, a CLI.
      Published
    | -- | None of the above.
      Internal
    deriving stock (Eq, Show, Enum, Bounded)

-- | As a hand-back and a brief spell it: @Stored@.
exposureText :: Exposure -> Text
exposureText = \case
    Unshipped -> "Unshipped"
    Exposed -> "Exposed"
    Stored -> "Stored"
    Published -> "Published"
    Internal -> "Internal"

-- | As the log spells it, lowercase: @stored@.
exposureName :: Exposure -> Text
exposureName = Text.toLower . exposureText

{- | The name in any case, markdown and punctuation around it dropped:
@**stored**.@ reads as 'Stored'. Any other word, a synonym too, reads as nothing.
-}
exposureOf :: Text -> Maybe Exposure
exposureOf = parseByNameAnyCase exposureText . bareWord

{- | The 'Exposure' a reviewer wrote for a finding, or none. Stored as said:
'Unshipped' too, though clamp derives it from the code itself.
-}
data Stated = Stated Exposure | Unstated
    deriving stock (Eq, Show)

-- | As a report spells it: the exposure's 'exposureName', @unstated@ for none.
statedName :: Stated -> Text
statedName = \case
    Stated exposure -> exposureName exposure
    Unstated -> "unstated"

-- | A word a model wrote, without the markdown and punctuation around it: @**Major**,@ is @Major@.
bareWord :: Text -> Text
bareWord = Text.dropAround (not . isAlphaNum)

-- | A review round of one PR, from 1. Built by 'roundFrom' and 'parseRound' alone.
newtype Round = Round Natural
    deriving stock (Eq, Ord, Show)

roundFrom :: Natural -> Maybe Round
roundFrom = fmap Round . positive

firstRound :: Round
firstRound = Round 1

nextRound :: Round -> Round
nextRound (Round n) = Round (n + 1)

roundNumber :: Round -> Natural
roundNumber (Round n) = n

roundText :: Round -> Text
roundText = tshow . roundNumber

parseRound :: Text -> Maybe Round
parseRound = fmap Round . parsePositive

-- | A finding's number within its reviewer's findings of one round, from 1.
newtype FindingNo = FindingNo Natural
    deriving stock (Eq, Ord, Show)

findingNoFrom :: Natural -> Maybe FindingNo
findingNoFrom = fmap FindingNo . positive

findingNoText :: FindingNo -> Text
findingNoText (FindingNo n) = tshow n

parseFindingNo :: Text -> Maybe FindingNo
parseFindingNo = fmap FindingNo . parsePositive

-- | The numbers past all these, ascending from one past the highest: from 1 when none is.
findingNosPast :: [FindingNo] -> [FindingNo]
findingNosPast taken = map FindingNo [highest ..]
  where
    FindingNo highest = findingNoPast taken

-- | One past the highest of these numbers: 1 when none is.
findingNoPast :: [FindingNo] -> FindingNo
findingNoPast taken = FindingNo (1 + maximum (0 : [n | FindingNo n <- taken]))

{- | A line of a file, from 1, as a unified diff's @+start@ counts it. A
finding's line is on the diff's new (right) side; a verdict's evidence may
sit on the base side, in a file the diff deleted.
-}
newtype Line = Line Natural
    deriving stock (Eq, Ord, Show)

lineFrom :: Natural -> Maybe Line
lineFrom = fmap Line . positive

lineNumber :: Line -> Natural
lineNumber (Line n) = n

lineText :: Line -> Text
lineText = tshow . lineNumber

parseLine :: Text -> Maybe Line
parseLine = fmap Line . parsePositive

positive :: Natural -> Maybe Natural
positive n
    | n > 0 = Just n
    | otherwise = Nothing

{- | A file's path in the repository, as a reviewer writes it. No space, so a
hand-back line splits on spaces, and no colon, so @path:line@ reads one way.
No backtick and no @<@, so a path in the posted review's code span can
neither end the span nor open raw HTML that folds or hides the summary.
A path with any of these is rare enough to refuse.
-}
newtype Path = Path Text
    deriving stock (Eq, Ord, Show)

pathText :: Path -> Text
pathText (Path text) = text

parsePath :: Text -> Maybe Path
parsePath raw
    | Text.null raw || Text.any unfit raw = Nothing
    | otherwise = Just (Path raw)
  where
    unfit c = isSpace c || breaksLine c || c `elem` [':', '`', '<']

{- | A path an agent types, relative to the repository's root. Refused with an
empty segment (a leading @/@ or @//@), a @.@ or a @..@ one, or what
'parsePath' refuses.
-}
pathFromTop :: Text -> Maybe Path
pathFromTop raw
    | any (`elem` ["", ".", ".."]) (Text.splitOn "/" raw) = Nothing
    | otherwise = parsePath raw

{- | A path at a commit as git reads it: no file there, or a file and its
lines, as an editor numbers them: a last line with no newline counts, an
empty file has none.
-}
data FileAt = Absent | Present [Text]
    deriving stock (Eq, Show)

-- | How many lines a file holds: a last line with no newline counts, an empty file has none.
newtype LineCount = LineCount Natural
    deriving stock (Eq, Ord, Show)

{- | The text of a line among a file's lines, or nothing past the end. It
counts in 'Natural', as an 'Int' would wrap a line past 2^64 to a small one.
-}
lineAt :: Line -> [Text] -> Maybe Text
lineAt (Line line) = listToMaybe . genericDrop (line - 1)

{- | The lines from a start to an end, both in: one line when the two are the
same, as a SARIF region and a GitHub review comment's optional @start_line@
model it. Built by 'spanning' and 'oneLine' alone, so the start is never
past the end.
-}
data Lines = Lines Line Line
    deriving stock (Eq, Show)

-- | The lines between these two, in either order.
spanning :: Line -> Line -> Lines
spanning a b = Lines (min a b) (max a b)

oneLine :: Line -> Lines
oneLine line = Lines line line

linesStart :: Lines -> Line
linesStart (Lines start _) = start

linesEnd :: Lines -> Line
linesEnd (Lines _ end) = end

-- | The end line when the lines are more than one, else nothing.
rangeEnd :: Lines -> Maybe Line
rangeEnd (Lines start end)
    | start < end = Just end
    | otherwise = Nothing

-- | @N@, or @N-M@ for more than one line, with an ASCII hyphen as GNU's error format writes it.
linesText :: Lines -> Text
linesText lines' =
    lineText (linesStart lines') <> foldMap (("-" <>) . lineText) (rangeEnd lines')

-- | Where a finding sits: a whole file, or lines of it.
data Location = InFile Path | AtLines Path Lines
    deriving stock (Eq, Show)

-- | One line of a file.
atLine :: Path -> Line -> Location
atLine path = AtLines path . oneLine

-- | @path@, @path:line@ or @path:start-end@.
locationText :: Location -> Text
locationText = \case
    InFile path -> pathText path
    AtLines path lines' -> pathText path <> ":" <> linesText lines'

-- | The file a finding sits in, whether at lines or not.
locationPath :: Location -> Path
locationPath = \case
    InFile path -> path
    AtLines path _ -> path

{- | Strict, as the log stores a location: @path@ or @path:line@, one line.
'readLocation' reads what a reviewer writes.
-}
parseLocation :: Text -> Maybe Location
parseLocation raw = case Text.breakOnEnd ":" raw of
    ("", _) -> InFile <$> parsePath raw
    (pathColon, line) -> atLine <$> parsePath (Text.dropEnd 1 pathColon) <*> parseLine line

{- | Lenient, as reviewers cite a place ('readPlace'), any words after a line
it reads left out. A path with lines it cannot read, @path:0@ or @path:x@,
still reads as the whole file, so a finding is never lost to its lines: only
text with no path reads as nothing.
-}
readLocation :: Text -> Maybe Location
readLocation raw = case readPlace null (Text.words raw) of
    Just (at@(AtLines _ _), _, _) -> Just at
    Just (at@(InFile _), _, []) -> Just at
    Just (InFile _, _, _ : _) -> citedPlace raw
    Nothing -> citedPlace raw

-- | How a place read.
data PlaceRead
    = -- | In a form 'citedPlace' takes.
      PlaceAsWritten
    | {- | Only once its slips were read past ('slippedPlace'), or its lines were
      moved from the diff file's to the source's, the words as written.
      -}
      PlaceSlipped Text
    | -- | As its whole file, though lines were written: none could be read, the words as written.
      LinesUnread Text
    deriving stock (Eq, Show)

{- | The place a line's words open with, and the words after it, given
whether a place may end before these words. A form a title may open with
too, @path L2 cache@ or @path: 3 callers@, gives a line only where it does.
-}
readPlace :: ([Text] -> Bool) -> [Text] -> Maybe (Location, PlaceRead, [Text])
readPlace endsBefore words' = case words' of
    [] -> Nothing
    first : after -> do
        (location, rest) <-
            slippedPlace endsBefore first after <|> ((,after) <$> wholeFile first)
        let written = Text.unwords (take (length words' - length rest) words')
        pure (location, howRead first written location, rest)
  where
    howRead first written location = case location of
        InFile _
            | linesWritten first -> LinesUnread written
            | otherwise -> asCited written location
        AtLines _ _ -> asCited written location
    asCited written location
        | citedPlace written == Just location = PlaceAsWritten
        | otherwise = PlaceSlipped written
    linesWritten first =
        or
            [ Text.any
                isAlphaNum
                (Text.drop (Text.length mark) (snd (Text.breakOn mark (unwrapped first))))
            | mark <- [":", "#L"]
            ]
    wholeFile = citedPlace . unwrapped . fst . Text.breakOn ":" . unwrapped

{- | A place with lines, a reviewer's slips read past, given its first word
and the words after it. Beside the forms 'citedPlace' takes:

* a column, @path:12:5@ or @path:12-15:3@, as compilers print one. Past a
  start with a column, an end with none is a column too: @path:12:5-9@;
* an @L@ before a line, @path:L12-L15@ or @path:l12@;
* a list, @path:12,15@: its first item;
* parentheses, @path(12,5)@, as MSBuild prints a line and its column;
* the line in words, @path line 12@, @path at line 12@, @path (lines 12-15)@;
* the line as a word of its own, @path (L12)@, and @path: 12@, @path L12@
  or @path 12@ where the place ends;
* a range with spaces or dots, @path:12 - 15@, @path:12 to 15@, @path:12..15@;
* markdown, quotes or brackets around the place or a part of it
  ('unwrapped'), and punctuation after the line.

The whole word must read, so a name such as @v1:2/x@ gives no line.
-}
slippedPlace :: ([Text] -> Bool) -> Text -> [Text] -> Maybe (Location, [Text])
slippedPlace endsBefore first after = glued <|> spoken
  where
    bare = unwrapped first
    (file, colonLines) = Text.drop 1 <$> Text.breakOn ":" bare
    glued = do
        (path, lines') <-
            at (file, colonLines)
                <|> at (Bifunctor.first (Text.dropEnd 2) (Text.breakOnEnd "#L" bare))
                <|> at (Bifunctor.first (Text.dropEnd 1) (Text.breakOnEnd "(" bare))
        pure (Bifunctor.first (AtLines path) (ranged endsRange lines' after))
      where
        endsRange end rest = endsBefore rest || (opens first && closes end)
    at (written, lines') = (,) <$> pathOf written <*> citedLines lines'
    spoken = do
        path <- pathOf file
        Bifunctor.first (AtLines path)
            <$> spokenLines
                endsBefore
                (opens first)
                (Text.any (== ':') first)
                ([colonLines | not (Text.null colonLines)] <> after)
    pathOf = parsePath . unwrapped

-- | The lines a place's words after its path give ('slippedPlace'), and the words after them.
spokenLines ::
    ([Text] -> Bool) ->
    -- | Whether a bracket opened before the path.
    Bool ->
    -- | Whether a colon follows the path.
    Bool ->
    [Text] ->
    Maybe (Lines, [Text])
spokenLines endsBefore opened colon said = keyed (dropPreposition said) <|> alone said
  where
    dropPreposition = \case
        preposition : more | lowered preposition `elem` ["at", "on"] -> more
        words' -> words'
    keyed = \case
        keyword : written : rest
            | lowered keyword `elem` ["line", "lines"] ->
                let endsRange end rest' =
                        lowered keyword == "lines"
                            || endsBefore rest'
                            || ((opened || opens keyword) && closes end)
                 in (\lines' -> ranged endsRange lines' rest) <$> citedLines (unopened written)
        _ -> Nothing
    alone = \case
        written : more -> do
            lines' <- citedLines (unopened written)
            let bracketed end = (opened || opens written) && closes end
                (read', rest) = ranged (\end rest' -> endsBefore rest' || bracketed end) lines' more
                lettered = Text.toLower (Text.take 1 (unopened written)) == "l"
                marked = colon || lettered || bracketed written
            guard
                ( (lettered && bracketed written)
                    || (endsBefore rest && (marked || not (null rest)))
                )
            pure (read', rest)
        [] -> Nothing
    lowered = Text.toLower . bareWord
    unopened = Text.dropWhile (\c -> markup c || isJust (closerFor c))

{- | One line made a range by the words after it, @- 15@ or @to 15@, where the
range rises and may end at that word before the rest. So a title's count,
@path:12 - 3 callers break@, is no end.
-}
ranged :: (Text -> [Text] -> Bool) -> Lines -> [Text] -> (Lines, [Text])
ranged endsRange lines' = \case
    joint : written : rest
        | joint `elem` ["-", "–", "to"]
        , Nothing <- rangeEnd lines'
        , Just end <- linesEnd <$> citedLines written
        , end > linesStart lines'
        , endsRange written rest ->
            (spanning (linesStart lines') end, rest)
    words' -> (lines', words')

{- | The word without the markdown, quotes and brackets around it, and a comma
or colon after it: @(path:12)@, @"path"@, @[path:12](url)@ as its text. An
opening bracket goes when nothing but punctuation follows its partner, or it
has none, so a path's own stay: @(auth)/a.ts@, @[slug].tsx@.
-}
unwrapped :: Text -> Text
unwrapped raw = case Text.uncons bare of
    Just (open, inner)
        | Just close <- closerFor open -> case partnerIn open close inner of
            Nothing -> unwrapped inner
            Just (inside, outside)
                | not (Text.any isAlphaNum outside) || link open outside -> unwrapped inside
                | otherwise -> bare
    _ -> bare
  where
    bare =
        Text.dropWhile
            markup
            (Text.dropWhileEnd (\c -> markup c || c `elem` [',', ':']) raw)
    link open outside = open == '[' && "(" `Text.isPrefixOf` outside

-- | The text before and after the bracket that closes one opened just before the text.
partnerIn :: Char -> Char -> Text -> Maybe (Text, Text)
partnerIn open close inner =
    (\at -> Text.drop 1 <$> Text.splitAt at inner)
        <$> elemIndex 0 (drop 1 (scanl depth (1 :: Int) (Text.unpack inner)))
  where
    depth level c
        | c == open = level + 1
        | c == close = level - 1
        | otherwise = level

closerFor :: Char -> Maybe Char
closerFor = (`lookup` brackets)

brackets :: [(Char, Char)]
brackets = [('(', ')'), ('[', ']'), ('<', '>')]

-- | Whether a word opens a bracket, or closes one.
opens, closes :: Text -> Bool
opens = Text.any (`elem` map fst brackets)
closes = Text.any (`elem` map snd brackets)

-- | Markdown and quotes around a place.
markup :: Char -> Bool
markup = (`elem` ("`*\"'\x2018\x2019\x201C\x201D" :: String))

-- | The lines a place's slipped line part means ('slippedPlace').
citedLines :: Text -> Maybe Lines
citedLines raw = case traverse lineAndColumn (Text.split rangeDash dashed) of
    Just [(line, _)] -> Just (oneLine line)
    Just [(line, Column), (_, NoColumn)] -> Just (oneLine line)
    Just [(start, _), (end, _)] -> Just (spanning start end)
    _ -> Nothing
  where
    dashed = Text.replace ".." "-" item
    item = Text.dropWhileEnd closing (Text.takeWhile (`notElem` [',', ';']) raw)
    closing c = not (isAlphaNum c) && c /= '/'

data Column = NoColumn | Column

-- | @12@, @L12@, @l12@, @12:5@, or @L12C5@ as GitHub's permalinks write a column.
lineAndColumn :: Text -> Maybe (Line, Column)
lineAndColumn raw = (,) <$> parseLine digits <*> column
  where
    (digits, rest) =
        Text.span
            isDigit
            (fromMaybe raw (Text.stripPrefix "L" raw <|> Text.stripPrefix "l" raw))
    column = case Text.uncons rest of
        Nothing -> Just NoColumn
        Just (mark, n)
            | mark `elem` [':', 'C'], not (Text.null n), Text.all isDigit n -> Just Column
            | otherwise -> Nothing

{- | @path@, @path:N@, @path:N-M@, @path:N–M@ (an en dash), GitHub's
@path#LN@ and @path#LN-LM@, in backticks or not, the ends in either order.
Lines it cannot read leave the whole file.
-}
citedPlace :: Text -> Maybe Location
citedPlace raw = case Text.breakOn ":" bare of
    (written, "") -> anchored written
    (written, colonLines) -> do
        path <- parsePath written
        pure (maybe (InFile path) (AtLines path) (readLines (Text.drop 1 colonLines)))
  where
    bare = Text.dropAround (== '`') (Text.strip raw)
    -- A @#@ is legal in a path, so only lines GitHub's way after it split one off.
    anchored written = case Text.breakOnEnd "#L" written of
        ("", _) -> InFile <$> parsePath written
        (pathAnchor, anchor) -> case readLines (Text.replace "-L" "-" anchor) of
            Just lines' -> (`AtLines` lines') <$> parsePath (Text.dropEnd 2 pathAnchor)
            Nothing -> InFile <$> parsePath written

-- | @N@, or two ends joined by a hyphen or an en dash, in either order.
readLines :: Text -> Maybe Lines
readLines raw = case Text.split rangeDash raw of
    [one] -> oneLine <$> parseLine one
    [a, b] -> spanning <$> parseLine a <*> parseLine b
    _ -> Nothing

-- | A hyphen or an en dash.
rangeDash :: Char -> Bool
rangeDash = (`elem` ['-', '–'])

{- | A finding's id across the whole review: the round it was raised in, its
reviewer and its number there. Spelled @<round>.<reviewer>.<n>@, @2.blockers.1@.
-}
data FindingId = FindingId {round :: Round, reviewer :: ReviewerId, n :: FindingNo}
    deriving stock (Eq, Ord, Show)

findingIdText :: FindingId -> Text
findingIdText fid =
    Text.intercalate
        "."
        [roundText fid.round, reviewerIdText fid.reviewer, findingNoText fid.n]

-- | A reviewer's id holds no dot, so the parts split one way.
parseFindingId :: Text -> Maybe FindingId
parseFindingId raw = case Text.splitOn "." raw of
    [r, slot, k] -> FindingId <$> parseRound r <*> parseReviewerId slot <*> parseFindingNo k
    _ -> Nothing

{- | A concern's id across the whole review: the round its hand-back came
in, its reviewer, and its number among that reviewer's concerns there.
Spelled @<round>.<reviewer>.c<k>@, @1.blockers.c1@: the @c@ keeps it apart
from a 'FindingId'.
-}
data ConcernId = ConcernId {round :: Round, reviewer :: ReviewerId, n :: FindingNo}
    deriving stock (Eq, Ord, Show)

concernIdText :: ConcernId -> Text
concernIdText cid =
    Text.intercalate
        "."
        [roundText cid.round, reviewerIdText cid.reviewer, "c" <> findingNoText cid.n]

parseConcernId :: Text -> Maybe ConcernId
parseConcernId raw = case Text.splitOn "." raw of
    [r, slot, k] ->
        ConcernId
            <$> parseRound r
            <*> parseReviewerId slot
            <*> (Text.stripPrefix "c" k >>= parseFindingNo)
    _ -> Nothing

-- | What the lead decides before a review settles: a finding, or a reviewer's concern.
data Undecided = OnFinding FindingId | OnConcern ConcernId
    deriving stock (Eq, Show)

undecidedText :: Undecided -> Text
undecidedText = \case
    OnFinding fid -> findingIdText fid
    OnConcern cid -> concernIdText cid

parseUndecided :: Text -> Maybe Undecided
parseUndecided raw =
    OnFinding <$> parseFindingId raw <|> OnConcern <$> parseConcernId raw

-- | Whether a finding was raised in the round under review or an earlier one.
data Origin = ThisRound | Earlier Round
    deriving stock (Eq, Show)

-- | Derived from the id, so it cannot contradict it. The id's round is never past the current one.
origin :: Round -> FindingId -> Origin
origin current fid
    | fid.round == current = ThisRound
    | otherwise = Earlier fid.round

{- | One problem a reviewer raised, with the severity the reviewer gave it.
Keyed by @i@: the @F<k>@ local to a reviewer's hand-back, or the stored
'FindingId' the kernel gives it in its place.
-}
data Finding i = Finding
    { id :: i
    , location :: Location
    , severity :: Severity
    , title :: NonBlank
    , why :: NonBlank
    , fix :: NonBlank
    , exposure :: Stated
    }
    deriving stock (Eq, Show, Functor)

-- | The reviewer, its lane or group, that raised the finding.
lane :: Finding FindingId -> ReviewerId
lane finding = finding.id.reviewer

{- | The lead's call on one finding, this round's or earlier: kept with a
severity it may change and the kind of problem it is, or dropped.
-}
data Decision = Kept Severity Category | Dropped DropReason
    deriving stock (Eq, Show)

-- | A 'Decision''s case alone, without its data.
data DecisionCase = KeptCase | DroppedCase
    deriving stock (Eq, Show, Enum, Bounded)

decisionCase :: Decision -> DecisionCase
decisionCase = \case
    Kept _ _ -> KeptCase
    Dropped _ -> DroppedCase

-- | As the log's and the store's @decision@ spell it: @kept@.
decisionCaseText :: DecisionCase -> Text
decisionCaseText = \case
    KeptCase -> "kept"
    DroppedCase -> "dropped"

{- | Why a finding is dropped: a new finding the lead discards, or an earlier
thread fixed since or refuted by the author's reply.
-}
data DropReason = Discarded Discard | Fixed | Refuted
    deriving stock (Eq, Show)

{- | A finding or concern set aside: a reason from a closed list, and a note
the lead may add in its own words. The lead sets it aside, or the kernel,
with no note, a pr-review's finding outside the diff
('State.Review.Log.outsideDiff').
-}
data Discard = Discard {reason :: DiscardReason, note :: Maybe NonBlank}
    deriving stock (Eq, Show)

-- | Why a finding raised this round is discarded, with its evidence.
data DiscardReason
    = -- | Another finding, which the lead keeps, says the same.
      Duplicate FindingId
    | -- | This line, at the reviewed head, shows the finding wrong.
      FalsePositive Path Line
    | -- | The finding is about code the diff does not change: the lead's judgement, or the kernel's by its location.
      OutsideDiff
    | -- | A competent engineer would argue it, for this reason.
      Disputed NonBlank
    deriving stock (Eq, Show)

{- | A 'DropReason''s case alone, without its data. Its order is the order
reports list the counts in; the store's CHECK, the CLI's choices and the
parse derive from it.
-}
data DropReasonCase
    = DuplicateCase
    | FalsePositiveCase
    | OutsideDiffCase
    | DisputedCase
    | FixedCase
    | RefutedCase
    deriving stock (Eq, Ord, Show, Enum, Bounded)

dropReasonCase :: DropReason -> DropReasonCase
dropReasonCase = \case
    Discarded discard -> discardReasonCase discard.reason
    Fixed -> FixedCase
    Refuted -> RefutedCase

discardReasonCase :: DiscardReason -> DropReasonCase
discardReasonCase = \case
    Duplicate _ -> DuplicateCase
    FalsePositive _ _ -> FalsePositiveCase
    OutsideDiff -> OutsideDiffCase
    Disputed _ -> DisputedCase

-- | Whether a decision drops its finding as outside the diff, whoever decided it.
dropsOutside :: Decision -> Bool
dropsOutside = \case
    Kept _ _ -> False
    Dropped reason -> dropReasonCase reason == OutsideDiffCase

{- | Whether a drop reason discards a finding raised this round, or a
concern: a 'Discard''s, as 'discardReasonCase' gives. Fixed and refuted say
a thread changed since it was raised, so only an earlier round's finding
takes them.
-}
discarding :: DropReasonCase -> Bool
discarding = \case
    DuplicateCase -> True
    FalsePositiveCase -> True
    OutsideDiffCase -> True
    DisputedCase -> True
    FixedCase -> False
    RefutedCase -> False

-- | As the CLI, the log, the store and SARIF properties spell it: @false_positive@.
dropReasonCaseText :: DropReasonCase -> Text
dropReasonCaseText = \case
    DuplicateCase -> "duplicate"
    FalsePositiveCase -> "false_positive"
    OutsideDiffCase -> "outside_diff"
    DisputedCase -> "disputed"
    FixedCase -> "fixed"
    RefutedCase -> "refuted"

-- | As a person reads it, in a review's counts: @False positive@.
dropReasonCaseLabel :: DropReasonCase -> Text
dropReasonCaseLabel = \case
    DuplicateCase -> "Duplicate"
    FalsePositiveCase -> "False positive"
    OutsideDiffCase -> "Outside the diff"
    DisputedCase -> "Disputed"
    FixedCase -> "Fixed"
    RefutedCase -> "Refuted"

{- | The lead's call on a finding raised this round: nothing has changed
since it was raised, so it cannot be fixed or refuted.
-}
data NewDecision = KeepNew Severity Category | Reject Discard
    deriving stock (Eq, Show)

newDecision :: NewDecision -> Decision
newDecision = \case
    KeepNew severity category -> Kept severity category
    Reject discard -> Dropped (Discarded discard)

-- | The decision as one on a finding raised this round, unless it says fixed or refuted.
parseNewDecision :: Decision -> Maybe NewDecision
parseNewDecision = \case
    Kept severity category -> Just (KeepNew severity category)
    Dropped (Discarded discard) -> Just (Reject discard)
    Dropped Fixed -> Nothing
    Dropped Refuted -> Nothing

{- | The kind of problem a kept finding is. A bug, a security hole or a data
integrity problem is proven ('Confirmed') or only reachable ('Potential').
-}
data Category
    = Bug Confidence
    | Security Confidence (Maybe CweId)
    | DataIntegrity Confidence
    | -- | The finding shows this requirement not met.
      Requirement RequirementId
    | Performance
    | Design
    | -- | The repo's written rule, by its file, that the code breaks.
      Rule Path
    | Tests
    | Other
    deriving stock (Eq, Show)

{- | 'Confirmed': an input traced, by reading the code, to a wrong result.
'Potential': the types or data model allow an input that can reach a
failure, under a stated assumption.
-}
data Confidence = Confirmed | Potential
    deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | A category's confidence: none for one that is not proven or reachable.
categoryConfidence :: Category -> Maybe Confidence
categoryConfidence = \case
    Bug confidence -> Just confidence
    Security confidence _ -> Just confidence
    DataIntegrity confidence -> Just confidence
    Requirement _ -> Nothing
    Performance -> Nothing
    Design -> Nothing
    Rule _ -> Nothing
    Tests -> Nothing
    Other -> Nothing

-- | The category once a verifier proved it: a Potential one is Confirmed, any other unchanged.
confirmed :: Category -> Category
confirmed = \case
    Bug _ -> Bug Confirmed
    Security _ cwe -> Security Confirmed cwe
    DataIntegrity _ -> DataIntegrity Confirmed
    Requirement requirement -> Requirement requirement
    Performance -> Performance
    Design -> Design
    Rule path -> Rule path
    Tests -> Tests
    Other -> Other

-- | As the CLI, the log and SARIF properties spell it: @potential@.
confidenceText :: Confidence -> Text
confidenceText = \case
    Confirmed -> "confirmed"
    Potential -> "potential"

{- | The exact word in any case, as the bar's Proof words read: @Potential@.
The log's decoder stays exact: the log spells it lowercase.
-}
parseConfidence :: Text -> Maybe Confidence
parseConfidence = parseByNameAnyCase confidenceText

-- | A CWE weakness by its number, from 1. Built by 'cweIdFrom' and 'parseCweId' alone.
newtype CweId = CweId Natural
    deriving stock (Eq, Ord, Show)

cweIdFrom :: Natural -> Maybe CweId
cweIdFrom = fmap CweId . positive

cweNumber :: CweId -> Natural
cweNumber (CweId n) = n

-- | As MITRE spells it: @CWE-79@.
cweIdText :: CweId -> Text
cweIdText (CweId n) = "CWE-" <> tshow n

parseCweId :: Text -> Maybe CweId
parseCweId raw = CweId <$> (Text.stripPrefix "CWE-" raw >>= parsePositive)

{- | A 'Category''s case alone, without its data. Ordered bugs before style:
within one severity, findings list in this order.
-}
data CategoryCase
    = BugCase
    | SecurityCase
    | DataIntegrityCase
    | RequirementCase
    | PerformanceCase
    | DesignCase
    | RuleCase
    | TestsCase
    | OtherCase
    deriving stock (Eq, Ord, Show, Enum, Bounded)

categoryCase :: Category -> CategoryCase
categoryCase = \case
    Bug _ -> BugCase
    Security _ _ -> SecurityCase
    DataIntegrity _ -> DataIntegrityCase
    Requirement _ -> RequirementCase
    Performance -> PerformanceCase
    Design -> DesignCase
    Rule _ -> RuleCase
    Tests -> TestsCase
    Other -> OtherCase

-- | As the CLI, the log, the store and SARIF properties spell it: @data_integrity@.
categoryCaseText :: CategoryCase -> Text
categoryCaseText = \case
    BugCase -> "bug"
    SecurityCase -> "security"
    DataIntegrityCase -> "data_integrity"
    RequirementCase -> "requirement"
    PerformanceCase -> "performance"
    DesignCase -> "design"
    RuleCase -> "rule"
    TestsCase -> "tests"
    OtherCase -> "other"

-- | As a comment's header shows it: @Data integrity@.
categoryLabel :: CategoryCase -> Text
categoryLabel = \case
    BugCase -> "Bug"
    SecurityCase -> "Security"
    DataIntegrityCase -> "Data integrity"
    RequirementCase -> "Requirement"
    PerformanceCase -> "Performance"
    DesignCase -> "Design"
    RuleCase -> "Rule"
    TestsCase -> "Tests"
    OtherCase -> "Other"

-- | The case whose label is exactly the text, so a posted header reads back.
parseCategoryLabel :: Text -> Maybe CategoryCase
parseCategoryLabel = parseByName categoryLabel

-- | What a finding's category puts at stake: the code's results, its cost, or its future changes.
data Group = Correctness | Efficiency | Evolvability
    deriving stock (Eq, Show, Enum, Bounded)

{- | Derived, never stored. Takes the case, not the 'Category' the design
names: only the case decides the group.
-}
group :: CategoryCase -> Group
group = \case
    BugCase -> Correctness
    SecurityCase -> Correctness
    DataIntegrityCase -> Correctness
    RequirementCase -> Correctness
    PerformanceCase -> Efficiency
    DesignCase -> Evolvability
    RuleCase -> Evolvability
    TestsCase -> Evolvability
    OtherCase -> Evolvability

{- | What the kept findings and the requirement verdicts say about merging,
best to worst. Joining takes the worse, and 'Mergeable' is the identity: no
finding, nothing blocks.
-}
data MergeVerdict = Mergeable | ChangesNeeded | DontMerge
    deriving stock (Eq, Ord, Show, Enum, Bounded)
    deriving (Semigroup, Monoid) via (Semigroup.Max MergeVerdict)

-- | What a kept severity says about merging, by whether it blocks ('blocking').
severityVerdict :: Severity -> MergeVerdict
severityVerdict severity = case blocking severity of
    Right BlockingBlocker -> DontMerge
    Right BlockingMajor -> ChangesNeeded
    Left NonBlockingMinor -> Mergeable
    Left NonBlockingNit -> Mergeable

{- | Only 'NotMet' blocks. 'Unverified' shows no defect: the reviewer could
not settle it and says what would, for the reader to weigh.
-}
judgementVerdict :: Judgement -> MergeVerdict
judgementVerdict = \case
    NotMet -> ChangesNeeded
    Met -> Mergeable
    Unverified -> Mergeable

-- | The worst verdict the kept severities and the requirement verdicts give.
mergeVerdict ::
    (Foldable t, Foldable u) => t Severity -> u Judgement -> MergeVerdict
mergeVerdict kept judged = foldMap severityVerdict kept <> foldMap judgementVerdict judged

{- | What the review says about merging: a verdict its data supports, or
none, with each way the review fell short of the data one needs. No data
never reads as clean.
-}
data Verdict = Judged MergeVerdict | Incomplete (NonEmpty Shortfall)
    deriving stock (Eq, Show)

-- | Judged from the kept severities and the requirement verdicts while the review falls short in no way.
verdictFrom :: [Shortfall] -> MergeVerdict -> Verdict
verdictFrom shortfalls judged = maybe (Judged judged) Incomplete (nonEmpty shortfalls)

-- | A way a review falls short of the data a verdict needs.
data Shortfall
    = -- | No plan step ran: an override went past it.
      NoPlan
    | -- | A reviewer's slot whose retries or successors are spent: its files stay unread.
      SlotFailed Slot
    | -- | A reviewer's slot no worker settled.
      SlotUnsettled Slot
    | -- | No diff was gathered: an override went past gather, so no file counts.
      NoDiff
    | -- | The reviewers read too few of the files to review.
      LowCoverage Coverage
    | -- | The run is not terminal: it stopped at this stage, so no verdict is final.
      NotTerminal Stage
    | {- | In a pr-review, the kept findings at Blocker or Major no verifier
      settled: a proof could have blocked the merge, so no verdict holds.
      -}
      UnsettledFindings (NonEmpty FindingId)
    deriving stock (Eq, Ord, Show)

{- | How many of the diff's files to review the reviewers read: none a
filter marked nor deleted, which no reviewer reads. A file the lead
deferred counts.
-}
data Coverage = Coverage {read :: Natural, total :: Natural}
    deriving stock (Eq, Ord, Show)

{- | The reviewers read at least 'coveragePercent' of the files to review.
A diff with none to review is read whole.
-}
enoughCoverage :: Coverage -> Bool
enoughCoverage coverage = 100 * coverage.read >= coveragePercent * coverage.total

-- | The share of the files to review, in percent, a verdict needs read.
coveragePercent :: Natural
coveragePercent = 70

-- | How far a review got before a part of it was posted, earliest first.
data Stage = Untriaged | Triaged | Verified
    deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | As the marker and the post plan spell it: @triaged@.
stageName :: Stage -> Text
stageName = \case
    Untriaged -> "untriaged"
    Triaged -> "triaged"
    Verified -> "verified"

parseStage :: Text -> Maybe Stage
parseStage = parseByName stageName

-- | Whether a posted review is the round's last word, or a stage on the way.
data Progress = InProgress Stage | Complete
    deriving stock (Eq, Show)

-- | As the marker spells it: a 'stageName', or @complete@.
progressName :: Progress -> Text
progressName = \case
    InProgress stage -> stageName stage
    Complete -> "complete"

parseProgress :: Text -> Maybe Progress
parseProgress = \case
    "complete" -> Just Complete
    raw -> InProgress <$> parseStage raw

{- | One part of a review posted in several: its number and the part count,
@1 <= number <= total@. Built by 'partIndex' and 'partIndices' alone.
-}
data PartIndex = PartIndex Natural Natural
    deriving stock (Eq, Show)

partIndex :: Natural -> Natural -> Maybe PartIndex
partIndex number total
    | 1 <= number && number <= total = Just (PartIndex number total)
    | otherwise = Nothing

-- | Each part with its place among them, @1/n@ to @n/n@, in order.
partIndices :: NonEmpty a -> NonEmpty (PartIndex, a)
partIndices parts = NonEmpty.zipWith placed (NonEmpty.iterate (+ 1) 1) parts
  where
    total = fromIntegral (length parts)
    placed number part = (PartIndex number total, part)

partNumber :: PartIndex -> Natural
partNumber (PartIndex number _) = number

partTotal :: PartIndex -> Natural
partTotal (PartIndex _ total) = total

-- | @2/3@.
partIndexText :: PartIndex -> Text
partIndexText (PartIndex number total) = tshow number <> "/" <> tshow total

parsePartIndex :: Text -> Maybe PartIndex
parsePartIndex raw = case Text.splitOn "/" raw of
    [number, total] -> do
        number' <- parsePositive number
        total' <- parsePositive total
        partIndex number' total'
    _ -> Nothing

{- | How many comments ending with a finding's marker of its round a part
posts, its review first: a part is whole only once that many are listed.
A part marker posted before parts counted them is 'Uncounted', and whole
with its review alone.
-}
data PartComments = Uncounted | Counted Natural
    deriving stock (Eq, Show)

{- | The tag that closes what a round posted, so a later round reads it back:
a finding, by its id, the round's summary, or one part of a review posted
in several, by the head it reviewed, how far the review got and its
comments. Each names the round that posted it. A finding's also carries its
'Exposure', so a later round clamps it as the reviewer stated it.
-}
data Marker
    = FindingMarker FindingId Round Stated
    | SummaryMarker Round
    | PartMarker Sha Round Progress PartIndex PartComments
    deriving stock (Eq, Show)

markerRound :: Marker -> Round
markerRound = \case
    FindingMarker _ posted _ -> posted
    SummaryMarker posted -> posted
    PartMarker _ posted _ _ _ -> posted

{- | The marker as an HTML comment: @<!-- review:F2.blockers.1 round:3 -->@,
@<!-- review:F2.blockers.1 round:3 exposure:stored -->@,
@<!-- review:summary round:3 -->@ or
@<!-- review:part sha:<sha> progress:triaged part:1/2 comments:4 round:3 -->@,
with no @exposure:@ when 'Unstated' and no @comments:@ when 'Uncounted'.
No part holds @--@ or @>@, so the comment is well formed.
-}
renderMarker :: Marker -> Text
renderMarker marker =
    "<!-- review:"
        <> subject
        <> " round:"
        <> roundText (markerRound marker)
        <> exposure
        <> " -->"
  where
    exposure = case marker of
        FindingMarker _ _ (Stated stated) -> exposureToken <> exposureName stated
        FindingMarker _ _ Unstated -> ""
        SummaryMarker _ -> ""
        PartMarker {} -> ""
    subject = case marker of
        FindingMarker fid _ _ -> "F" <> findingIdText fid
        SummaryMarker _ -> "summary"
        PartMarker sha _ progress index comments ->
            Text.unwords
                ( [ "part"
                  , "sha:" <> shaText sha
                  , "progress:" <> progressName progress
                  , "part:" <> partIndexText index
                  ]
                    <> case comments of
                        Uncounted -> []
                        Counted count -> ["comments:" <> tshow count]
                )

{- | The marker on a comment body's last line that is not blank, and nothing
else on it. A marker inside the reviewer's text above it is never read.
-}
parseMarker :: Text -> Maybe Marker
parseMarker body = case reverse (filter (not . Text.all isSpace) (Text.lines body)) of
    final : _ -> do
        inner <- Text.stripPrefix "<!-- review:" final >>= Text.stripSuffix " -->"
        case Text.splitOn " round:" inner of
            [subject, after] -> case Text.stripPrefix "F" subject of
                Just fid -> do
                    -- The exposure follows the round: split it off before reading the round.
                    let (posted, exposure) = Text.breakOn exposureToken after
                    FindingMarker
                        <$> parseFindingId fid
                        <*> parseRound posted
                        <*> pure (statedIn exposure)
                Nothing
                    | subject == "summary" -> SummaryMarker <$> parseRound after
                    | otherwise -> parseRound after >>= (`parsePart` subject)
            _ -> Nothing
    [] -> Nothing
  where
    -- Lenient: a marker posted before it carried one, or an unknown word, reads as 'Unstated'.
    statedIn exposure =
        maybe Unstated Stated (Text.stripPrefix exposureToken exposure >>= exposureOf)
    -- Split on single spaces, not 'Text.words': exactly the text 'renderMarker' writes.
    parsePart round' subject = case Text.splitOn " " subject of
        ["part", sha, progress, index] -> partOf sha progress index (Just Uncounted)
        ["part", sha, progress, index, comments] ->
            partOf
                sha
                progress
                index
                (Counted <$> (Text.stripPrefix "comments:" comments >>= parseCount))
        _ -> Nothing
      where
        partOf sha progress index comments =
            PartMarker
                <$> (Text.stripPrefix "sha:" sha >>= parseSha)
                <*> pure round'
                <*> (Text.stripPrefix "progress:" progress >>= parseProgress)
                <*> (Text.stripPrefix "part:" index >>= parsePartIndex)
                <*> comments
        -- A count from 0, one spelling each, as 'tshow' prints it.
        parseCount = \case
            "0" -> Just 0
            raw -> parsePositive raw

-- | What precedes a finding marker's 'Exposure', after its round.
exposureToken :: Text
exposureToken = " exposure:"

{- | A finding's identity across rounds, for a tool that tracks it from one
report to the next: the same file, rule and title give the same print,
whatever its id, round, line, severity, why or fix. Recipe v1, frozen: the
SHA-256 of the UTF-8 bytes of the path, the 'ruleText' and the title
(case-folded, trimmed, inner whitespace one space), joined by NUL. A change
to the recipe is a new version. The title is not NFC-normalised.
-}
newtype Fingerprint = Fingerprint Sha256
    deriving stock (Eq, Show)

-- | 64 lowercase hex digits.
fingerprintText :: Fingerprint -> Text
fingerprintText (Fingerprint digest) = sha256Text digest

fingerprint :: Finding FindingId -> Fingerprint
fingerprint finding =
    Fingerprint
        ( sha256Of
            ( Text.encodeUtf8
                ( Text.intercalate
                    "\NUL"
                    [ pathText (locationPath finding.location)
                    , ruleText (lane finding)
                    , titleKeyText (titleKey finding.title)
                    ]
                )
            )
        )

{- | A title as two findings compare it: case-folded, trimmed, inner
whitespace one space. No Unicode normalisation: 'fingerprint' hashes this
text, and its recipe v1 is frozen byte for byte.
-}
newtype TitleKey = TitleKey Text
    deriving stock (Eq, Ord, Show)

titleKey :: NonBlank -> TitleKey
titleKey title = TitleKey (Text.unwords (Text.words (Text.toCaseFold (nonBlankText title))))

titleKeyText :: TitleKey -> Text
titleKeyText (TitleKey key) = key
