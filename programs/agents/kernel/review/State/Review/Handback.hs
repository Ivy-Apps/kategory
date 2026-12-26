{- | The block a reviewer's hand-back carries between line 1 and its
trailers: the files it covered, its findings and its requirement verdicts.
'exampleBlock' shows the shape.
-}
module State.Review.Handback (
    ReviewBlock (..),
    BlockError (..),
    ReadFinding,
    ExposureRead (..),
    readFinding,
    asStated,
    foundFinding,
    foundRepairs,
    movedTo,
    Repair (..),
    RepairCase (..),
    repairCase,
    repairCaseText,
    Section (..),
    Concern (..),
    concernItems,
    omission,
    parseBlock,
    findingBlocks,
    keyLine,
    numberedHeader,
    renderBlockError,
    renderBlock,
    renderFinding,
    exampleBlock,
    VerdictBlock (..),
    ReadVerdict (..),
    VerdictRead (..),
    foundVerdict,
    verdictRepairs,
    VerdictError (..),
    parseVerdicts,
    renderVerdictLine,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard, mfilter, (<=<))
import Data.Bifunctor qualified as Bifunctor
import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.Either (partitionEithers)
import Data.Foldable (asum, toList)
import Data.List (find, inits, partition, tails)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import State.Category.Fuel (parseByName)
import State.Requirement.Id (
    RequirementId,
    firstId,
    nextAfter,
    parseRequirementId,
    requirementIdText,
 )
import State.Review.Finding (
    Exposure (..),
    Finding (..),
    FindingId,
    FindingNo,
    Line,
    Location (..),
    Path,
    PlaceRead (..),
    Severity (..),
    Stated (..),
    atLine,
    bareWord,
    exposureOf,
    exposureText,
    findingIdText,
    findingNoFrom,
    findingNoText,
    findingNosPast,
    lineFrom,
    linesStart,
    locationPath,
    locationText,
    parseFindingId,
    parseFindingNo,
    parseLocation,
    parsePath,
    parseSeverity,
    pathText,
    readLocation,
    readPlace,
    severityText,
 )
import State.Review.Verification (
    Evidence (..),
    FixVerdict (..),
    FixVerdictCase (..),
    Quote (..),
    Reach (..),
    Reason (..),
    Verification (..),
    VerificationCase (..),
    evidenceLocation,
    fixVerdictCase,
    fixVerdictCaseText,
    verificationCase,
    verificationCaseText,
 )
import State.Step.Artifact (
    Judgement (..),
    NonBlank,
    judgementLabel,
    knownNonBlank,
    nonBlankText,
    nonNone,
    parseNonBlank,
 )

{- | What one reviewer's hand-back says: the files it covered, its findings
keyed by their local @F<k>@, each beside what its Exposure read gave, and
a verdict with its reason on each requirement its slot lists. 'renderBlock'
writes a finding as read, so its text reads back with no repair.
-}
data ReviewBlock = ReviewBlock
    { coverage :: [Path]
    , findings :: [ReadFinding]
    , requirements :: Map RequirementId (Judgement, NonBlank)
    }
    deriving stock (Eq, Show)

{- | A finding as read, beside how its place read and what its @Exposure:@
key gave. Built by
'readFinding' or 'asStated' alone, so the finding's 'Stated' always derives
from that read: an unread word never sits beside a stated Exposure.
-}
data ReadFinding = ReadFinding (Finding FindingNo) PlaceRead ExposureRead
    deriving stock (Eq, Show)

-- | What a finding's @Exposure:@ key gave.
data ExposureRead
    = -- | No key below the header, nor one with a known word right after its place.
      ExposureAbsent
    | -- | A key whose value's first word names this Exposure.
      ExposureNamed Exposure
    | {- | A key whose value's first word names no 'Exposure', the value as
      written: the finding reads as 'Unstated', a 'Repair'.
      -}
      ExposureUnnamed Text
    deriving stock (Eq, Show)

-- | The finding, its Exposure set from the read.
readFinding :: Finding FindingNo -> PlaceRead -> ExposureRead -> ReadFinding
readFinding finding placed read' = ReadFinding finding {exposure = statedOf read'} placed read'
  where
    statedOf = \case
        ExposureAbsent -> Unstated
        ExposureNamed given -> Stated given
        ExposureUnnamed _ -> Unstated

-- | The finding as its Exposure says, read with no repair.
asStated :: Finding FindingNo -> ReadFinding
asStated finding = readFinding finding PlaceAsWritten $ case finding.exposure of
    Stated given -> ExposureNamed given
    Unstated -> ExposureAbsent

foundFinding :: ReadFinding -> Finding FindingNo
foundFinding (ReadFinding finding _ _) = finding

-- | The repairs reading the finding took.
foundRepairs :: ReadFinding -> [Repair]
foundRepairs (ReadFinding _ placed read') = placeRepairs <> exposureRepairs
  where
    placeRepairs = case placed of
        PlaceAsWritten -> []
        PlaceSlipped written -> [PlaceReread written]
        LinesUnread written -> [PlaceUnread written]
    exposureRepairs = case read' of
        ExposureAbsent -> []
        ExposureNamed _ -> []
        ExposureUnnamed written -> [ExposureUnread written]

{- | The read with its finding at the place its lines meant, one more slip of
its place: a 'Repair' keeps the place as written, or as read when it read
with no slip.
-}
movedTo :: Location -> ReadFinding -> ReadFinding
movedTo location (ReadFinding finding placed read') =
    readFinding finding {location} (PlaceSlipped written) read'
  where
    written = case placed of
        PlaceAsWritten -> locationText finding.location
        PlaceSlipped slipped -> slipped
        LinesUnread unread -> unread

-- | The read with its finding changed, its place's read and its Exposure kept.
onFinding ::
    (Finding FindingNo -> Finding FindingNo) -> ReadFinding -> ReadFinding
onFinding change (ReadFinding finding placed read') =
    readFinding (change finding) placed read'

{- | What the kernel changed to read a finding, which the finding keeps:
unlike a 'BlockError', nothing is left unread. The run logs each
("State.Run.Observation"'s @HandbackRepaired@).
-}
data Repair
    = -- | A finding's place that read only past its slips, the diff file's line numbers among them, as written.
      PlaceReread Text
    | -- | A finding's place whose lines did not read, as written: the finding takes the whole file.
      PlaceUnread Text
    | {- | An @Exposure:@ key whose word names no 'Exposure', as written: the
      finding reads as 'Unstated'.
      -}
      ExposureUnread Text
    | -- | A verifier's verdict line that read only once its syntax slips were repaired, as written.
      VerdictReread Text
    deriving stock (Eq, Show)

-- | A repair's case, its fields dropped.
data RepairCase
    = PlaceRereadCase
    | PlaceUnreadCase
    | ExposureUnreadCase
    | VerdictRereadCase
    deriving stock (Eq, Show, Enum, Bounded)

repairCase :: Repair -> RepairCase
repairCase = \case
    PlaceReread _ -> PlaceRereadCase
    PlaceUnread _ -> PlaceUnreadCase
    ExposureUnread _ -> ExposureUnreadCase
    VerdictReread _ -> VerdictRereadCase

-- | As the log spells it: a stable, low-cardinality code.
repairCaseText :: RepairCase -> Text
repairCaseText = \case
    PlaceRereadCase -> "place_reread"
    PlaceUnreadCase -> "place_unread"
    ExposureUnreadCase -> "exposure_unread"
    VerdictRereadCase -> "verdict_reread"

-- | What of a block does not read: each one the lead settles ('Concern').
data BlockError
    = MissingSection Section
    | -- | A line its section's grammar does not fit, kept as written.
      MalformedLine Section Text
    | -- | A line above every section, kept as written.
      StrayLine Text
    | {- | A finding header with no severity read, kept as written: its
      finding stays, Minor until the lead's triage sets its severity.
      -}
      UnratedFinding Text
    | RepeatedRequirement RequirementId
    | UnlistedRequirement RequirementId
    | MissingRequirements (Set RequirementId)
    deriving stock (Eq, Show)

data Section = Coverage | Findings | Requirements
    deriving stock (Eq, Show, Enum, Bounded)

{- | What a reviewer's hand-back says that the kernel did not read, one
item per error, for the lead to raise as findings or drop.
-}
newtype Concern = Concern (NonEmpty Text)
    deriving stock (Eq, Show)

concernItems :: Concern -> NonEmpty Text
concernItems (Concern items) = items

{- | The block in a reviewer's hand-back, below its line 1, given the diff's
files and the requirements the reviewer's slot lists, and each error in it.
Total: what does not read is an error beside the rest, never in place of
it, and every non-blank line but a heading or a code fence is read into the
block or kept, as written, in an error. It tolerates what reviewers write:

* A section heading, @## Coverage@, @## Findings@ or @## Requirements@,
  may come in any case and order, and once more to go on with its section.
* A code fence line, opening or closing, is skipped, and so are blank lines.
* A Coverage line may be a bulleted, backticked or cited path: @- src/a.ts@,
  @`src/a.ts`@, @src/a.ts:12@.
* A finding header may be a CommonMark bullet, @- F1@, @* F1@ or @+ F1@, or
  bold, @**F1**@.
* A finding's place reads leniently ('readPlace'): a line range, a GitHub
  anchor, backticks, or a path whose lines do not read. A slipped line,
  @src/a.ts:12:5@ or @src/a.ts (line 12)@, reads as that line, a 'Repair',
  and so is a line that does not read, @src/a.ts:x@.
* A finding bullet with no severity, title, why or @Fix:@ line is kept
  with a neutral stand-in for each ('findingOf'); with no severity, its
  header is an error too, so triage rates it. One with no path-like place
  is an error, kept as written.
* A key line, @Fix:@ or @Exposure:@, may come in bold and in any case, its
  separator @:@, @=@ or a spaced @-@ ('keyLine'). An @Exposure:@ line may
  sit unindented right under its header, or in the header right after the
  place. Its value's first word reads in any case, markdown around it
  dropped; any other word reads as 'Unstated', a 'Repair' beside the finding.
* A finding in a file @## Coverage@ does not list is kept, and a number
  given again is taken anew past the highest ('renumbered').
* A verdict's reason loses a dash, colon, period, comma or semicolon before
  it: @R1 Met - why@, @R1 Met: why@.
* A path loses git's @a/@ or @b/@ diff prefix, a @./@, or what stands
  before its one diff file, @/repo/src/a.ts@, unless the path as written is
  a diff file ('unprefixed').
* @none@, or no line at all, under Findings is a clean review.
* With no requirement listed, verdicts and @none@ under Requirements are
  ignored. With some listed, each must have its verdict, and no other may:
  a verdict given again or on an unlisted one is an error, the first
  listed verdict standing.
-}
parseBlock ::
    Set Path -> Set RequirementId -> Text -> (ReviewBlock, [BlockError])
parseBlock diffFiles listed raw =
    ( ReviewBlock {coverage, findings, requirements}
    , map StrayLine (filter (not . Text.null) preamble)
        <> [ MissingSection section
           | section <- [Coverage, Findings]
           , all ((/= section) . fst) sections
           ]
        <> coverageErrors
        <> findingErrors
        <> requirementErrors
    )
  where
    (preamble, sections) =
        sectioned . blockLines $ raw
    lines' section = concat [body | (at, body) <- sections, at == section]
    (coverageErrors, coverage) =
        partitionEithers . map coveragePath . filter (not . Text.null) . lines' $
            Coverage
    (findingErrors, written) =
        partitionEithers . diffFindings diffFiles (Set.fromList coverage) . lines' $
            Findings
    findings = renumbered written
    (requirements, requirementErrors) = requirementsIn listed (lines' Requirements)
    coveragePath line =
        maybe
            (Left (MalformedLine Coverage line))
            (Right . unprefixed diffFiles . locationPath)
            . readLocation
            . unbulleted
            . Text.stripStart
            $ line

-- | A block's lines, their trailing spaces dropped, but for a code fence's own.
blockLines :: Text -> [Text]
blockLines = filter (not . fence) . map Text.stripEnd . Text.lines

{- | The finding blocks the lead raises from a concern, as a reviewer writes
them under @## Findings@, given the diff's files, each place read as
'parseBlock' reads it. Strict, unlike 'parseBlock': refused, saying why,
unless every non-blank line but a code fence reads into a finding with its
severity, and one does at least. An Exposure word it does not know reads as
'Unstated' all the same.
-}
findingBlocks :: Set Path -> Text -> Either Text (NonEmpty (Finding FindingNo))
findingBlocks diffFiles raw =
    case partitionEithers . diffFindings diffFiles Set.empty . blockLines $ raw of
        ([], findings) ->
            maybe (Left noFinding) Right . nonEmpty . map foundFinding $ findings
        (errors, _) -> Left (Text.unwords (map renderBlockError errors))
  where
    noFinding =
        "no finding block, F<k> <path>:<line> <Severity> <title>, with its why and Fix: lines indented"

{- | The findings under a Findings section ('findingsIn'), each at the diff
file its path means ('unprefixed'), given the diff's files and the others
the block names.
-}
diffFindings ::
    Set Path -> Set Path -> [Text] -> [Either BlockError ReadFinding]
diffFindings diffFiles named =
    map (fmap (onFinding (\f -> f {location = inDiff f.location})))
        . findingsIn (Set.union diffFiles named)
  where
    inDiff = \case
        InFile file -> InFile (unprefixed diffFiles file)
        AtLines file lines' -> AtLines (unprefixed diffFiles file) lines'

{- | The lines above the first section heading, then each heading's section
with the lines under it, in order.
-}
sectioned :: [Text] -> ([Text], [(Section, [Text])])
sectioned = foldr step ([], [])
  where
    step line (below, sections) =
        case find (`heading` line) [minBound .. maxBound] of
            Just section -> ([], (section, below) : sections)
            Nothing -> (line : below, sections)

{- | The diff file a path as written means, the first that fits:

* the path itself, when it is a diff file;
* the path without a leading @./@, then without git's @a/@ or @b/@ diff
  prefix too, when that is a diff file;
* the one diff file the path ends in: @/repo/src/a.ts@ and @repo/src/a.ts@
  mean @src/a.ts@. A path that ends in two is ambiguous, and so is a
  relative one that ends in a top-level file: @docs/README.md@ is a real
  path of its own, not @README.md@;
* else the path with those leading parts dropped all the same.

Three traps: a file outside the diff whose path ends in a diff file's,
@packages/x/src/a.ts@ beside @src/a.ts@, reads as that one. A file under
a real top-level @a/@ or @b/@ directory that is not in the diff still loses
its first directory. And the prefixes git writes under
@diff.mnemonicPrefix@ (@i/@, @w/@, @c/@, @o/@) or a custom @diff.srcPrefix@
go only before a diff file.
-}
unprefixed :: Set Path -> Path -> Path
unprefixed diffFiles written
    | Just file <- find inDiff [written, dotless, stripped] = file
    | [file] <- filter inDiff endings = file
    | otherwise = stripped
  where
    inDiff = (`Set.member` diffFiles)
    raw = pathText written
    dotless = fromMaybe written (without "./" written)
    stripped = fromMaybe dotless (without "a/" dotless <|> without "b/" dotless)
    without prefix = parsePath <=< Text.stripPrefix prefix . pathText
    endings =
        [ file
        | ending <- drop 1 (map (Text.intercalate "/") (tails (Text.splitOn "/" raw)))
        , "/" `Text.isPrefixOf` raw || Text.any (== '/') ending
        , Just file <- [parsePath ending]
        ]

heading :: Section -> Text -> Bool
heading section line = Text.toLower line == Text.toLower (headingText section)

headingText :: Section -> Text
headingText = \case
    Coverage -> "## Coverage"
    Findings -> "## Findings"
    Requirements -> "## Requirements"

{- | The findings in order, each number a finding repeats taken anew from
past the highest written, so a slip in numbering loses no finding.
-}
renumbered :: [ReadFinding] -> [ReadFinding]
renumbered findings =
    [ maybe found (\no -> onFinding (\f -> f {id = no}) found) (Map.lookup at fresh)
    | (at, found) <- zip [0 :: Int ..] findings
    ]
  where
    nos = map ((.id) . foundFinding) findings
    seenBefore = zipWith Set.member nos (scanl (flip Set.insert) Set.empty nos)
    repeats = [at | (at, True) <- zip [0 ..] seenBefore]
    fresh = Map.fromList (zip repeats (findingNosPast nos))

{- | The lines under Findings, each with the blank or indented lines below
it: a finding bullet read as a finding beside its repairs, and its header
as written an error too when no severity reads in it; or else an error
keeping it as written. An @Exposure:@ line left unindented right under a
finding header belongs to that finding.
-}
findingsIn :: Set Path -> [Text] -> [Either BlockError ReadFinding]
findingsIn known = \case
    [] -> []
    line : rest
        | Text.null line -> findingsIn known rest
        | Nothing <- nonNone line -> findingsIn known rest
        | otherwise -> bullet <> findingsIn known after
      where
        header = findingHeader line
        (keyed, rest') = span (\l -> isJust header && isJust (exposureKey l)) rest
        (indentedBody, after) = span (\l -> Text.null l || indented l) rest'
        body = keyed <> indentedBody
        read' = do
            written <- header
            findingOf known written . filter (not . Text.null) . map Text.strip $ body
        bullet = case read' of
            Nothing -> [Left . MalformedLine Findings . Text.stripEnd . Text.unlines $ line : body]
            Just (finding, Rated) -> [Right finding]
            Just (finding, Unrated) -> [Right finding, Left (UnratedFinding line)]

-- | Whether a finding's header named its severity, or it took Minor for none.
data Rating = Rated | Unrated

-- | The header as @F<k> ...@ ('numberedHeader').
findingHeader :: Text -> Maybe Text
findingHeader = numberedHeader 'F'

{- | The header as @<letter><n> ...@, from @F1@, a CommonMark bullet (@- F1@,
@* F1@, @+ F1@) or bold (@**F1**@). The id may close with a mark, @F1.@
or @F1:@, kept in the header: a finding's id with one reads as no
number ('findingOf').
-}
numberedHeader :: Char -> Text -> Maybe Text
numberedHeader letter line = do
    let (k, afterK) = word (unbulleted line)
        header =
            maybe
                (unbulleted line)
                (<> afterK)
                (Text.stripPrefix "**" k >>= Text.stripSuffix "**")
    guard (numbered letter (idUnmarked header))
    pure header

-- | The line less the mark closing its first word: @C1. x@ reads as @C1 x@.
idUnmarked :: Text -> Text
idUnmarked line = case Text.breakOn " " line of
    (k, rest)
        | Just (front, mark) <- Text.unsnoc k
        , mark `elem` ['.', ':'] ->
            front <> rest
    _ -> line

-- | The line less a CommonMark bullet before it: @- @, @* @ or @+ @.
unbulleted :: Text -> Text
unbulleted line =
    maybe line Text.stripStart . asum . map (`Text.stripPrefix` line) $
        ["- ", "* ", "+ "]

{- | One finding from its header, @F<k> <place> <Severity> <title>@, and its
indented lines: the why, then the @Fix:@ line, beside what its Exposure
read gave. A further line goes on with the one above it. Only a header with
no path-like word reads as no finding: a part left out takes a neutral
stand-in triage corrects, so no finding is lost. The place is the first
path-like word ('pathLike'), with the words after it that give its line
('readPlace'). The severity is the word after it, a name or
a synonym ('severityAfterPlace'), else a severity name before it, else
Minor, 'Unrated'; the other words make the title, and a missing title is
the header as written; a missing why or fix says so. The Exposure is the
first an @Exposure:@ key names, in the header right after the place
('headerExposure') or on a line of its own ('exposureKey'); every such line
is dropped from the why and the fix.
-}
findingOf :: Set Path -> Text -> [Text] -> Maybe (ReadFinding, Rating)
findingOf known header body = do
    let (k, afterK) = word header
    no <- Text.stripPrefix "F" k >>= parseFindingNo
    (before, (location, placed), afterPlace) <-
        splitWhere (findingPlace known header) (Text.words afterK)
    let (inHeader, after) = headerExposure afterPlace
        ((severity, rating), titleWords) = case after of
            rated : rest | Just given <- severityAfterPlace rated -> ((given, Rated), before <> rest)
            _ -> case splitAtFirst severityWord before of
                Just (pre, given, post) -> ((given, Rated), pre <> post <> after)
                Nothing -> ((Minor, Unrated), before <> after)
    title <- parseNonBlank (Text.unwords titleWords) <|> parseNonBlank header
    pure
        ( readFinding
            Finding
                { id = no
                , location
                , severity
                , title
                , why = fromMaybe (knownNonBlank "The reviewer gave no why.") (joined whyLines)
                , fix =
                    fromMaybe (knownNonBlank "The reviewer gave no fix.") (joined =<< fixLines)
                , -- 'readFinding' sets it from the read.
                  exposure = Unstated
                }
            placed
            (exposureIn inHeader body)
        , rating
        )
  where
    unkeyed = filter (isNothing . exposureKey) body
    (whyLines, fixLines) = case splitAtFirst (keyLine "fix") unkeyed of
        Just (above, fixLine, more) -> (above, Just (fixLine : more))
        Nothing -> (unkeyed, Nothing)
    joined = parseNonBlank . Text.strip . Text.unwords

-- | The place a finding's header gives from the words given on, and the words past it.
findingPlace ::
    Set Path -> Text -> [Text] -> Maybe ((Location, PlaceRead), [Text])
findingPlace known header words' = do
    (location, placed, after) <- readPlace endsBefore words'
    guard (pathLike known (locationPath location))
    pure ((location, placed), after)
  where
    {- The finding's severity follows its place, so no title starts there. A
    header opening with its severity has none there: @F1 Major a.ts: 3 minor slips@. -}
    endsBefore rest = case snd (headerExposure rest) of
        [] -> True
        next : _ -> isJust (severityAfterPlace next) && not severityFirst
    severityFirst = any (isJust . severityWord) . take 1 . drop 1 . Text.words $ header

-- | The severity a word names, its markup dropped.
severityWord :: Text -> Maybe Severity
severityWord = parseSeverity . bareWord

-- | What a finding's Exposure read gave: the header's, else the first key line's below it.
exposureIn :: Maybe Exposure -> [Text] -> ExposureRead
exposureIn inHeader body = case (inHeader, mapMaybe exposureKey body) of
    (Just given, _) -> ExposureNamed given
    (Nothing, written : _) ->
        maybe (ExposureUnnamed written) (ExposureNamed . fst) (valueExposure written)
    (Nothing, []) -> ExposureAbsent

{- | The Exposure a header names with its key right after the place,
@F1 src/a.ts:42 Exposure: Stored Major ...@, and the words past its word.
Only there, and only a known word, so a title such as
@Data exposure: internal in logs@ keeps its words.
-}
headerExposure :: [Text] -> (Maybe Exposure, [Text])
headerExposure afterPlace =
    maybe
        (Nothing, afterPlace)
        (Bifunctor.first Just)
        (valueExposure =<< exposureKey (Text.unwords afterPlace))

{- | The Exposure a key's value names by its first word, and the words past
it: @Stored (the events table)@ reads as 'Stored'.
-}
valueExposure :: Text -> Maybe (Exposure, [Text])
valueExposure value = case Text.words value of
    named : rest -> (,rest) <$> exposureOf named
    [] -> Nothing

-- | The value of an @Exposure:@ key line ('keyLine').
exposureKey :: Text -> Maybe Text
exposureKey = keyLine "exposure"

{- | The value of a line under the key given, written in lowercase, as git
reads a trailer: the key in any case, then @:@ or @=@, or @-@ with a space
after it. A bullet, and markdown around the key, are dropped: @**Fix:** x@
and @- Fix - x@ give @x@. A word that only starts with the key gives none:
@Fix-ups@, @Exposure of the token@.
-}
keyLine :: Text -> Text -> Maybe Text
keyLine key line = do
    let (front, rest) = Text.splitAt (Text.length key) (unmarked (unbulleted (Text.strip line)))
    guard (Text.toLower front == key)
    value <- separated (Text.stripStart (unmarked rest))
    {- Bold closing right on the separator, @**Fix:** x@. A space first, @Fix: *x*@,
    opens the value's own markdown, so it stays, and so does a backtick. -}
    pure (Text.strip (Text.dropWhile (== '*') value))
  where
    unmarked = Text.dropWhile (`elem` ['*', '_', '`'])
    separated text = case Text.uncons text of
        Just (mark, value)
            | mark `elem` [':', '='] -> Just value
            | mark == '-', Just (next, _) <- Text.uncons value, isSpace next -> Just value
        _ -> Nothing

{- | The severity a reviewer wrote right after a finding's place: its name in
any case, or a synonym from the scales scanners rate by. Only there, so a
title opening with @None@ or @High@ keeps its word.
-}
severityAfterPlace :: Text -> Maybe Severity
severityAfterPlace written =
    parseSeverity bare <|> lookup (Text.toLower bare) synonyms
  where
    bare = bareWord written
    synonyms =
        [ ("critical", Blocker)
        , ("high", Major)
        , ("medium", Minor)
        , ("low", Nit)
        , ("info", Nit)
        , ("none", Nit)
        ]

{- | A path a reviewer meant as one: it holds a @/@ or a @.@ before its last
character, or names a diff or Coverage file, such as @Justfile@. A word
such as @Major@ or @Typo@ is none, nor is a sentence's last word, and nor is
one with no letter or digit, such as a title's @...@.
-}
pathLike :: Set Path -> Path -> Bool
pathLike known file =
    Set.member file known
        || ( Text.any isAlphaNum written
                && (Text.any (== '/') written || Text.any (== '.') (Text.dropEnd 1 written))
           )
  where
    written = pathText file

-- | The items before the first that reads, what it reads as, and the items after it.
splitAtFirst :: (a -> Maybe b) -> [a] -> Maybe ([a], b, [a])
splitAtFirst readItem = splitWhere $ \case
    [] -> Nothing
    item : rest -> (,rest) <$> readItem item

{- | 'splitAtFirst' for a read that may take several items: it is given the
items from each on, and gives those it leaves.
-}
splitWhere :: ([a] -> Maybe (b, [a])) -> [a] -> Maybe ([a], b, [a])
splitWhere readFront items =
    asum
        [ (\(read', after) -> (before, read', after)) <$> readFront from
        | (before, from) <- zip (inits items) (tails items)
        ]

{- | The first verdict on each listed id under Requirements, and an error
for each other line: one that is no verdict, a verdict given again or on an
unlisted id, and the listed ids left unjudged. With none listed, a verdict
or @none@ there is ignored.
-}
requirementsIn ::
    Set RequirementId ->
    [Text] ->
    (Map RequirementId (Judgement, NonBlank), [BlockError])
requirementsIn listed lines' =
    ( Map.fromListWith (\_ first -> first) onListed
    , errors
        <> [RepeatedRequirement rid | (rid, n) <- Map.toList counts, n > (1 :: Int)]
        <> map (UnlistedRequirement . fst) others
        <> [MissingRequirements missing | not (Set.null missing)]
    )
  where
    (errors, verdicts) = partitionEithers (map verdictOf (filter read' lines'))
    read' line =
        not (Text.null line)
            && (not (Set.null listed) || not (numbered 'R' line || isNothing (nonNone line)))
    (onListed, others) = partition ((`Set.member` listed) . fst) verdicts
    counts = Map.fromListWith (+) [(rid, 1) | (rid, _) <- onListed]
    missing = Set.difference listed (Map.keysSet counts)

-- | @R<n> Met|Not met|Unverified <why>@, the verdict in any case.
verdictOf :: Text -> Either BlockError (RequirementId, (Judgement, NonBlank))
verdictOf line = maybe (Left (MalformedLine Requirements line)) Right $ do
    requirement <- parseRequirementId rid
    (judgement, why) <-
        asum
            [ (judgement,) <$> afterLabel (judgementLabel judgement)
            | judgement <- [minBound .. maxBound]
            ]
    reason <-
        parseNonBlank (Text.dropWhile (\c -> isSpace c || c `elem` separators) why)
    pure (requirement, (judgement, reason))
  where
    (rid, afterId) = word line
    -- What reviewers put between the label and the reason: @Met - why@, @Met: why@, @Met. why@.
    separators = ['-', '–', '—', ':', '.', ',', ';'] :: [Char]
    -- The label in any case, then a space or a separator: @Met@ never reads as @Metric@.
    afterLabel label = case Text.splitAt (Text.length label) (Text.stripStart afterId) of
        (front, rest)
            | Text.toLower front == Text.toLower label
            , Just (next, _) <- Text.uncons rest
            , next == ' ' || next `elem` separators ->
                Just rest
        _ -> Nothing

-- | The first word, and the rest from the space after it.
word :: Text -> (Text, Text)
word = Text.breakOn " " . Text.stripStart

-- | An unindented line whose first word is the letter and a number: @F2@, @R10@.
numbered :: Char -> Text -> Bool
numbered letter line = case Text.uncons (fst (word line)) of
    Just (first, digits) ->
        not (indented line)
            && first == letter
            && not (Text.null digits)
            && Text.all isDigit digits
    Nothing -> False

indented :: Text -> Bool
indented = any (isSpace . fst) . Text.uncons

-- | A CommonMark code fence line, opening or closing: three backticks or tildes.
fence :: Text -> Bool
fence line = any (`Text.isPrefixOf` line) ["```", "~~~"]

-- | A part the block left out, as opposed to text it wrote that does not read.
omission :: BlockError -> Bool
omission = \case
    MissingSection _ -> True
    MissingRequirements _ -> True
    MalformedLine _ _ -> False
    StrayLine _ -> False
    UnratedFinding _ -> False
    RepeatedRequirement _ -> False
    UnlistedRequirement _ -> False

-- | One item of a 'Concern': what does not read, with the line as written.
renderBlockError :: BlockError -> Text
renderBlockError = \case
    MissingSection section -> "No " <> code (headingText section) <> " section."
    MalformedLine section line -> "Unread under " <> code (headingText section) <> ": " <> line
    StrayLine line -> "Unread above every section: " <> line
    UnratedFinding header ->
        "No severity read, the finding kept as Minor for triage to rate: " <> header
    RepeatedRequirement rid ->
        requirementIdText rid <> " has more than one verdict: the first counts."
    UnlistedRequirement rid ->
        "A verdict on " <> requirementIdText rid <> ", which the slot does not list."
    MissingRequirements missing ->
        "No verdict on "
            <> Text.intercalate ", " (map requirementIdText (Set.toList missing))
            <> "."
  where
    code text = "`" <> text <> "`"

{- | The block as 'parseBlock' reads it back, with no error. A clean review writes @none@; the Requirements section is left out when it
holds no verdict.
-}
renderBlock :: ReviewBlock -> Text
renderBlock block =
    Text.unlines
        ( headingText Coverage
            : map pathText block.coverage
                <> [headingText Findings]
                <> findingLines
                <> requirementLines
        )
  where
    findingLines = case block.findings of
        [] -> ["none"]
        findings -> foldMap (renderFinding localId . foundFinding) findings
    requirementLines
        | Map.null block.requirements = []
        | otherwise =
            headingText Requirements : map renderVerdict (Map.toList block.requirements)
    renderVerdict (rid, (judgement, why)) =
        Text.unwords [requirementIdText rid, judgementLabel judgement, nonBlankText why]

-- | A finding's number as its hand-back spells it: @F2@.
localId :: FindingNo -> Text
localId = ("F" <>) . findingNoText

{- | The header, its id as the given renderer spells it, then the Exposure
when one is stated, the why and the fix indented three spaces.
-}
renderFinding :: (i -> Text) -> Finding i -> [Text]
renderFinding idText finding =
    Text.unwords
        [ idText finding.id
        , locationText finding.location
        , severityText finding.severity
        , nonBlankText finding.title
        ]
        : ["   Exposure: " <> exposureText given | Stated given <- [finding.exposure]]
            <> [ "   " <> nonBlankText finding.why
               , "   Fix: " <> nonBlankText finding.fix
               ]

-- | A filled-in block, for the bar to paste as the shape a reviewer writes.
exampleBlock :: ReviewBlock
exampleBlock =
    ReviewBlock
        { coverage = [checked, other]
        , findings =
            [ asStated
                Finding
                    { id = known (findingNoFrom 1)
                    , location = atLine checked (known (lineFrom 42))
                    , severity = Major
                    , title = text "A blank name no longer falls back to the default"
                    , why =
                        text
                            "Confirmed: the new arm matches only a missing name, so a blank one reaches the last arm and throws."
                    , fix = text "Match a blank name in the fallback arm again."
                    , exposure = Stated Internal
                    }
            ]
        , requirements =
            Map.fromList
                [ (firstId, (Met, text "The command prints the new block."))
                ,
                    ( nextAfter firstId
                    , (NotMet, text "A blank name throws, where it should fall back.")
                    )
                ]
        }
  where
    checked = known (parsePath "src/name.ts")
    other = known (parsePath "src/name.test.ts")
    text = knownNonBlank
    known :: Maybe a -> a
    known = fromMaybe (error "the example block's parts parse")

{- | What a verifier's hand-back says below its line 1: a verdict per
finding it names beside how its line read, the first standing, and each
line that does not read.
-}
data VerdictBlock = VerdictBlock
    { verdicts :: Map FindingId ReadVerdict
    , errors :: [VerdictError]
    }
    deriving stock (Eq, Show)

-- | A verdict beside how its line read.
data ReadVerdict = ReadVerdict Verification VerdictRead
    deriving stock (Eq, Show)

-- | How a verdict's line read.
data VerdictRead
    = -- | In the grammar as written.
      AsWritten
    | -- | Only once its syntax slips ('normalised') or a reach place's were repaired, the line as written.
      Reread Text
    deriving stock (Eq, Show)

foundVerdict :: ReadVerdict -> Verification
foundVerdict (ReadVerdict verdict _) = verdict

-- | The repairs reading the verdict took.
verdictRepairs :: ReadVerdict -> [Repair]
verdictRepairs (ReadVerdict _ read') = case read' of
    AsWritten -> []
    Reread written -> [VerdictReread written]

-- | A line of a verifier's block that gives no verdict, kept as written.
data VerdictError
    = -- | A line naming a finding whose verdict does not fit the grammar.
      MalformedVerdict FindingId Text
    | -- | A second verdict on a finding: the first stands.
      RepeatedVerdict FindingId
    | -- | A line that names no finding.
      StrayVerdict Text
    deriving stock (Eq, Show)

{- | The verdicts in a verifier's block, one line per finding, its id first
in its text form ('findingIdText'). A line may be bulleted; blank and code
fence lines are skipped. The grammar ('renderVerdictLine' writes it):

> <id> proven <severity> at <path>:<line> "<quote>" [reach <location>...] fix kept
> <id> proven <severity> at <path>:<line> "<quote>" fix improved "<fix>"
> <id> proven <severity> at <path>:<line> "<quote>" fix dropped "<why>"
> <id> unproven "<reason>"
> <id> disproven "<reason>" at <path>:<line> "<quote>"

A quote may hold double quotes: it ends at the first @"@ whose rest reads.
A line the grammar does not fit is read once more with its syntax slips
repaired ('normalised'), and a verdict read so is 'Reread'. Only a read
verdict counts as a finding's first.

Line 1's text after its token word is read last, so a verdict below it
stands first; a verdict read there is 'Reread', as the grammar puts none
there. For a group of one finding, line 1's verdict with its id left out
or stood for by a place names that finding. A line below line 1 names one
only by its id: it may quote another place's verdict, as an echo of a
planted line in the code under review.
-}
parseVerdicts ::
    -- | The group's finding, when it has only one.
    Maybe FindingId ->
    -- | Line 1's text after its token word, empty where it has none.
    Text ->
    -- | The hand-back below line 1.
    Text ->
    VerdictBlock
parseVerdicts sole payload body =
    finish . foldl' add (VerdictBlock Map.empty []) $ belowLineOne <> lineOne
  where
    belowLineOne =
        map (BelowLineOne,) . unfenced . map (unbulleted . Text.strip) . Text.lines $
            body
    lineOne = [(OnLineOne, line) | let line = Text.strip payload, not (Text.null line)]
    finish block = block {errors = reverse block.errors}
    add block (at, line) = case verdictLine sole at line of
        Nothing -> failed (StrayVerdict line)
        Just (fid, _) | Map.member fid block.verdicts -> failed (RepeatedVerdict fid)
        Just (fid, Just verdict) -> block {verdicts = Map.insert fid (onLine at verdict) block.verdicts}
        Just (fid, Nothing) -> failed (MalformedVerdict fid line)
      where
        failed err = block {errors = err : block.errors}
        onLine = \case
            OnLineOne -> \(ReadVerdict verdict _) -> ReadVerdict verdict (Reread line)
            BelowLineOne -> id

-- | Where a verdict line stands, which says whether anything may stand for its id.
data VerdictAt = OnLineOne | BelowLineOne

-- | Each line that is neither blank nor a code fence's own.
unfenced :: [Text] -> [Text]
unfenced = filter (\line -> not (Text.null line || fence line))

{- | The finding a line names and its verdict if it reads: as written, else
once 'normalised'. A reread verdict counts only where the quotes it reads
are the ones its repair quoted, each a span of the line as written: so a
repair never reaches into a quote.
-}
verdictLine ::
    Maybe FindingId -> VerdictAt -> Text -> Maybe (FindingId, Maybe ReadVerdict)
verdictLine sole at line = case (asRead line, reread) of
    (Just (fid, Just (verdict, reach)), _) -> Just (fid, Just (ReadVerdict verdict (asReached reach)))
    (_, Just (fid, Just (verdict, _))) -> Just (fid, Just (ReadVerdict verdict (Reread line)))
    (written, unread) -> (,Nothing) . fst <$> (written <|> unread)
  where
    asReached reach
        | all (== PlaceAsWritten) reach = AsWritten
        | otherwise = Reread line
    asRead text' = case word text' of
        (raw, rest) -> (,findingVerdictOf rest) <$> parseFindingId raw
    -- Every way names the same id: a repair after the verdict word never changes it.
    readings = mapMaybe rereadAs (normalised (standIn =<< sole) line)
    standIn fid = case at of
        OnLineOne -> Just fid
        BelowLineOne -> Nothing
    reread = find (isJust . snd) readings <|> listToMaybe readings
    rereadAs (Rereading repaired' quotes) =
        fmap (mfilter ((== quotes) . quotesOf . fst)) <$> asRead repaired'

-- | A finding's verdict as the grammar writes it, one line: 'parseVerdicts' reads it back.
renderVerdictLine :: FindingId -> Verification -> Text
renderVerdictLine fid verdict =
    Text.unwords $
        findingIdText fid : verificationCaseText (verificationCase verdict) : case verdict of
            Proven severity evidence reach fix ->
                [severityText severity, atKeyword, evidenceText evidence]
                    <> foldMap (\(Reach at) -> reachKeyword : map locationText (toList at)) reach
                    <> [fixKeyword, fixVerdictCaseText (fixVerdictCase fix)]
                    <> map quoted (fixQuotes fix)
            Unproven why -> [quoted (reasonText why)]
            Disproven why evidence ->
                [quoted (reasonText why), atKeyword, evidenceText evidence]
  where
    evidenceText evidence =
        locationText (evidenceLocation evidence)
            <> " "
            <> quoted (evidenceQuote evidence)

-- | A text in the grammar's quote marks.
quoted :: Text -> Text
quoted text' = "\"" <> text' <> "\""

-- | The grammar's keywords: before the evidence's place, the reach's places and the fix's verdict.
atKeyword, reachKeyword, fixKeyword :: Text
atKeyword = "at"
reachKeyword = "reach"
fixKeyword = "fix"

-- | The texts a verdict's line quotes, in the order 'renderVerdictLine' writes them.
quotesOf :: Verification -> [Text]
quotesOf = \case
    Proven _ evidence _ fix -> evidenceQuote evidence : fixQuotes fix
    Unproven why -> [reasonText why]
    Disproven why evidence -> [reasonText why, evidenceQuote evidence]

fixQuotes :: FixVerdict -> [Text]
fixQuotes = \case
    FixKept -> []
    FixImproved better -> [nonBlankText better]
    FixDropped why -> [reasonText why]

evidenceQuote :: Evidence -> Text
evidenceQuote evidence = let Quote quote = evidence.quote in nonBlankText quote

reasonText :: Reason -> Text
reasonText (Reason why) = nonBlankText why

-- | A verdict after its finding's id, if it reads, and how each of its reach's places read.
findingVerdictOf :: Text -> Maybe (Verification, [PlaceRead])
findingVerdictOf rest =
    parseByName verificationCaseText raw >>= \case
        ProvenCase -> provenOf more
        UnprovenCase -> (,[]) . Unproven . Reason <$> quotedWhole more
        DisprovenCase -> (,[]) <$> disprovenOf more
  where
    (raw, more) = word rest

-- | What follows @proven@: the severity, the evidence, the reach and the fix.
provenOf :: Text -> Maybe (Verification, [PlaceRead])
provenOf text' = do
    let (severityRaw, afterSeverity) = word text'
    severity <- parseSeverity severityRaw
    placed <- Text.stripPrefix (atKeyword <> " ") (Text.stripStart afterSeverity)
    let (place, afterPlace) = word placed
    (path, line) <- evidencePlace place
    opened <- Text.stripPrefix "\"" (Text.stripStart afterPlace)
    asum
        [ do
            quote <- parseNonBlank inner
            (places, fix) <- reachAndFix (Text.drop 2 after)
            let reach = Reach . fmap fst <$> nonEmpty places
            pure
                (Proven severity (Evidence path line (Quote quote)) reach fix, map snd places)
        | (inner, after) <- Text.breakOnAll "\" " opened
        ]

-- | What follows @disproven@: the quoted reason, then the evidence.
disprovenOf :: Text -> Maybe Verification
disprovenOf text' =
    asum
        [ Disproven . Reason
            <$> quotedWhole (before <> "\"")
            <*> evidenceOf (Text.drop (Text.length closing) after)
        | (before, after) <- Text.breakOnAll closing text'
        ]
  where
    closing = "\"" <> spaced atKeyword
    evidenceOf evidence = do
        let (place, quote) = word evidence
        (path, line) <- evidencePlace place
        Evidence path line . Quote <$> quotedWhole quote

-- | The one line evidence cites, which a strict 'parseLocation' place always has.
evidencePlace :: Text -> Maybe (Path, Line)
evidencePlace place =
    parseLocation place >>= \case
        AtLines path lines' -> Just (path, linesStart lines')
        InFile _ -> Nothing

-- | What follows a proven verdict's quote: the reach's places, none where it has no reach, and the fix.
reachAndFix :: Text -> Maybe ([(Location, PlaceRead)], FixVerdict)
reachAndFix text' = do
    fixed <- Text.stripPrefix (spaced fixKeyword) fixPart
    (,) <$> reachOf reachPart <*> fixOf fixed
  where
    (reachPart, fixPart) = Text.breakOn (spaced fixKeyword) (" " <> text')

-- | The places after the reach's keyword, one at least, or none for a blank text.
reachOf :: Text -> Maybe [(Location, PlaceRead)]
reachOf text' = case word text' of
    ("", _) -> Just []
    (keyword, places)
        | keyword == reachKeyword ->
            mfilter (not . null) (reachPlaces =<< placesOf places)
        | otherwise -> Nothing
  where
    -- A comma between places is a slip 'reachRead' repairs, so read as written it is no place.
    placesOf places = Text.words places <$ guard (not (Text.any (== ',') places))
    reachPlaces = \case
        [] -> Just []
        -- The next word may be a place of its own, so no form that needs the place to end reads.
        places -> do
            (location, how, others) <- readPlace (const False) places
            ((location, how) :) <$> reachPlaces others

-- | What follows the fix's keyword.
fixOf :: Text -> Maybe FixVerdict
fixOf text' =
    parseByName fixVerdictCaseText raw >>= \case
        FixKeptCase -> FixKept <$ guard (Text.null after)
        FixImprovedCase -> FixImproved <$> quotedWhole after
        FixDroppedCase -> FixDropped . Reason <$> quotedWhole after
  where
    (raw, after) = word text'

-- | A keyword as it stands inside a line, a space on each side.
spaced :: Text -> Text
spaced keyword = " " <> keyword <> " "

-- | The text between a double quote opening it and one closing it, its outer spaces dropped first.
quotedWhole :: Text -> Maybe NonBlank
quotedWhole =
    parseNonBlank <=< Text.stripSuffix "\"" <=< Text.stripPrefix "\"" . Text.strip

{- | Each way to repair a verdict line's syntax slips, for 'findingVerdictOf'
to read again. As RFC 9413 (4.1, 5.1, 6) advises, it tolerates syntax, each
repair is logged ('VerdictReread'), and evidence is never repaired: no
severity, place, quote or reach is made up. A quote is a span of the line as
written, as it must match its file line exactly: only its two marks may
become @"@. A quote may hold its own closing mark, so each place it could
close gives one way, the earliest first. Only the id, the verdict word,
@fix:@, the quote marks and the words outside quotes change:

* CommonMark 0.31.2 markup around the id or the verdict word: emphasis,
  code spans and an ordered list marker (@1.@ or @1)@); an @F@ before an id
  and a @:@ or @-@ after it;
* the verdict word in any case;
* a quote in backticks or in curly double quotes (U+201C, U+201D);
* punctuation at the line's end;
* @fix:@ for @fix@, an unquoted fix text, and a missing fix as @fix kept@;
* @reach:@ or @assumption@, in any case, for @reach@, and a reach's place
  in backticks;
* an unquoted unproven or disproven reason;
* a line range as the evidence's place;
* a missing @at@ before a proven verdict's place, and a dash between a
  place and its quote;
* on line 1, for the group's sole finding, no id or a place where the id
  goes before a verdict word.
-}
normalised ::
    -- | The group's sole finding, which line 1's verdict may leave its id out for.
    Maybe FindingId ->
    Text ->
    [Rereading]
normalised standIn line =
    [ Rereading
        (Text.unwords (idText : verdict : map tokenText body))
        [quote | Quoted quote <- body]
    | spans <- tokens maxQuotes rest
    , let body = maybe id repaired (verdictCase verdictWord) spans
    ]
  where
    unmarked = unlisted (Text.dropWhileEnd unended line)
    (idWord, afterId) = word unmarked
    (idText, (verdictWord, rest)) = case stoodFor =<< standIn of
        Just (fid, afterSlot) -> (findingIdText fid, word (unseparated afterSlot))
        Nothing -> (unlettered (bareWord idWord), word (unseparated afterId))
    stoodFor fid = forPlace fid <|> ((fid, unmarked) <$ guard (namesVerdict idWord))
    forPlace fid =
        (fid, afterId)
            <$ guard
                ( isAtLines (readLocation idWord)
                    && namesVerdict (fst (word (unseparated afterId)))
                )
    namesVerdict = isJust . verdictCase
    verdictCase = parseByName verificationCaseText . lowered
    verdict = lowered verdictWord
    lowered = Text.toLower . bareWord
    unended c = isSpace c || endPunctuation c
    unlisted text' = case word text' of
        (marker, listed) | orderedMarker marker -> listed
        _ -> text'
    unseparated text' = case word text' of
        (separator, after) | separator `elem` ["-", ":"] -> after
        _ -> text'
    unlettered bare = case Text.stripPrefix "F" bare of
        Just fid | isJust (parseFindingId fid) -> fid
        _ -> bare

-- | A verdict line with its slips repaired, and the quotes it holds in order, each a span of the line as written.
data Rereading = Rereading Text [Text]

-- | The most quotes a verdict line holds: a reason or a fix's text, and the evidence's.
maxQuotes :: Int
maxQuotes = 2

-- | A CommonMark ordered list marker: digits, then @.@ or @)@.
orderedMarker :: Text -> Bool
orderedMarker marker = case Text.unsnoc marker of
    Just (digits, end) -> end `elem` ['.', ')'] && not (Text.null digits) && Text.all isDigit digits
    Nothing -> False

-- | A span of a verdict line: a word, or the text of a quote, its marks dropped.
data Token = Word Text | Quoted Text
    deriving stock (Eq)

tokenText :: Token -> Text
tokenText = \case
    Word written -> written
    Quoted inner -> quoted inner

{- | Each way to read a text's spans, the earliest closes first. A quote
opens at a double quote, a backtick or U+201C that starts a word, and may
close at each matching mark that a space or the text's end follows. A mark
with no such close, or past the quotes left, is part of its word.
-}
tokens :: Int -> Text -> [[Token]]
tokens quotesLeft text'
    | Text.null rest = [[]]
    | quotesLeft > 0
    , closes@(_ : _) <- closings rest =
        [ Quoted inner : more
        | (inner, after) <- closes
        , more <- tokens (quotesLeft - 1) after
        ]
    | otherwise = case Text.break isSpace rest of
        (written, after) -> (Word written :) <$> tokens quotesLeft after
  where
    rest = Text.stripStart text'

-- | Each quote a text opens with, and the text after its closing mark, the shortest first.
closings :: Text -> [(Text, Text)]
closings marked = case Text.uncons marked of
    Just (opener, inside)
        | Just closer <- closerOf opener ->
            [ (inner, after)
            | (inner, closing) <- Text.breakOnAll (Text.singleton closer) inside
            , let after = Text.drop 1 closing
            , all (isSpace . fst) (Text.uncons after)
            ]
    _ -> []

closerOf :: Char -> Maybe Char
closerOf = \case
    '"' -> Just '"'
    '`' -> Just '`'
    '\x201C' -> Just '\x201D'
    _ -> Nothing

endPunctuation :: Char -> Bool
endPunctuation = (`elem` (".,;:!?" :: String))

-- | The words and quotes after a verdict word, each slip repaired.
repaired :: VerificationCase -> [Token] -> [Token]
repaired = \case
    ProvenCase -> withFix . oneLined . undashed . atAdded . reachRead . map spelled
    UnprovenCase -> wordsQuoted . oneLined . undashed . map spelled
    DisprovenCase -> disprovenReason . oneLined . undashed . map spelled
  where
    spelled = \case
        Word written | written == fixKeyword <> ":" -> Word fixKeyword
        token -> token

-- | A proven verdict's severity then its place, the @at@ missing between them added.
atAdded :: [Token] -> [Token]
atAdded = \case
    severity@(Word written) : place@(Word written') : rest
        | isJust (parseSeverity written)
        , isAtLines (readLocation written') ->
            severity : Word atKeyword : place : rest
    tokens' -> tokens'

-- | The evidence with no dash between its place and its quote.
undashed :: [Token] -> [Token]
undashed = \case
    Word keyword : place@(Word _) : Word dash : quote@(Quoted _) : rest
        | keyword == atKeyword
        , dash `elem` ["-", "\x2013", "\x2014"] ->
            Word keyword : place : undashed (quote : rest)
    token : more -> token : undashed more
    [] -> []

{- | The evidence's place with one line: a range keeps its start line, as
SARIF's @region.startLine@ does. Only the place right before a quote is the
evidence's: a reach reads its own ranges.
-}
oneLined :: [Token] -> [Token]
oneLined = \case
    Word keyword : Word place : quote@(Quoted _) : rest
        | keyword == atKeyword ->
            Word keyword : Word (startOf place) : quote : oneLined rest
    token : more -> token : oneLined more
    [] -> []
  where
    startOf place = case readLocation place of
        Just (AtLines path lines') -> locationText (atLine path (linesStart lines'))
        Just (InFile _) -> place
        Nothing -> place

{- | A proven verdict's reach right after its evidence's quote, its keyword
spelled @reach@ and each place a word. A reach's keyword may come as
@reach:@ or @assumption@, in any case, as the reach is the line that makes a
finding's assumption true; a place in backticks would read as a quote.
-}
reachRead :: [Token] -> [Token]
reachRead tokens' = case break isQuoted tokens' of
    (before, quote : Word keyword : rest)
        | isReachWord keyword ->
            before <> (quote : Word reachKeyword : unquoted places) <> fixed
      where
        (places, fixed) = break (== Word fixKeyword) rest
    _ -> tokens'
  where
    isReachWord written =
        Text.toLower (fromMaybe written (Text.stripSuffix ":" written))
            `elem` [reachKeyword, "assumption"]
    unquoted = foldMap $ \case
        Quoted inner -> Word <$> placesIn inner
        Word written -> Word <$> placesIn written
    -- A comma splits places too, so a path holding one is cut: no repo seen names one.
    placesIn = filter (not . Text.null) . Text.split (\c -> isSpace c || c == ',')

-- | Whether a place cites lines, as a verdict's evidence does.
isAtLines :: Maybe Location -> Bool
isAtLines = \case
    Just (AtLines _ _) -> True
    Just (InFile _) -> False
    Nothing -> False

-- | A proven verdict's fix: its text quoted, or @fix kept@ where it has none.
withFix :: [Token] -> [Token]
withFix = \case
    Word keyword : Word how : rest
        | keyword == fixKeyword
        , Just fix <- parseByName fixVerdictCaseText how ->
            Word keyword : Word how : fixText fix rest
    token : more -> token : withFix more
    [] -> [Word fixKeyword, Word (fixVerdictCaseText FixKeptCase)]
  where
    fixText fix rest = case fix of
        FixKeptCase -> rest
        FixImprovedCase -> wordsQuoted rest
        FixDroppedCase -> wordsQuoted rest

-- | A disproven verdict's unquoted reason: the words before the last @at@ ahead of the first quote.
disprovenReason :: [Token] -> [Token]
disprovenReason tokens' = case break isQuoted tokens' of
    (before, after@(Quoted _ : _)) -> case break (== Word atKeyword) (reverse before) of
        (place, keyword : reason)
            | Just why <- wordsOnly (reverse reason) ->
                Quoted why : keyword : reverse place <> after
        _ -> tokens'
    _ -> tokens'

isQuoted :: Token -> Bool
isQuoted = \case
    Quoted _ -> True
    Word _ -> False

-- | An unquoted text as one quote; the tokens as they are when there is none or one is a quote.
wordsQuoted :: [Token] -> [Token]
wordsQuoted tokens' = maybe tokens' (pure . Quoted) (wordsOnly tokens')

-- | The words joined, when there is a word at least and no quote.
wordsOnly :: [Token] -> Maybe Text
wordsOnly = fmap (Text.unwords . toList) . nonEmpty <=< traverse unquoted
  where
    unquoted = \case
        Word written -> Just written
        Quoted _ -> Nothing
