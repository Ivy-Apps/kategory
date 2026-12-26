{-# LANGUAGE DerivingVia #-}

{- | The review as posted on the PR: a summary, verdict first, and an inline
comment for each finding a diff hunk can anchor. Every finding it shows ends
with its location and its marker, so a later round reads its own threads
back.

Markdown is CommonMark 0.31.2 with GitHub's extensions.
-}
module State.Review.Render (
    Hunk (..),
    Hunks,
    ReviewView (..),
    RunFacts (..),
    Spender (..),
    Spent (..),
    Tokens (..),
    InlineComment (..),
    FileComment (..),
    Comment (..),
    Markdown,
    markdownText,
    ReviewPart (..),
    reviewParts,
    verdictOf,
    shortfallsOf,
    viewStage,
    Kept (..),
    keptFinding,
    Placement (..),
    Posting (..),
    placement,
    anchored,
    Place (..),
    place,
    codeSpan,
    permalink,
    PostedBullet (..),
    parseBullets,
    parseInline,
    parseHeader,
    Part (..),
    Item (..),
    Priority (..),
    Fold (..),
    fitParts,
    partsText,
) where

import Control.Monad (guard)
import Data.Bifunctor (first)
import Data.Char (isSpace, toLower)
import Data.Either (isRight, partitionEithers)
import Data.Foldable (toList)
import Data.List (mapAccumL, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (NominalDiffTime)
import GHC.Generics (Generic, Generically (..))
import Network.URI (escapeURIString, isUnreserved, unEscapeString)
import Numeric.Natural (Natural)
import State.Artifact (sha256Of, sha256Text)
import State.Category.Compact (compact, percent)
import State.Category.Fuel (Fuel, fuelLabel, parseByName)
import State.FlowName (ReviewedFlow (..))
import State.Requirement.Id (RequirementId, requirementIdText)
import State.Review.Clamp (cappedSeverity)
import State.Review.Finding (
    Category (..),
    CategoryCase (..),
    Confidence (..),
    Coverage (..),
    Decision (..),
    Discard (..),
    DiscardReason (..),
    DropReason (..),
    Finding (..),
    FindingId,
    Line,
    Lines,
    Location (..),
    Marker (..),
    MergeVerdict (..),
    NonBlocking (..),
    Origin (..),
    Path,
    Round,
    Severity (..),
    Shortfall (..),
    Stage (..),
    Stated (..),
    Verdict (..),
    blocking,
    categoryCase,
    categoryConfidence,
    categoryLabel,
    confirmed,
    coveragePercent,
    dropReasonCase,
    dropReasonCaseLabel,
    dropsOutside,
    firstRound,
    judgementVerdict,
    lineFrom,
    lineNumber,
    lineText,
    linesEnd,
    linesStart,
    linesText,
    locationPath,
    locationText,
    mergeVerdict,
    oneLine,
    origin,
    parseMarker,
    parsePath,
    pathText,
    rangeEnd,
    readLines,
    renderMarker,
    roundText,
    severityName,
    severityText,
    severityVerdict,
    titleKey,
    verdictFrom,
 )
import State.Review.Finding qualified as Finding (Finding (location))
import State.Review.Handback (Concern, concernItems)
import State.Review.Post (bodyBytes, bodyLimit, commentsPerReview, prefixWithin)
import State.Review.Reviewer (ReviewerId)
import State.Review.Skip (Skip (..), filterName)
import State.Review.TestCode (TestMarks, codeIn)
import State.Review.Verification (
    Dropped (..),
    Evidence (..),
    GroupStanding,
    Proof (..),
    Quote (..),
    Reach (..),
    Treatment,
    Unchecked (..),
    Verification (..),
    VerificationCase,
    checking,
    countedSeverity,
    evidenceLocation,
    prTreatment,
    shownSeverity,
    stageOf,
    treatment,
    verificationCase,
    verificationCaseText,
 )
import State.Review.Verification qualified as Treatment (Treatment (..))
import State.Show (counted, tshow)
import State.Step.Artifact (
    Judgement (..),
    NonBlank,
    PrAddress (..),
    Repo,
    Sha,
    Url (..),
    judgementLabel,
    knownNonBlank,
    nonBlankText,
    parseNonBlank,
    prAddress,
    repoText,
    shaText,
    shortSha,
    urlText,
 )

{- | One hunk's new (right) side, from its @\@\@ -a,b +start,count \@\@@
header in the GNU diffutils unified format: lines @start@ to
@start + count - 1@. A count of 0, a deletion alone, holds no line.
-}
data Hunk = Hunk {start :: Natural, count :: Natural}
    deriving stock (Eq, Show)

-- | The diff's hunks by file. A file with none, or not in the map, anchors no comment.
type Hunks = Map Path [Hunk]

{- | What the posted review shows, and nothing more: the run's facts, the
lead's assessment and the findings of this round and earlier ones, each
with the lead's decision. The counts the summary shows derive from these.
-}
data ReviewView = ReviewView
    { flow :: ReviewedFlow
    -- ^ The review's flow, which decides how each kept finding is treated ('keptFinding').
    , round :: Round
    , pr :: Url
    -- ^ The PR under review, whose diff the summary's bullets link into.
    , headSha :: Maybe Sha
    -- ^ The commit the review read, as gather logged it: none before gather, or in a log an older kernel wrote.
    , fuel :: Fuel
    , ran :: RunFacts
    , assessment :: Maybe NonBlank
    -- ^ None when the lead handed back without one.
    , findings :: [(Finding FindingId, Decision)]
    , discardedConcerns :: [(Concern, Discard)]
    -- ^ The reviewers' concerns the lead discarded, each with its reason.
    , requirements :: Map RequirementId (Judgement, Maybe NonBlank)
    -- ^ Each requirement's verdict, and the reviewers' reason for it when they gave one.
    , checked :: Map ReviewerId (Set Path)
    -- ^ The diff's files each aspect's reviewers read: none read for context alone.
    , uncovered :: Map ReviewerId (Set Path)
    -- ^ The files each aspect's reviewers were assigned and left unread: no aspect with none.
    , toCover :: Set Path
    -- ^ The diff's files the review's coverage counts, as 'filesRead' does.
    , skipped :: [(Path, Skip)]
    -- ^ The files out of the plan no reviewer read, and why each is.
    , filesRead :: Coverage
    -- ^ How many of the diff's files to review the reviewers read.
    , shortfalls :: [Shortfall]
    -- ^ Each way the run, as logged, falls short of the data a verdict needs; 'shortfallsOf' adds the findings' own.
    , verifications :: Map FindingId Verification
    -- ^ The latest verifier's verdict on each finding: none for one not checked yet.
    , standings :: Map FindingId GroupStanding
    -- ^ The standing of the verifier group each grouped finding sits in.
    , testMarks :: Map Path TestMarks
    -- ^ What marks each diff file's test code, by its path: whether a finding's location is test code ('codeIn').
    }
    deriving stock (Eq, Show)

{- | How the run went, from its log and the store's span totals: what each
spender that spawned spent, and the time from its first event to its last.
The lead's own tokens are not counted.
-}
data RunFacts = RunFacts
    { spent :: Map Spender Spent
    , wallTime :: NominalDiffTime
    }
    deriving stock (Eq, Show)

-- | Who the run spawned and whose tokens the footer shows, in the order it shows them.
data Spender = Reviewers | Skeptic | Verifiers
    deriving stock (Eq, Ord, Show)

{- | One spender's spawns, retries too, each with the name of the model it
asked for, none when it named none (free text a model wrote, so posted
escaped); and its tokens, from the store's totals of its spans with both
counts known: none when no span has them.
-}
data Spent = Spent {models :: NonEmpty (Maybe NonBlank), tokens :: Maybe Tokens}
    deriving stock (Eq, Generic, Show)
    deriving (Semigroup) via Generically Spent

{- | Tokens summed over spans: @input@ includes the cached ones, as
OpenTelemetry's @gen_ai.usage.input_tokens@ does; @cached@ is the part of
it read from a cache (@gen_ai.usage.cache_read.input_tokens@), none unless
every span summed reported it; @output@ includes any reasoning.
-}
data Tokens = Tokens {input :: Natural, cached :: Maybe Natural, output :: Natural}
    deriving stock (Eq, Show)

instance Semigroup Tokens where
    a <> b =
        Tokens
            { input = a.input + b.input
            , cached = (+) <$> a.cached <*> b.cached
            , output = a.output + b.output
            }

{- | A comment on lines of the diff's new (right) side, one hunk holding them
all: GitHub's @start_line@ and @line@.
-}
data InlineComment = InlineComment {path :: Path, lines :: Lines, body :: Markdown}
    deriving stock (Eq, Show)

-- | A comment on a whole file of the diff: GitHub's @subject_type: file@.
data FileComment = FileComment {path :: Path, body :: Markdown}
    deriving stock (Eq, Show)

-- | A finding's comment, on its lines or on its whole file.
data Comment = OnLines InlineComment | OnFile FileComment
    deriving stock (Eq, Show)

-- | Text to post as GitHub Markdown, built here alone.
newtype Markdown = Markdown Text
    deriving stock (Eq, Show)

markdownText :: Markdown -> Text
markdownText (Markdown text) = text

{- | A kept finding joined with its verification ('keptFinding'): how the
review treats it, and the category the lead kept it in.
-}
data Kept = KeptFinding
    {finding :: Finding FindingId, treatment :: Treatment, category :: Category}

{- | One posted review of a round's: its summary, never a marker, and the
comments of its bullets, on lines and on whole files. Every kept finding
the verifier did not collapse is a summary bullet, a nit in the collapsed
Nits; a finding of this round 'placement' anchors is a comment too.
-}
data ReviewPart = ReviewPart
    {body :: Markdown, inline :: [InlineComment], fileLevel :: [FileComment]}
    deriving stock (Eq, Show)

{- | The review in as many parts as 'fitParts' spills it into: the first
opens with the verdict, and no bullet nor comment is lost.
-}
reviewParts :: Hunks -> ReviewView -> NonEmpty ReviewPart
reviewParts hunks view =
    ( \part ->
        ReviewPart
            { body = Markdown (partsText part)
            , inline = partInline part
            , fileLevel = [comment | OnFile comment <- partComments part]
            }
    )
        <$> spilled hunks view

-- | The summary's parts fitted, each bullet carrying its comment.
spilled :: Hunks -> ReviewView -> NonEmpty [Part]
spilled hunks view = fitParts bodyLimit (summaryParts (keptComments hunks shown) shown)
  where
    shown = postable view

{- | The view a review posts: a pr-review's without this round's findings
and concerns discarded as outside the diff, by the kernel or the lead, so
the PR neither lists nor counts them. An earlier round's finding stays: the
PR already shows it. A requirement's Not met reason stays too, even one that
tells of a dropped finding's defect: it answers whether the PR does what it
promises, is no finding and never sets a pr-review's verdict.
-}
postable :: ReviewView -> ReviewView
postable view = case view.flow of
    Review -> view
    PrReview ->
        view
            { findings =
                [ entry
                | entry@(finding, decision) <- view.findings
                , origin view.round finding.id /= ThisRound || not (dropsOutside decision)
                ]
            , discardedConcerns =
                [ entry
                | entry@(_, discard) <- view.discardedConcerns
                , not (dropsOutside (Dropped (Discarded discard)))
                ]
            }

{- | The comments a kept finding's bullet carries. The Review flow posts one
per finding. A pr-review posts one per group of repeats ('repeats'), on its
anchor's bullet, which lists every place: a member's bullet carries none.
-}
keptComments :: Hunks -> ReviewView -> Kept -> [Comment]
keptComments hunks view = case view.flow of
    Review -> toList . findingComment hunks view.round stage Nothing
    PrReview -> \kept -> toList (Map.lookup kept.finding.id grouped)
  where
    stage = reviewStage view
    grouped =
        Map.fromList
            [ (anchor.finding.id, comment)
            | members@(anchor :| _) <- repeats hunks view.round (keptFindings view)
            , Just comment <-
                [ findingComment
                    hunks
                    view.round
                    stage
                    (placesBlock (placeLink view.pr view.headSha) members)
                    anchor
                ]
            ]

-- | The comment a finding posts where 'placement' puts it, in the inline body's shape: none in the summary alone.
findingComment :: Hunks -> Round -> Stage -> Maybe Text -> Kept -> Maybe Comment
findingComment hunks current stage places kept = case placement hunks current kept of
    Posts (Inline path lines') -> Just (OnLines InlineComment {path, lines = lines', body})
    Posts (FileLevel path) -> Just (OnFile FileComment {path, body})
    Posts Summary -> Nothing
    CollapsedAs _ -> Nothing
  where
    body = Markdown (inlineBody current stage places kept)

{- | The kept findings that post a comment, inline or on a file, grouped as
repeats: one category case and one 'titleKey'. Each group in 'placeOrder',
whatever the input order: its head, the most severe, is the anchor its
comment posts at.
-}
repeats :: Hunks -> Round -> [Kept] -> [NonEmpty Kept]
repeats hunks current keptAll =
    NonEmpty.sortOn placeOrder
        <$> Map.elems
            ( Map.fromListWith
                (<>)
                [ ((categoryCase kept.category, titleKey kept.finding.title), kept :| [])
                | kept <- keptAll
                , posts (placement hunks current kept)
                ]
            )
  where
    posts = \case
        Posts (Inline _ _) -> True
        Posts (FileLevel _) -> True
        Posts Summary -> False
        CollapsedAs _ -> False

{- | Worst first, then by place, then by id: total, as no two kept findings
share an id, so a group's order never hangs on its input's.
-}
placeOrder :: Kept -> (Down Severity, Path, Maybe (Line, Line), FindingId)
placeOrder kept =
    ( Down (shownSeverity kept.treatment)
    , locationPath kept.finding.location
    , case kept.finding.location of
        InFile _ -> Nothing
        AtLines _ lines' -> Just (linesStart lines', linesEnd lines')
    , kept.finding.id
    )

{- | A group's places, one line each, in its order, its severity shown where
it differs from the anchor's: none for a group of one, whose comment stays a
single finding's. At most 'placesShown' lines within 'placesCap' bytes; the
rest only counted, as each is in the summary. The link text is a code span,
as a path's @_@ or @*@ would read as emphasis; never a bare URL, which
GitHub expands into a code snippet.
-}
placesBlock :: (Location -> Text) -> NonEmpty Kept -> Maybe Text
placesBlock link (anchor :| members) = case members of
    [] -> Nothing
    _ : _ ->
        Just
            ( Text.intercalate
                "\n"
                ( ("**Found in " <> tshow (length group) <> " places:**")
                    : listed
                        <> [ "- and "
                                <> counted (length group - length listed) "more place" "more places"
                                <> ", listed in the summary"
                           | length listed < length group
                           ]
                )
            )
  where
    group = anchor : members
    listed = withinBytes placesCap (map placeLine (take placesShown group))
    placeLine kept =
        "- ["
            <> codeSpan (locationText kept.finding.location)
            <> "]("
            <> link kept.finding.location
            <> ")"
            <> severityNote (shownSeverity kept.treatment)
    severityNote severity
        | severity == shownSeverity anchor.treatment = ""
        | otherwise = " · " <> severityLabel severity

-- | The longest prefix of the lines whose bytes, newlines too, stay within the budget.
withinBytes :: Int -> [Text] -> [Text]
withinBytes room = \case
    line : rest | bytes line <= room -> line : withinBytes (room - bytes line) rest
    _ -> []
  where
    bytes line = bodyBytes line + 1

-- | A group's comment lists at most this many places.
placesShown :: Int
placesShown = 20

{- | The bytes a group's listed places take at most: half the sixth of a body
'textCap' leaves for headers, links and markers, so the comment stays within
'bodyLimit' whatever its paths.
-}
placesCap :: Int
placesCap = bodyLimit `div` 12

{- | A place's link: its permalink at the reviewed commit, or its place in
the PR's Files tab when the commit or the PR's GitHub repo is unknown.
-}
placeLink :: Url -> Maybe Sha -> Location -> Text
placeLink pr headSha location =
    maybe
        (diffAnchor pr location)
        (\(repo, sha) -> permalink repo sha location)
        (reviewedCommit pr headSha)

{- | How far the review got, which the labels read. The labels are only on
kept findings, each of which the lead triaged, so the judgement is taken as
given: whether an unfinished run's judgement exists is the report's to read
('viewStage').
-}
reviewStage :: ReviewView -> Stage
reviewStage = viewStage (Just ())

-- | How far the review in a view got ('stageOf'), given the lead's judgement, if any.
viewStage :: Maybe judgement -> ReviewView -> Stage
viewStage judgement view =
    stageOf
        judgement
        view.standings
        view.verifications
        [finding.id | (finding, Kept _ _) <- view.findings]

keptFindings :: ReviewView -> [Kept]
keptFindings view =
    [ keptFinding view finding severity category
    | (finding, Kept severity category) <- view.findings
    ]

{- | The one point a kept finding meets its verification: its treatment by
the view's flow ('treatment', 'prTreatment'), and a counted Proven one's
category 'confirmed'. In an engineer's child review that one's location moves
to its evidence's line, which the verifier quoted. A pr-review keeps the
reviewer's, the one proven inside the diff ('place'), as the evidence may be
off it. Every other finding, a pr-review's Proven Potential one with no reach
among them, keeps the reviewer's location and category. The treatment reads
triage's category.
-}
keptFinding :: ReviewView -> Finding FindingId -> Severity -> Category -> Kept
keptFinding view finding severity category =
    KeptFinding
        { finding = finding {Finding.location = location}
        , treatment = treated
        , category = shownCategory
        }
  where
    checked = checking view.verifications view.standings finding.id
    treated = case view.flow of
        Review -> treatment severity checked
        PrReview ->
            prTreatment
                (codeIn view.testMarks)
                finding.exposure
                category
                finding.location
                severity
                checked
    (location, shownCategory) = case treated of
        Treatment.Counts _ _ evidence _ ->
            ( case view.flow of
                Review -> evidenceLocation evidence
                PrReview -> finding.location
            , confirmed category
            )
        Treatment.CountsPending _ -> (finding.location, category)
        Treatment.CountsUnchecked _ _ -> (finding.location, category)
        Treatment.Flagged _ -> (finding.location, category)
        Treatment.Collapsed _ -> (finding.location, category)

{- | Where the posted review shows a kept finding: inline over lines one hunk
holds, on its file as a whole, or in the summary alone.
-}
data Placement = Inline Path Lines | FileLevel Path | Summary
    deriving stock (Eq, Show)

{- | Whether the review posts a kept finding, where 'anchored' puts it, or
lists it as its verifier collapsed it alone.
-}
data Posting = Posts Placement | CollapsedAs Dropped
    deriving stock (Eq, Show)

{- | Where a kept finding posts, whatever its size: the text cap keeps every
inline body within 'bodyLimit'.
-}
placement :: Hunks -> Round -> Kept -> Posting
placement hunks current kept = case kept.treatment of
    Treatment.Counts {} -> posts
    Treatment.CountsPending _ -> posts
    Treatment.CountsUnchecked _ _ -> posts
    Treatment.Flagged _ -> posts
    Treatment.Collapsed dropped -> CollapsedAs dropped
  where
    posts = Posts (anchored hunks current kept.finding)

{- | Where a kept finding goes, as GitHub refuses the whole review over one
anchor off the diff:

1. Inline over its lines, when one hunk holds them all.
2. Else inline on the hunk line nearest its last line, the earlier on a tie.
   A range across hunks is never posted whole, as GitHub's rule for one is
   unconfirmed.
3. On its file, when the diff has that file but no line of it, or the finding
   is on the whole file.
4. In the summary alone, when the diff has no such file, or the finding is
   from an earlier round.
-}
anchored :: Hunks -> Round -> Finding FindingId -> Placement
anchored hunks current finding = case origin current finding.id of
    ThisRound -> maybe Summary (onDiffFile finding.location) (Map.lookup path hunks)
    Earlier _ -> Summary
  where
    path = locationPath finding.location
    onDiffFile location fileHunks = case location of
        AtLines _ lines'
            | any (`holdsLines` lines') fileHunks -> Inline path lines'
            | otherwise ->
                maybe
                    (FileLevel path)
                    (Inline path . oneLine)
                    (nearestLine fileHunks (linesEnd lines'))
        InFile _ -> FileLevel path
    holdsLines hunk lines' = holds hunk (linesStart lines') && holds hunk (linesEnd lines')

holds :: Hunk -> Line -> Bool
holds hunk line = oneLine line `overlaps` hunk

-- | Whether a location is in the diff ('place').
data Place = Inside | Outside
    deriving stock (Eq, Show)

{- | Lines are inside when they share one with a hunk, its context lines
included, as reviewdog's @-filter-mode diff_context@ has it; a location with
no line, or in a file not in the diff, is outside. One deviation: anywhere
in a file of the diff whose hunks hold no line (deleted, binary, or @-diff@
in @.gitattributes@) is inside, or a PR could silence its own review with
one attribute line.
-}
place :: Hunks -> Location -> Place
place hunks location = case filter ((> 0) . (.count)) <$> Map.lookup (locationPath location) hunks of
    Nothing -> Outside
    Just [] -> Inside
    Just holding -> case location of
        InFile _ -> Outside
        AtLines _ lines'
            | any (lines' `overlaps`) holding -> Inside
            | otherwise -> Outside

overlaps :: Lines -> Hunk -> Bool
overlaps lines' hunk =
    hunk.start <= lineNumber (linesEnd lines')
        && lineNumber (linesStart lines') < hunk.start + hunk.count

{- | The hunk line nearest the target, the earlier on a tie: the target itself
when a hunk holds it. Nothing when the hunks hold no line.
-}
nearestLine :: [Hunk] -> Line -> Maybe Line
nearestLine fileHunks target =
    snd . minimum <$> NonEmpty.nonEmpty [(distance line, line) | line <- closest]
  where
    t = lineNumber target
    -- A hunk's line nearest the target; 'lineFrom' drops a line 0 no diff holds.
    closest =
        [ line
        | hunk <- fileHunks
        , hunk.count > 0
        , Just line <- [lineFrom (max hunk.start (min t (hunk.start + hunk.count - 1)))]
        ]
    distance line = let n = lineNumber line in if n >= t then n - t else t - n

-- * The summary

-- | The summary shows at most this many findings not blocking; the rest collapse.
visibleBullets :: Int
visibleBullets = 5

{- | The summary, most needed first, as 'fitParts' spills from the end:

1. Verdict, impact, the reviewed commit and counts.
2. The findings that block, then the Blockers and Majors no verifier proved.
3. Coverage: the files no reviewer read.
4. What the review left out: noise files, the verifier's drops, deferred files.
5. The other findings, then what the PR does, its requirements' verdicts,
   why this verdict, the discards, nits, since last review and how it ran.

Each bullet carries its finding's comments.
-}
summaryParts :: (Kept -> [Comment]) -> ReviewView -> [Part]
summaryParts commentsOf view =
    verdictParts verdict counts (countedJudgements view)
        <> [Stays line | Just line <- [commitLine view.pr view.headSha]]
        <> [ Stays
                ( countsLine
                    (length blockers + length flagged + length others)
                    (length nits)
                    view.filesRead
                )
           , Section (Open (titled "Blocking" blockers)) blockers
           , Section (Open (titled "Unverified, not blocking" flagged)) flagged
           , countedSection "Files not read" $
                unreadFiles view.toCover view.checked view.uncovered view.skipped
           , countedSection "Skipped noise files" (noiseLines view.skipped)
           , countedSection "Dropped by the verifier" dropped
           , countedSection "Not verified, not counted" unverified
           , countedSection "Deferred files" (deferredLines view.skipped)
           ]
        <> notBlockingParts others
        <> [ section
                (Collapsed "What this PR does")
                (map reviewerText (toList view.assessment))
           , countedSection "Requirements" (requirementLines view.requirements)
           , section (Collapsed "Why this verdict") (whyThisVerdict view.flow verdict counts)
           , countedSection (discardsTitle view.flow) $
                discarded view.round view.findings view.discardedConcerns
           , Section (Collapsed (titled "Nits" nits)) nits
           , section
                (Collapsed "Since last review")
                (sinceLastReview view.round view.findings)
           , section (Collapsed "How this review ran") $
                howItRan view.round view.fuel view.ran view.filesRead funnel
           ]
  where
    verdict = verdictOf view
    keptAll = keptFindings view
    counts = countedSeverities keptAll
    onShelf shelf =
        [ bulletItem commentsOf view.pr view.round kept
        | kept <- sortOn keptOrder keptAll
        , shelfOf kept.treatment == Just shelf
        ]
    blockers = onShelf Blocks
    flagged = onShelf Flags
    others = onShelf Lists
    nits = onShelf Nits
    (unverified, dropped) = partitionEithers (mapMaybe collapsedLine keptAll)
    -- Before triage the view holds no decided finding, so no funnel.
    funnel =
        funnelLine
            view.round
            view.findings
            (length view.discardedConcerns)
            view.verifications
            <$ guard (NotTerminal Untriaged `notElem` view.shortfalls)

-- | The verdict, its impact, and each way an incomplete review fell short.
verdictParts :: Verdict -> [Severity] -> [Judgement] -> [Part]
verdictParts verdict severities judgements =
    [Stays (verdictHeading verdict), Stays (impactOf verdict severities judgements)]
        <> [Stays (shortfallList missed) | Incomplete missed <- [verdict]]

-- | The findings not blocking: the first 'visibleBullets' open, the rest collapsed.
notBlockingParts :: [Item] -> [Part]
notBlockingParts others =
    [ Section (Open (titled "Not blocking" others)) shown
    , Section (Collapsed (counted (length more) "more finding" "more findings")) more
    ]
  where
    (shown, more) = splitAt visibleBullets others

-- | A kept finding's bullet and the comments posted with it.
bulletItem :: (Kept -> [Comment]) -> Url -> Round -> Kept -> Item
bulletItem commentsOf pr current kept =
    Item
        { text = bullet pr current kept
        , comments = commentsOf kept
        , priority = priorityOf kept.treatment
        }

{- | The line of a finding its verifier collapsed: 'Left' for one never
settled, 'Right' for one dropped, and none for any other finding.
-}
collapsedLine :: Kept -> Maybe (Either Text Text)
collapsedLine kept = case kept.treatment of
    Treatment.Collapsed why -> Just $ case why of
        DroppedUnsettled _ _ -> Left (droppedLine kept why)
        DroppedUnproven _ -> Right (droppedLine kept why)
        DroppedDisproven _ -> Right (droppedLine kept why)
    Treatment.Counts {} -> Nothing
    Treatment.CountsPending _ -> Nothing
    Treatment.CountsUnchecked _ _ -> Nothing
    Treatment.Flagged _ -> Nothing

-- | The files a filter left out as noise, each with the filter's name.
noiseLines :: [(Path, Skip)] -> [Text]
noiseLines skipped = [skippedLine file (filterName kind) | (file, Filtered kind) <- skipped]

-- | The files the lead deferred, each with why.
deferredLines :: [(Path, Skip)] -> [Text]
deferredLines skipped = [skippedLine file (reviewerText why) | (file, Deferred why) <- skipped]

skippedLine :: Path -> Text -> Text
skippedLine file why = "- " <> codeSpan (pathText file) <> " (" <> why <> ")"

-- | 'postable' leaves a pr-review no discard outside the diff.
discardsTitle :: ReviewedFlow -> Text
discardsTitle = \case
    Review -> "Outside the diff · Discarded"
    PrReview -> "Discarded"

-- | A collapsed section of text items, how many in its title.
countedSection :: Text -> [Text] -> Part
countedSection title texts = section (Collapsed (titled title texts)) texts

-- | @Nits (3)@: a section's title with how many items it holds.
titled :: Text -> [item] -> Text
titled title items = title <> " (" <> tshow (length items) <> ")"

-- | Which list of the summary a kept finding goes in, if it posts.
data Shelf
    = -- | A counted Blocker or Major.
      Blocks
    | -- | A Blocker or Major no verifier proved, which never blocks.
      Flags
    | -- | A counted Minor.
      Lists
    | -- | A counted Nit.
      Nits
    deriving stock (Eq)

-- | Nothing for a finding the verifier collapsed: it is a dropped line, never a bullet.
shelfOf :: Treatment -> Maybe Shelf
shelfOf = \case
    Treatment.Counts severity cap _ _ -> Just (bySeverity (cappedSeverity severity cap))
    Treatment.CountsPending severity -> Just (bySeverity severity)
    Treatment.CountsUnchecked severity _ -> Just (bySeverity severity)
    Treatment.Flagged _ -> Just Flags
    Treatment.Collapsed _ -> Nothing
  where
    bySeverity severity = case blocking severity of
        Right _ -> Blocks
        Left NonBlockingMinor -> Lists
        Left NonBlockingNit -> Nits

{- | What the counted findings and the requirement verdicts say about
merging, or none while the review falls short ('verdictFrom'). Proof before
blocking: a finding the verifier could not prove, or disproved, never
blocks ('countedSeverity').
-}
verdictOf :: ReviewView -> Verdict
verdictOf view =
    verdictFrom
        (shortfallsOf view)
        (mergeVerdict (countedSeverities (keptFindings view)) (countedJudgements view))

{- | Each way the review falls short of the data a verdict needs: the log's
('shortfalls'), then the kept findings at Blocker or Major no verifier
settled ('UnsettledFindings'), which only a pr-review's treatment leaves.
-}
shortfallsOf :: ReviewView -> [Shortfall]
shortfallsOf view =
    view.shortfalls
        <> maybe
            []
            (pure . UnsettledFindings)
            (NonEmpty.nonEmpty (unsettledBlocking (keptFindings view)))

-- | The kept findings no verifier settled whose severity, under its caps, would block.
unsettledBlocking :: [Kept] -> [FindingId]
unsettledBlocking keptAll =
    [ kept.finding.id
    | kept <- keptAll
    , Treatment.Collapsed (DroppedUnsettled severity _) <- [kept.treatment]
    , Right _ <- [blocking severity]
    ]

{- | The requirement verdicts the merge verdict reads. In a pr-review none:
a requirement not met alone never changes it, and its findings count as
any other.
-}
countedJudgements :: ReviewView -> [Judgement]
countedJudgements view = case view.flow of
    Review -> map fst (Map.elems view.requirements)
    PrReview -> []

countedSeverities :: [Kept] -> [Severity]
countedSeverities = mapMaybe (countedSeverity . (.treatment))

{- | Proven first ('priorityOf'), then worst first, and within one severity
bugs before style ('CategoryCase''s order).
-}
keptOrder :: Kept -> (Priority, Down Severity, CategoryCase)
keptOrder kept =
    ( priorityOf kept.treatment
    , Down (shownSeverity kept.treatment)
    , categoryCase kept.category
    )

{- | A verifier-proven Blocker, Major or Minor goes first: its inline
comment is the one the user wants posted whatever else is cut.
-}
priorityOf :: Treatment -> Priority
priorityOf = \case
    Treatment.Counts severity cap _ _ -> case cappedSeverity severity cap of
        Blocker -> ProvenFinding
        Major -> ProvenFinding
        Minor -> ProvenFinding
        Nit -> InSummaryOrder
    Treatment.CountsPending _ -> InSummaryOrder
    Treatment.CountsUnchecked _ _ -> InSummaryOrder
    Treatment.Flagged _ -> InSummaryOrder
    Treatment.Collapsed _ -> InSummaryOrder

verdictHeading :: Verdict -> Text
verdictHeading = \case
    Judged verdict -> "## " <> verdictEmoji verdict <> " " <> verdictTitle verdict
    Incomplete _ -> "## ❓ " <> incompleteTitle

incompleteTitle :: Text
incompleteTitle = "Review incomplete"

verdictEmoji :: MergeVerdict -> Text
verdictEmoji = \case
    DontMerge -> "🔴"
    ChangesNeeded -> "🟠"
    Mergeable -> "✅"

judgementEmoji :: Judgement -> Text
judgementEmoji = \case
    Met -> "✅"
    NotMet -> "❌"
    Unverified -> "❔"

verdictTitle :: MergeVerdict -> Text
verdictTitle = \case
    DontMerge -> "Don't merge"
    ChangesNeeded -> "Changes needed"
    Mergeable -> "Mergeable"

{- | One sentence on what the verdict asks of the author, from its counts:
the kept findings' severities and the requirements' verdicts.
-}
impactOf :: Verdict -> [Severity] -> [Judgement] -> Text
impactOf verdict severities judgements = case verdict of
    Judged DontMerge ->
        counted (ofSeverity Blocker) "blocker" "blockers"
            <> " must be fixed before merge."
    Judged ChangesNeeded ->
        Text.intercalate
            ", and "
            ( [ counted (ofSeverity Major) "major finding" "major findings"
                    <> " should be fixed before merge"
              | ofSeverity Major > 0
              ]
                <> [ counted notMet "requirement is" "requirements are" <> " not met"
                   | notMet > 0
                   ]
            )
            <> "."
    Judged Mergeable -> case ofSeverity Minor + ofSeverity Nit of
        0 -> "Nothing to change was found."
        optional ->
            "Nothing blocks merge: "
                <> counted optional "finding is" "findings are"
                <> " optional."
    Incomplete _ -> "This review gives no verdict: it lacks the data one needs."
  where
    ofSeverity severity = length (filter (== severity) severities)
    notMet = length (filter (== NotMet) judgements)

{- | Each way the review fell short, in plain words: reviewers counted, never
named, since a lane id means nothing to the PR's author.
-}
shortfallList :: NonEmpty.NonEmpty Shortfall -> Text
shortfallList missed =
    Text.intercalate
        "\n"
        [ "- " <> shortfallText kind n | (kind, n) <- tally (map missedOf (toList missed))
        ]

-- | A 'Shortfall' without the reviewer it names, so a list counts them.
data Missed
    = Planless
    | FailedSlots
    | UnsettledSlots
    | Diffless
    | TooFewRead Coverage
    | StoppedAt Stage
    | UnverifiedFindings Int
    deriving stock (Eq, Ord)

missedOf :: Shortfall -> Missed
missedOf = \case
    NoPlan -> Planless
    SlotFailed _ -> FailedSlots
    SlotUnsettled _ -> UnsettledSlots
    NoDiff -> Diffless
    LowCoverage coverage -> TooFewRead coverage
    NotTerminal stage -> StoppedAt stage
    UnsettledFindings findings -> UnverifiedFindings (length findings)

shortfallText :: Missed -> Int -> Text
shortfallText kind n = case kind of
    Planless -> "The review skipped its plan step."
    FailedSlots ->
        counted n "reviewer" "reviewers"
            <> " failed, so "
            <> (if n == 1 then "its" else "their")
            <> " files stay unread."
    UnsettledSlots -> counted n "reviewer" "reviewers" <> " never handed back."
    Diffless -> "No diff was gathered, so no changed file was read."
    TooFewRead coverage ->
        "Read "
            <> readOf coverage
            <> " to review: a verdict needs "
            <> tshow coveragePercent
            <> "%."
    StoppedAt stage -> case stage of
        Untriaged -> "The review stopped before the lead triaged its findings."
        Triaged -> "The review stopped before its verifiers checked every kept finding."
        Verified -> "The review stopped after its verifiers, before it finished."
    UnverifiedFindings findings ->
        counted findings "blocker or major finding" "blocker or major findings"
            <> " went unverified, so "
            <> (if findings == 1 then "it" else "they")
            <> " cannot decide the verdict."

-- | @**3 findings** · 1 nit · read 47 of 50 files@: deferred files count in the total.
countsLine :: Int -> Int -> Coverage -> Text
countsLine findings' nits coverage =
    Text.intercalate
        " · "
        ( ["**" <> counted findings' "finding" "findings" <> "**"]
            <> [counted nits "nit" "nits" | nits > 0]
            <> ["read " <> readOf coverage]
        )

-- | @47 of 50 files@.
readOf :: Coverage -> Text
readOf coverage =
    tshow coverage.read
        <> " of "
        <> counted (fromIntegral coverage.total) "file" "files"

{- | A summary bullet: its header, its title linking into the diff, then its
location and marker, each on a line of its own in the list item, so a
reader finds both ('parseBullets').
-}
bullet :: Url -> Round -> Kept -> Text
bullet pr posted kept =
    Text.intercalate
        "\n"
        [ "- " <> header (shownSeverity kept.treatment) kept.category
        , "  ["
            <> linkText kept.finding.title
            <> "]("
            <> diffAnchor pr kept.finding.location
            <> ") · "
            <> tagText (origin posted kept.finding.id)
        , "  " <> locationMarker kept.finding.location
        , "  "
            <> renderMarker (FindingMarker kept.finding.id posted kept.finding.exposure)
        ]

-- | Whether a kept finding is new this round or raised again.
tagText :: Origin -> Text
tagText = \case
    ThisRound -> fateText New
    Earlier _ -> fateText StillOpen

{- | The finding's place in the PR's Files tab: GitHub anchors a file at the
SHA-256 of its path, and lines of the new side at @R<n>@. Display alone,
never read back.
-}
diffAnchor :: Url -> Location -> Text
diffAnchor pr location =
    urlText pr
        <> "/files#diff-"
        <> sha256Text (sha256Of (encodeUtf8 (pathText (locationPath location))))
        <> case location of
            InFile _ -> ""
            AtLines _ lines' -> lineAnchor R lines'

{- | The finding's place in its file at a commit, as GitHub's permanent link
to a file: @https://github.com/O/R/blob/<sha>/<path>?plain=1#L3-L5@. The
@?plain=1@ goes on every file: a rendered one (Markdown, reStructuredText,
a notebook) needs it for its line anchors, and a code file has nothing to
render. The path escapes as 'escapedPath' does. Display alone, never read
back.
-}
permalink :: Url -> Sha -> Location -> Text
permalink repo sha location =
    urlText repo
        <> "/blob/"
        <> shaText sha
        <> "/"
        <> escapedPath (locationPath location)
        <> "?plain=1"
        <> case location of
            InFile _ -> ""
            AtLines _ lines' -> "#" <> lineAnchor L lines'

{- | Which lines a GitHub line fragment names: @R@ the diff's new side in a
PR's Files tab, @L@ a file's own lines in a blob view.
-}
data Side = L | R

-- | @L3@, or @L3-L5@ for more than one line: GitHub's line fragment, with no @#@.
lineAnchor :: Side -> Lines -> Text
lineAnchor side lines' =
    letter
        <> lineText (linesStart lines')
        <> foldMap (("-" <>) . (letter <>) . lineText) (rangeEnd lines')
  where
    letter = case side of
        L -> "L"
        R -> "R"

-- | A GitHub repository's web page, @https://github.com/O/R@.
repoUrl :: Repo -> Url
repoUrl repo = Url ("https://github.com/" <> repoText repo)

{- | The reviewed commit's repository page and sha: none unless both the
commit and the PR's GitHub repo are known.
-}
reviewedCommit :: Url -> Maybe Sha -> Maybe (Url, Sha)
reviewedCommit pr headSha = do
    address <- prAddress pr
    sha <- headSha
    pure (repoUrl address.repo, sha)

-- | The reviewed commit as a link, its short sha the text ('reviewedCommit').
commitLine :: Url -> Maybe Sha -> Maybe Text
commitLine pr headSha = do
    (repo, sha) <- reviewedCommit pr headSha
    pure
        ( "Reviewed commit ["
            <> shortSha sha
            <> "]("
            <> urlText repo
            <> "/commit/"
            <> shaText sha
            <> ")"
        )

-- | Each requirement's verdict, as an emoji and its word, with the reviewers' reason when they gave one.
requirementLines :: Map RequirementId (Judgement, Maybe NonBlank) -> [Text]
requirementLines requirements =
    [ "- "
        <> judgementEmoji judgement
        <> " "
        <> judgementLabel judgement
        <> " · "
        <> requirementIdText rid
        <> foldMap ((": " <>) . reviewerText) why
    | (rid, (judgement, why)) <- Map.toList requirements
    ]

{- | The summary's "Why this verdict": an engineer's child review lists the
whole 'legend'; a pr-review states the rule that gave this verdict, then what
each other verdict needs.
-}
whyThisVerdict :: ReviewedFlow -> Verdict -> [Severity] -> [Text]
whyThisVerdict flow verdict severities = case flow of
    Review -> legend
    PrReview ->
        [ "- " <> firedRule verdict severities
        , "- " <> otherVerdicts verdict
        , confidenceLine
        ]

{- | What each severity and a requirement not met say about merging, worst
first ('countedJudgements'), in an engineer's child review.
-}
legend :: [Text]
legend =
    [ "- "
        <> severityLabel severity
        <> ": "
        <> mergeVerdictText (severityVerdict severity)
    | severity <- worstFirst
    ]
        <> [ "- A requirement not met: "
                <> mergeVerdictText (judgementVerdict NotMet)
           , confidenceLine
           , "- No verdict while a reviewer failed or the review read under "
                <> tshow coveragePercent
                <> "% of its files."
           ]

confidenceLine :: Text
confidenceLine =
    "- "
        <> Text.unwords
            [ confidenceLabel confidence <> ": " <> confidenceMeaning confidence
            | confidence <- [minBound .. maxBound]
            ]

{- | The rule that gave a pr-review this verdict, with the counted (proven)
severities that fired it. 'impactOf' says what to do; this says why. An
incomplete review's reasons are 'shortfallList', above it.
-}
firedRule :: Verdict -> [Severity] -> Text
firedRule verdict severities = case verdict of
    Judged DontMerge ->
        provenCount DontMerge <> ". Any " <> means DontMerge
    Judged ChangesNeeded ->
        provenCount ChangesNeeded
            <> " and no "
            <> provenTrigger DontMerge
            <> ". A "
            <> means ChangesNeeded
    Judged Mergeable ->
        "No " <> provenBlocking <> ". Unproven findings are listed but never count."
    Incomplete _ ->
        "No verdict: "
            <> missingData
            <> ", as listed above. Missing data never reads as "
            <> verdictTitle Mergeable
            <> "."
  where
    provenCount merge =
        let trigger = verdictTrigger merge
         in counted
                (length (filter (`elem` trigger) severities))
                (provenTrigger merge)
                (proven ((<> "s") . severityName) trigger)
    means merge = provenTrigger merge <> " means " <> mergeVerdictText merge <> "."

-- | One short line on what each verdict but this one needs, worst first.
otherVerdicts :: Verdict -> Text
otherVerdicts fired =
    "Other verdicts: "
        <> Text.unwords
            ( [needs merge | merge <- reverse [minBound .. maxBound], Judged merge /= fired]
                <> [ incompleteTitle <> " means " <> missingData <> "."
                   | Judged _ <- [fired]
                   ]
            )
  where
    needs merge =
        verdictTitle merge <> case merge of
            DontMerge -> needsTrigger merge
            ChangesNeeded -> needsTrigger merge
            Mergeable -> " needs no " <> provenBlocking <> "."
    needsTrigger merge = " needs a " <> provenTrigger merge <> "."

-- | Why a review gives no verdict, in running text.
missingData :: Text
missingData = "data a verdict needs is missing"

-- | @proven blocker@: what this verdict takes ('verdictTrigger').
provenTrigger :: MergeVerdict -> Text
provenTrigger = proven severityName . verdictTrigger

-- | The severities whose proof gives this verdict, worst first ('severityVerdict').
verdictTrigger :: MergeVerdict -> [Severity]
verdictTrigger merge = filter ((== merge) . severityVerdict) worstFirst

-- | @proven blocker or major@: the severities that would block, had they been proven ('blocking').
provenBlocking :: Text
provenBlocking = proven severityName (filter (isRight . blocking) worstFirst)

-- | @proven blocker or major@: these severities, each spelt by this noun.
proven :: (Severity -> Text) -> [Severity] -> Text
proven noun = ("proven " <>) . Text.intercalate " or " . map noun

-- | A merge verdict in running text: @don't merge@.
mergeVerdictText :: MergeVerdict -> Text
mergeVerdictText = Text.toLower . verdictTitle

worstFirst :: [Severity]
worstFirst = reverse [minBound .. maxBound]

{- | The files to review some reviewer left unread, less those out of the
plan, which the summary lists apart with why. A file is unread when no
reviewer read it, as the counts line leaves it ('toCover' less those read),
or when a lane assigned it left it unread ('uncovered'), as Low leaves a
reviewer's unread files to no successor. The lane goes unnamed: the posted
review names no lane outside its markers. A lane given no shard of a plan is
assigned no file.
-}
unreadFiles ::
    Set Path ->
    Map ReviewerId (Set Path) ->
    Map ReviewerId (Set Path) ->
    [(Path, Skip)] ->
    [Text]
unreadFiles toCover checked uncovered skipped =
    [ "- " <> codeSpan (pathText file)
    | file <- Set.toAscList (Set.union unreadByAll (Set.unions (Map.elems uncovered)))
    , file `notElem` map fst skipped
    ]
  where
    unreadByAll = Set.difference toCover (Set.unions (Map.elems checked))

-- | This round's findings and the concerns the lead discarded, each with why.
discarded ::
    Round -> [(Finding FindingId, Decision)] -> [(Concern, Discard)] -> [Text]
discarded current findings concerns =
    [ "- **"
        <> discardLabel discard
        <> "**: "
        <> reviewerText finding.title
        <> " "
        <> codeSpan (locationText finding.location)
        <> discardDetail discard
    | (finding, Dropped (Discarded discard)) <- findings
    , origin current finding.id == ThisRound
    ]
        <> [ "- **"
                <> discardLabel discard
                <> "**: a reviewer's note the review could not read"
                <> discardDetail discard
                <> "\n\n"
                <> indented
                    (collapsed "The note" (map (fenced . pingless) (toList (concernItems concern))))
           | (concern, discard) <- concerns
           ]

{- | A kept finding its verifier collapsed, in the line format of
'discarded' and with no marker: a later round may raise it again.
-}
droppedLine :: Kept -> Dropped -> Text
droppedLine kept why =
    "- **"
        <> label
        <> "**: "
        <> reviewerText kept.finding.title
        <> " "
        <> codeSpan (locationText kept.finding.location)
  where
    label = case why of
        DroppedUnproven _ -> "Unproven"
        DroppedDisproven _ -> "Disproven"
        DroppedUnsettled _ _ -> "Not verified"

discardLabel :: Discard -> Text
discardLabel discard = dropReasonCaseLabel (dropReasonCase (Discarded discard))

discardDetail :: Discard -> Text
discardDetail discard =
    reasonDetail <> foldMap (\note -> " (" <> reviewerText note <> ")") discard.note
  where
    reasonDetail = case discard.reason of
        Duplicate _ -> ""
        FalsePositive file line ->
            ": " <> codeSpan (pathText file <> ":" <> lineText line) <> " shows otherwise"
        OutsideDiff -> ""
        Disputed why -> ": " <> reviewerText why

{- | Text as written, in a code fence longer than any backtick run in it, so
nothing in it closes the fence (CommonMark 0.31.2 §4.5). A lone CR ends a
line too (§2.1), so each becomes a line break 'indented' sees.
-}
fenced :: Text -> Text
fenced body =
    Text.intercalate "\n" ([fence] <> lines' <> [fence])
  where
    lines' = Text.lines (Text.replace "\r" "\n" (Text.replace "\r\n" "\n" body))
    fence = Text.replicate (max 3 (longestBacktickRun body + 1)) "`"

-- | The length of the longest run of backticks in the text, 0 for none.
longestBacktickRun :: Text -> Int
longestBacktickRun text =
    maximum (0 : map Text.length (filter ("`" `Text.isPrefixOf`) (Text.group text)))

-- | The fate of each finding since the last round: new, still open, fixed or refuted.
sinceLastReview :: Round -> [(Finding FindingId, Decision)] -> [Text]
sinceLastReview current findings
    | current == firstRound = []
    | otherwise =
        [ "- " <> fateText fate <> ": " <> tshow n
        | (fate, n) <-
            tally
                [ fate
                | (finding, decision) <- findings
                , Just fate <- [fateOf (origin current finding.id) decision]
                ]
        ]

-- | What became of a finding this round, against the last.
data Fate = New | StillOpen | FixedSince | RefutedSince | DiscardedSince
    deriving stock (Eq, Ord)

-- | None for a new finding the lead discarded: the Discarded section lists it.
fateOf :: Origin -> Decision -> Maybe Fate
fateOf raised decision = case (raised, decision) of
    (ThisRound, Kept _ _) -> Just New
    (ThisRound, Dropped _) -> Nothing
    (Earlier _, Kept _ _) -> Just StillOpen
    (Earlier _, Dropped Fixed) -> Just FixedSince
    (Earlier _, Dropped Refuted) -> Just RefutedSince
    (Earlier _, Dropped (Discarded _)) -> Just DiscardedSince

fateText :: Fate -> Text
fateText = \case
    New -> "New"
    StillOpen -> "Still open"
    FixedSince -> "Fixed"
    RefutedSince -> "Refuted"
    DiscardedSince -> "Discarded"

{- | The round, fuel and wall time; the subagents the run spawned, by
spender and by the model each spawn named, by count alone, as no reviewer
id shows outside a marker; the files read; this round's funnel, if any;
and each spender's tokens when known.
-}
howItRan :: Round -> Fuel -> RunFacts -> Coverage -> Maybe Text -> [Text]
howItRan round' fuel ran coverage funnel =
    [ Text.intercalate
        " · "
        [ "Round " <> roundText round'
        , "Fuel " <> fuelLabel fuel
        , durationText ran.wallTime
        ]
    , counted (length spawns) "subagent" "subagents"
        <> case bySpender of
            [] -> ""
            _ ->
                ": "
                    <> Text.intercalate
                        " · "
                        [spenderCount spender (length spent.models) | (spender, spent) <- bySpender]
    ]
        <> [ "Models: "
                <> Text.intercalate
                    " · "
                    [tshow n <> " on " <> reviewerText model | (model, n) <- onModels]
           | let onModels = tally (map modelOf spawns)
           , not (null onModels)
           ]
        <> ["Read " <> readOf coverage]
        <> toList funnel
        <> [ Text.intercalate "\n" ("Subagent tokens:" : tokenLines)
           | not (null tokenLines)
           ]
  where
    bySpender = Map.toAscList ran.spent
    spawns = foldMap (toList . (.models) . snd) bySpender
    tokenLines =
        [ "- " <> spenderCount spender (length spent.models) <> ": " <> tokensText tokens
        | (spender, spent) <- bySpender
        , Just tokens <- [spent.tokens]
        ]
    -- A spawn that named no model ran on its harness's default.
    modelOf = fromMaybe (knownNonBlank "the default model")

{- | @464K in (92% cached) · 12K out@, in CLDR's short compact form: the
cached share of the input, which includes it, only when known and within
it. The output includes any reasoning.
-}
tokensText :: Tokens -> Text
tokensText tokens =
    compact tokens.input
        <> " in"
        <> foldMap
            (\share -> " (" <> tshow share <> "% cached)")
            (tokens.cached >>= (`percent` tokens.input))
        <> " · "
        <> compact tokens.output
        <> " out"

-- | @4 reviewers@: one spelling for the subagents line and the tokens lines.
spenderCount :: Spender -> Int -> Text
spenderCount spender n = case spender of
    Reviewers -> counted n "reviewer" "reviewers"
    Skeptic -> counted n "skeptic" "skeptics"
    Verifiers -> counted n "verifier" "verifiers"

{- | @This round: 12 raised → 9 kept → 3 proven · 6 unchecked@. Raised:
this round's findings, whatever the decision, and the reviewers' concerns the
lead discarded, as the Discarded section lists them, so none 'postable' hides;
a concern the lead raised as a finding counts once, as that finding. Kept:
this round's kept findings, each in one bucket by its verifier's verdict, so
the buckets sum to it. Earlier rounds' findings, carried in the view, count
nowhere.
-}
funnelLine ::
    Round ->
    [(Finding FindingId, Decision)] ->
    Int ->
    Map FindingId Verification ->
    Text
funnelLine current findings discardedConcerns verifications =
    "This round: "
        <> tshow (length thisRound + discardedConcerns)
        <> " raised → "
        <> tshow (length buckets)
        <> " kept"
        <> case tally buckets of
            [] -> ""
            counts ->
                " → "
                    <> Text.intercalate
                        " · "
                        [tshow n <> " " <> bucketText bucket | (bucket, n) <- counts]
  where
    thisRound =
        [entry | entry@(finding, _) <- findings, origin current finding.id == ThisRound]
    buckets =
        [ maybe
            Unchecked
            (CheckedAs . verificationCase)
            (Map.lookup finding.id verifications)
        | (finding, Kept _ _) <- thisRound
        ]

{- | Where a kept finding's checking stands in the funnel: a verifier's
verdict, the latest, which wins whatever its group's standing ('checking'),
or none yet, pending or never to come. Ordered as the funnel shows them.
-}
data Bucket = CheckedAs VerificationCase | Unchecked
    deriving stock (Eq, Ord)

bucketText :: Bucket -> Text
bucketText = \case
    CheckedAs case' -> verificationCaseText case'
    Unchecked -> "unchecked"

-- | Whole seconds, as @1h 2m 3s@: the hours and minutes from the first not zero.
durationText :: NominalDiffTime -> Text
durationText span' =
    Text.unwords
        [ tshow n <> unit
        | (n, unit) <-
            dropWhile ((== 0) . fst) [(hours, "h"), (minutes, "m")] <> [(seconds, "s")]
        ]
  where
    (minutesTotal, seconds) = (floor span' :: Integer) `divMod` 60
    (hours, minutes) = minutesTotal `divMod` 60

-- | Each value that occurs, in its order, with how often it occurs.
tally :: (Ord a) => [a] -> [(a, Int)]
tally = Map.toList . Map.fromListWith (+) . map (,1)

-- * Fitting

{- | A piece of the summary before it is text: fixed, or a section of whole
items that 'fitParts' may spill into later parts.
-}
data Part
    = Stays Text
    | Section {fold :: Fold, items :: [Item]}
    deriving stock (Eq, Show)

-- | One summary item and the comments posted with it, which 'fitParts' moves as one.
data Item = Item {text :: Text, comments :: [Comment], priority :: Priority}
    deriving stock (Eq, Show)

{- | Which items 'fitParts' places first, so their comments land in the
earliest part and lead its comments: the user's "inline first" for findings
the verifier proved.
-}
data Priority = ProvenFinding | InSummaryOrder
    deriving stock (Eq, Ord, Show)

partItems :: [Part] -> [Item]
partItems parts = concat [items | Section {items} <- parts]

-- | A part's comments, a 'ProvenFinding' item's first, else in summary order.
partComments :: [Part] -> [Comment]
partComments = foldMap (.comments) . sortOn (.priority) . partItems

-- | The comments on lines alone: 'commentsPerReview' bounds them, as 'postPart' does.
partInline :: [Part] -> [InlineComment]
partInline parts = [comment | OnLines comment <- partComments parts]

-- | A section shown open under its heading, or collapsed under its title.
data Fold = Open Text | Collapsed Text
    deriving stock (Eq, Show)

-- | A section of text items, which carry no comment.
section :: Fold -> [Text] -> Part
section fold texts =
    Section
        { fold
        , items = [Item {text, comments = [], priority = InSummaryOrder} | text <- texts]
        }

-- | The parts as Markdown, a blank line between each: a section with no item is left out.
partsText :: [Part] -> Text
partsText parts = Text.intercalate "\n\n" (foldMap partText parts)
  where
    partText = \case
        Stays text -> [text]
        Section {items = []} -> []
        Section {fold, items} -> [folded fold (map (.text) items)]
    folded = \case
        Open title -> Text.intercalate "\n\n" . (("### " <> title) :)
        Collapsed title -> collapsed title

{- | The parts spilled, in order, into as many as it takes, each within the
limit of bytes and 'commentsPerReview' comments. Items are placed by their
'Priority', then in order, so a 'ProvenFinding' never lands in a later part
than another item. Each item goes into its
section in the current part when it fits, else into the next part, which
opens with 'continued' and every section again, empty, so a section split
across parts goes on under its heading. Text is never cut, so no block,
comment or fence is left open, and no item is lost or parted from its
comments. An item too big for an empty part alone is cut to fit one
('cutTo'), so every part fits whenever what 'Stays' does and the limit holds
the item's markers. Part 1 keeps every part that 'Stays'.
-}
fitParts :: Int -> [Part] -> NonEmpty [Part]
fitParts limit parts =
    NonEmpty.reverse (foldl' placeItem (emptied parts :| []) indexed)
  where
    sections = [part | part@Section {} <- parts]
    indexed =
        sortOn
            ((.priority) . snd)
            [ (at, item) | (at, Section {items}) <- zip [0 :: Int ..] sections, item <- items
            ]
    next = Stays continued : emptied sections
    emptied = map $ \case
        Stays text -> Stays text
        Section {fold} -> Section {fold, items = []}
    placeItem (current :| done) (at, item)
        | fits (grown item) = grown item :| done
        | fits (fresh item) = fresh item :| current : done
        | fits (grown cut) = grown cut :| done
        | otherwise = fresh cut :| current : done
      where
        grown it = into at it current
        fresh it = into at it next
        -- The room an empty part leaves the item, whichever part takes it.
        cut = cutTo (limit - bodyBytes (partsText (fresh item {text = ""}))) item
    fits part =
        bodyBytes (partsText part) <= limit
            && length (partInline part) <= commentsPerReview
    into at item = snd . mapAccumL (add at item) 0
    add at item k = \case
        Stays text -> (k, Stays text)
        Section {fold, items} ->
            (k + 1, Section {fold, items = items <> [item | k == at]})

{- | An item cut to so many bytes, its comments kept. Its text through its
last marker line stays whole, so a finding still reads back; the rest is
cut on a character and ends as 'capped' ends a text. A finding's bullet
never needs it, as the text cap keeps it and its comment within an empty
part: a long note a reviewer wrote does. A cut through that note's fence
leaves it open for the rest of the part, a rare edge not worth parsing the
Markdown for.
-}
cutTo :: Int -> Item -> Item
cutTo room item =
    item {text = marked <> truncatedTo (room - bodyBytes marked) rest}
  where
    lines' = Text.splitOn "\n" item.text
    markedLines =
        length lines'
            - length (takeWhile (null . parseMarker . Text.strip) (reverse lines'))
    (marked, rest) = case markedLines of
        0 -> ("", item.text)
        _ ->
            ( Text.intercalate "\n" (take markedLines lines')
            , foldMap ("\n" <>) (drop markedLines lines')
            )
    truncatedTo budget raw
        | bodyBytes raw <= budget = raw
        | otherwise =
            truncation
                raw
                (prefixWithin (budget - bodyBytes (truncationNote (bodyBytes raw))) raw)

-- | The line a later part opens with: its place shows in its marker, never here.
continued :: Text
continued = "Continued review."

{- | A collapsed block. The blank lines after @</summary>@ and before
@</details>@ end the HTML block, so the body between reads as Markdown
(CommonMark 0.31.2 §4.6).
-}
collapsed :: Text -> [Text] -> Text
collapsed title body =
    detailsOpening title
        <> "\n\n"
        <> Text.intercalate "\n\n" body
        <> "\n\n</details>"

{- | Text indented to a list item's content, so it stays in its bullet
(CommonMark 0.31.2 §5.2).
-}
indented :: Text -> Text
indented =
    Text.intercalate "\n"
        . map (\l -> if Text.null l then l else "  " <> l)
        . Text.lines

-- | The line a collapsed block opens with, its title shown.
detailsOpening :: Text -> Text
detailsOpening title = "<details><summary>" <> title <> "</summary>"

-- * The finding header

{- | @🟠 Major · 🐛 Bug · Confirmed@: the severity, the category, and the
confidence of a category that has one. 'parseHeader' reads it back.
-}
header :: Severity -> Category -> Text
header severity category =
    Text.intercalate
        " · "
        ( [severityLabel severity, categoryShown (categoryCase category)]
            <> map confidenceLabel (toList (categoryConfidence category))
        )

-- | 'header' undone, each field by its label exactly.
parseHeader :: Text -> Maybe (Severity, CategoryCase, Maybe Confidence)
parseHeader line = case Text.splitOn " · " line of
    [severity, kind] ->
        (,,)
            <$> parseByName severityLabel severity
            <*> parseByName categoryShown kind
            <*> pure Nothing
    [severity, kind, confidence] ->
        (,,)
            <$> parseByName severityLabel severity
            <*> parseByName categoryShown kind
            <*> (Just <$> parseByName confidenceLabel confidence)
    _ -> Nothing

severityLabel :: Severity -> Text
severityLabel severity = emoji <> " " <> severityText severity
  where
    emoji = case severity of
        Blocker -> "🔴"
        Major -> "🟠"
        Minor -> "🟡"
        Nit -> "⚪"

categoryShown :: CategoryCase -> Text
categoryShown kind = emoji <> " " <> categoryLabel kind
  where
    emoji = case kind of
        BugCase -> "🐛"
        SecurityCase -> "🔒"
        DataIntegrityCase -> "💾"
        RequirementCase -> "📋"
        PerformanceCase -> "⚡"
        DesignCase -> "📐"
        RuleCase -> "📏"
        TestsCase -> "🧪"
        OtherCase -> "💬"

confidenceLabel :: Confidence -> Text
confidenceLabel = \case
    Confirmed -> "Confirmed"
    Potential -> "Potential"

-- | What a confidence claims, as the legend states it: one sentence.
confidenceMeaning :: Confidence -> Text
confidenceMeaning = \case
    Confirmed -> "an input traced, by reading the code, to a wrong result."
    Potential ->
        "the code allows an input that can reach a failure, under a stated assumption."

-- * The inline comment

{- | The header, the title, a group's places ('placesBlock'), the why's
first sentence as the impact, the fix, the rest of the why collapsed, then
the location and the marker. The places go before the why, so a reader that
caps the body keeps them.
-}
inlineBody :: Round -> Stage -> Maybe Text -> Kept -> Text
inlineBody posted stage places kept =
    Text.intercalate
        "\n\n"
        ( [ header (shownSeverity kept.treatment) kept.category
          , "**" <> reviewerText kept.finding.title <> "**"
          ]
            <> toList places
            <> commentDetail stage kept
            <> [ locationMarker kept.finding.location
                    <> "\n"
                    <> renderMarker (FindingMarker kept.finding.id posted kept.finding.exposure)
               ]
        )
        <> "\n"

{- | The impact, its label on a line above it if it has one, the fix and the
rest of the why collapsed: all a bullet does not show.
-}
commentDetail :: Stage -> Kept -> [Text]
commentDetail stage kept =
    [ foldMap (<> "\n") (checkingLabel stage kept.finding.location kept.treatment)
        <> reviewerText impact
    , "**Fix:** " <> reviewerText kept.finding.fix
    ]
        <> [collapsed whyTitle [reviewerText more] | Just more <- [rest]]
  where
    (impact, rest) = firstSentence (shownWhy kept.treatment kept.finding.why)

{- | The why as a comment shows it: a proven Potential finding was proven, so
its reviewer's leading proof word 'Potential' reads 'Confirmed', as its header
does. 'parseInline' undoes it ('readWhy'). Every other why shows as written.
-}
shownWhy :: Treatment -> NonBlank -> NonBlank
shownWhy = \case
    Treatment.Counts _ _ _ proof -> case proof of
        ProvenPotential _ -> swapProofWord "Potential" "Confirmed"
        ProvenConfirmed -> id
    Treatment.CountsPending _ -> id
    Treatment.CountsUnchecked _ _ -> id
    Treatment.Flagged _ -> id
    Treatment.Collapsed _ -> id

{- | 'shownWhy' undone, for a why whose comment shows a proven Potential's
reach. A reviewer's own leading @Confirmed@ there, or a lower-case
@potential@, reads back as @Potential@: rare, and only a later round's
context of the finding shifts.
-}
readWhy :: NonBlank -> NonBlank
readWhy = swapProofWord "Confirmed" "Potential"

{- | The text with its leading proof word @from@, in any case, made @to@ when
a @:@, a dash or a space follows it, the separator kept.
-}
swapProofWord :: Text -> Text -> NonBlank -> NonBlank
swapProofWord from to text = case Text.splitAt (Text.length from) raw of
    (word, rest)
        | Text.toLower word == Text.toLower from
            && any (`Text.isPrefixOf` rest) [":", " ", "\x2014"] ->
            knownNonBlank (to <> rest)
    _ -> text
  where
    raw = nonBlankText text

{- | What a finding's comment says of its checking: a proven one quotes its
evidence, an unproven blocker or major is flagged, and a finding never
checked says why once the review is verified, as every other finding then
was. Never in the header, so 'parseHeader' reads every header back; reviewer
text is one line, so a line of its own above the impact never reads as the
impact.
-}
checkingLabel :: Stage -> Location -> Treatment -> Maybe Text
checkingLabel stage shown = \case
    Treatment.Counts _ _ evidence proof ->
        Just (evidenceLine shown evidence <> proofLine proof)
    Treatment.CountsPending _ -> Nothing
    Treatment.CountsUnchecked _ why -> case stage of
        Verified -> Just (notVerifiedLabel why)
        Triaged -> Nothing
        Untriaged -> Nothing
    Treatment.Flagged _ -> Just unverifiedLabel
    Treatment.Collapsed _ -> Nothing

unverifiedLabel :: Text
unverifiedLabel = "*Unverified: the verifier could not prove it, so it does not block.*"

notVerifiedLabel :: Unchecked -> Text
notVerifiedLabel = \case
    VerifierGaveNone -> "*Not verified: a verifier ran but gave no verdict.*"
    NoVerifierRan -> "*Not verified: no verifier checked it.*"

{- | The line a verifier quoted as its proof, in a code span: never escaped,
so shown as copied, but 'capped', as one head-file line may be any length. Its
place follows when it is not the one the comment shows: only a pr-review's, as
'keptFinding' shows an engineer's review at the evidence.
-}
evidenceLine :: Location -> Evidence -> Text
evidenceLine shown evidence =
    evidenceTitle
        <> codeSpan (capped (nonBlankText quoted))
        <> (if at == shown then "" else " at " <> codeSpan (locationText at))
  where
    Quote quoted = evidence.quote
    at = evidenceLocation evidence

{- | Where a proven Potential finding's assumption holds: its reach, each
location in a code span. On the evidence's line, so 'parseInline' reads the
comment back unchanged.
-}
proofLine :: Proof -> Text
proofLine = \case
    ProvenConfirmed -> ""
    ProvenPotential reach -> assumptionAt reach

assumptionAt :: Reach -> Text
assumptionAt (Reach locations) =
    assumptionTitle
        <> Text.intercalate " → " (map (codeSpan . locationText) (toList locations))

evidenceTitle :: Text
evidenceTitle = "**Evidence:** "

assumptionTitle :: Text
assumptionTitle = " · **Assumption holds at:** "

whyTitle :: Text
whyTitle = "Why this was flagged"

{- | The text's first sentence, and the rest when there is more: it ends at
the first @.@, @!@ or @?@ a space and more text follow. The two joined by
one space give the text back. A sentence end inside a code span splits it
too: rare, and only its look suffers.
-}
firstSentence :: NonBlank -> (NonBlank, Maybe NonBlank)
firstSentence text = case ends of
    at : _ ->
        ( knownNonBlank (Text.take (at + 1) raw)
        , Just (knownNonBlank (Text.drop (at + 2) raw))
        )
    [] -> (text, Nothing)
  where
    raw = nonBlankText text
    chars = Text.unpack raw
    ends =
        [ at
        | (at, (end, space, next)) <-
            zip [0 ..] (zip3 chars (drop 1 chars) (drop 2 chars))
        , end `elem` ['.', '!', '?']
        , space == ' '
        , not (isSpace next)
        ]

{- | An inline comment's body read back into its finding, at the location
and with the round its markers name: 'inlineBody' undone. A group's comment
reads back as its anchor, its places dropped.
-}
parseInline :: Text -> Maybe (Finding FindingId, Round)
parseInline body = case withoutPlaces (Text.splitOn "\n\n" (Text.strip body)) of
    [heading, bold, impact, fix', markers] -> readBack heading bold impact fix' Nothing markers
    [heading, bold, impact, fix', opened, more, closed, markers]
        | opened == detailsOpening whyTitle
            && closed == "</details>" ->
            readBack heading bold impact fix' (Just more) markers
    _ -> Nothing
  where
    readBack heading bold impact fix' more markers = do
        (severity, _, _) <- parseHeader heading
        (location, fid, posted, exposure) <- case Text.lines markers of
            [located, marked] -> do
                location <- parseLocationMarker located
                FindingMarker fid posted exposure <- parseMarker marked
                pure (location, fid, posted, exposure)
            _ -> Nothing
        title <-
            unescapeReviewerText =<< (Text.stripPrefix "**" bold >>= Text.stripSuffix "**")
        (opening, reached) <- case Text.lines impact of
            [above, said]
                | above `elem` unverifiedLabel : map notVerifiedLabel [minBound .. maxBound]
                    || evidenceTitle `Text.isPrefixOf` above ->
                    (,assumptionTitle `Text.isInfixOf` above) <$> unescapeReviewerText said
            [said] -> (,False) <$> unescapeReviewerText said
            _ -> Nothing
        rest <- traverse unescapeReviewerText more
        why <-
            (if reached then readWhy else id)
                <$> parseNonBlank (nonBlankText opening <> foldMap ((" " <>) . nonBlankText) rest)
        fix <- unescapeReviewerText =<< Text.stripPrefix "**Fix:** " fix'
        pure
            ( Finding {id = fid, location, severity, title, why, fix, exposure}
            , posted
            )
    -- Only the places' shape drops the third block: their heading, then list
    -- items. The impact it would otherwise be is one line of reviewer text,
    -- or a label then that line, so it never has that shape.
    withoutPlaces = \case
        heading : bold : places : rest | isPlaces places -> heading : bold : rest
        blocks -> blocks
    isPlaces block = case Text.lines block of
        heading : item : items ->
            "**Found in " `Text.isPrefixOf` heading
                && " places:**" `Text.isSuffixOf` heading
                && all ("- " `Text.isPrefixOf`) (item : items)
        _ -> False

-- * The location marker

{- | Where a finding sits, hidden: @<!-- review-location: src/a.ts:42-48 -->@.
The path is percent-encoded (RFC 3986 §2.1) past its unreserved characters
and slashes, so neither a @-->@ nor a colon in it ends the comment or the
path early.
-}
locationMarker :: Location -> Text
locationMarker location =
    "<!-- review-location: "
        <> escapedPath (locationPath location)
        <> case location of
            InFile _ -> ""
            AtLines _ lines' -> ":" <> linesText lines'
        <> " -->"

{- | A path percent-encoded (RFC 3986 §2.1) past its unreserved characters
and slashes, a non-ASCII character as its UTF-8 bytes. On purpose it also
encodes the @:@, @\@@ and sub-delims a URL path may hold bare: one escaper
for the location marker, where a colon must not end the path, and for a
permalink, which GitHub decodes either way.
-}
escapedPath :: Path -> Text
escapedPath path = Text.pack (escapeURIString unescaped (Text.unpack (pathText path)))
  where
    unescaped c = isUnreserved c || c == '/'

parseLocationMarker :: Text -> Maybe Location
parseLocationMarker line = do
    inner <-
        Text.stripPrefix "<!-- review-location: " line >>= Text.stripSuffix " -->"
    let (encoded, colonLines) = Text.breakOn ":" inner
    path <- parsePath (Text.pack (unEscapeString (Text.unpack encoded)))
    case Text.stripPrefix ":" colonLines of
        Nothing -> Just (InFile path)
        Just lines' -> AtLines path <$> readLines lines'

-- * Reading a summary back

-- | A summary bullet read back: all a 'bullet' shows of its finding.
data PostedBullet = PostedBullet
    { id :: FindingId
    , posted :: Round
    , severity :: Severity
    , title :: NonBlank
    , location :: Location
    , exposure :: Stated
    }
    deriving stock (Eq, Show)

{- | Each marker on a line of its own in a posted summary, with the bullet's
three lines above it read back, in order. A bullet that does not read back,
one an older renderer wrote among them, is 'Left' with its lines as posted.
Reviewer text holds no marker, so every marker is a bullet's.
-}
parseBullets :: Text -> [Either Text PostedBullet]
parseBullets summary =
    [ maybe
        (Left (Text.intercalate "\n" (above <> [line])))
        Right
        (parseBullet fid posted exposure above)
    | (at, line) <- zip [0 ..] lines'
    , let above = drop (at - 3) (take at lines')
    , Just (FindingMarker fid posted exposure) <- [parseMarker (Text.strip line)]
    ]
  where
    lines' = Text.lines summary

-- | 'bullet' undone.
parseBullet :: FindingId -> Round -> Stated -> [Text] -> Maybe PostedBullet
parseBullet fid posted exposure = \case
    [heading, linked, located] -> do
        (severity, _, _) <- parseHeader =<< Text.stripPrefix "- " heading
        (shown, afterText) <- linkEnd . Text.unpack =<< Text.stripPrefix "  [" linked
        -- A diff anchor holds no parenthesis: a URL, @#diff-@ and hex digits.
        let (_, tagged) = Text.breakOn ") · " (Text.pack afterText)
        guard (tagged == ") · " <> tagText (origin posted fid))
        title <- unescapeLinkText (Text.pack shown)
        location <- parseLocationMarker (Text.strip located)
        pure PostedBullet {id = fid, posted, severity, title, location, exposure}
    _ -> Nothing

-- | Link text up to its first @]@ no backslash escapes, and what follows it.
linkEnd :: String -> Maybe (String, String)
linkEnd = \case
    '\\' : c : rest -> first (\shown -> '\\' : c : shown) <$> linkEnd rest
    ']' : rest -> Just ("", rest)
    c : rest -> first (c :) <$> linkEnd rest
    [] -> Nothing

-- * Escaping

{- | One line of text in a code span, shown as written (CommonMark 0.31.2
§6.1): a path, or a quote of any line. The fence is one backtick longer than
the longest backtick run inside, so none ends the span early. A space pads
both sides when the text starts or ends with a backtick, which would join the
fence, or starts and ends with a space, which the span strips; an all-space
text is never stripped, so it gets none. A backslash escape shows literally
in a span, so the text gets none. It pings no one ('pingless'), and a @<!--@
gets a zero-width space, so it never spells a marker to a reader of the raw
body. A path holds no backtick ('parsePath'), so its span is one backtick
each side.
-}
codeSpan :: Text -> Text
codeSpan text = fence <> pad <> markerless (pingless text) <> pad <> fence
  where
    fence = Text.replicate (longestBacktickRun text + 1) "`"
    pad
        | "`" `Text.isPrefixOf` text || "`" `Text.isSuffixOf` text = " "
        | " " `Text.isPrefixOf` text
            && " " `Text.isSuffixOf` text
            && Text.any (/= ' ') text =
            " "
        | otherwise = ""
    markerless = Text.replace "<!--" (Text.pack ['<', zeroWidthSpace, '!', '-', '-'])

{- | Reviewer or lead text, made safe to post: it pings no one ('pingless'),
it can neither open a comment nor close one, so it cannot forge or hide a
marker, nor open or close a collapsed block, and a line it starts can open no
code fence or HTML block that would swallow the rest (CommonMark 0.31.2 §4.5,
§4.6). The text is one line, as 'NonBlank' holds it. Trap: an escaped @<!--@
inside a code span shows as @&lt;!--@.
-}
reviewerText :: NonBlank -> Text
reviewerText = leading . html . pingless . capped . Text.stripStart . nonBlankText
  where
    leading text
        | startsBlockEscaped text = "\\" <> text
        | otherwise = text

{- | 'reviewerText' undone, each step in reverse order: its inverse but for
leading spaces, which it strips.
-}
unescapeReviewerText :: Text -> Maybe NonBlank
unescapeReviewerText = parseNonBlank . unpingless . unhtml . leading
  where
    leading text = case Text.stripPrefix "\\" text of
        Just rest | startsBlockEscaped rest -> rest
        _ -> text

{- | Whether a line starting with the text, its leading backslashes dropped,
opens a block: 'reviewerText' escapes it with one more backslash, so a text
that already starts with one reads back whole.
-}
startsBlockEscaped :: Text -> Bool
startsBlockEscaped = startsBlock . Text.dropWhile (== '\\')

{- | Reviewer text as a link's text: 'reviewerText''s escapes, with every
backslash, backtick and bracket backslash-escaped, so it neither ends the
link text nor opens a code span that would hide its end (CommonMark 0.31.2
§2.4, §6.3).
-}
linkText :: NonBlank -> Text
linkText = brackets . html . pingless . capped . Text.stripStart . nonBlankText
  where
    brackets =
        Text.concatMap
            (\c -> if c `elem` linkSpecial then Text.pack ['\\', c] else Text.singleton c)

-- | 'linkText' undone, as near its inverse as 'unescapeReviewerText' is.
unescapeLinkText :: Text -> Maybe NonBlank
unescapeLinkText = parseNonBlank . unpingless . unhtml . Text.pack . unbracket . Text.unpack
  where
    unbracket = \case
        '\\' : c : rest | c `elem` linkSpecial -> c : unbracket rest
        c : rest -> c : unbracket rest
        [] -> []

linkSpecial :: [Char]
linkSpecial = ['\\', '`', '[', ']']

{- | Raw model-written text cut to 'textCap' bytes, on a character, with how
many bytes it cut: escaped later, it still bounds the body it lands in.
-}
capped :: Text -> Text
capped raw
    | bodyBytes raw <= textCap = raw
    | otherwise = truncation raw (prefixWithin textCap raw)

-- | The kept start of a text, then how many bytes of it were cut.
truncation :: Text -> Text -> Text
truncation raw kept = kept <> truncationNote (bodyBytes raw - bodyBytes kept)

truncationNote :: Int -> Text
truncationNote cut = "... (truncated, " <> tshow cut <> " bytes)"

{- | The raw bytes of one model-written text. Escaping grows a byte to 4 at
most (an at sign or @&@ gains a 3-byte zero-width space, 'pingless'), and
one body holds at most 5 such texts: a title, the why's first sentence and
its rest, a fix and a quote. So they take at most 5/6 of a body, which
leaves a sixth for headers, links and markers: any one finding's bullet
and comment always fit an empty part.
-}
textCap :: Int
textCap = bodyLimit `div` (escapeGrowth * (textsPerBody + 1))
  where
    escapeGrowth = 4
    textsPerBody = 5

{- | Model-written text that pings no one, wherever it lands: code span,
fence, URL, HTML tag or plain text. A zero-width space follows every at sign,
the fullwidth and small ones too, and every @&@, so no character reference
(@&#64;@, @&commat;@) can spell one (CommonMark 0.31.2 §2.5). GitHub links a
mention only when a name follows its at sign directly. The space is a raw
character, not Renovate's @&#8203;@: an entity shows as written in code, so
it would have to tell code apart, and a backslash before the @\@@ or a
backtick in an autolink or tag would fool it. The cost: a URL or an email
address with an at sign or @&@ no longer links, and a copied name holds the
space.
-}
pingless :: Text -> Text
pingless =
    Text.concatMap
        ( \c -> if c `elem` spaced then Text.pack [c, zeroWidthSpace] else Text.singleton c
        )

-- | 'pingless' undone: the space after each character it spaced, and only that.
unpingless :: Text -> Text
unpingless = Text.pack . go . Text.unpack
  where
    go = \case
        c : space : rest | c `elem` spaced, space == zeroWidthSpace -> c : go rest
        c : rest -> c : go rest
        [] -> []

-- | The at signs, and @&@, which starts a character reference.
spaced :: [Char]
spaced = ['@', '＠', '﹫', '&']

zeroWidthSpace :: Char
zeroWidthSpace = '\x200B'

-- | No @<!--@, @-->@, @<details@ nor @</details@ left in the text.
html :: Text -> Text
html = Text.replace "-->" "--&gt;" . openers "<" "&lt;"

unhtml :: Text -> Text
unhtml = openers "&lt;" "<" . Text.replace "--&gt;" "-->"

-- | Each @from@ before text that 'opens' a comment or a collapsed block, as @to@.
openers :: Text -> Text -> Text -> Text
openers from to text = case Text.splitOn from text of
    start : rest ->
        start <> foldMap (\part -> (if opens part then to else from) <> part) rest
    [] -> text

-- | Whether a line starting with the text opens a code fence or an HTML block.
startsBlock :: Text -> Bool
startsBlock text = any (`Text.isPrefixOf` text) ["```", "~~~", "<"]

-- | Whether text after a @<@ opens or closes a comment or a collapsed block.
opens :: Text -> Bool
opens part = any (`Text.isPrefixOf` Text.map toLower part) ["!--", "details", "/details"]
