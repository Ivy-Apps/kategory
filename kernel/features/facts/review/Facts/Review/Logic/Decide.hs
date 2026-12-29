{- | What the kernel checks of a review before it logs an event, and the
events it plants reviewers by: the command asks here, the fold never does
("Facts.Review.Logic.Evolve"), so a log written under older rules replays.
-}
module Facts.Review.Logic.Decide (
    -- * Shards
    plannable,
    maxShardFiles,
    deferrable,
    planHolds,
    unassigned,

    -- * Reviewers
    planting,
    pastCap,
    shardsFit,
    unplanned,
    spent,

    -- * Triage
    TriageRefusal (..),
    LineAtHead (..),
    discards,
    falsePositives,
    triageRefusal,

    -- * Verdicts
    VerifyRefusal (..),
    verdictRefusal,
    quoteRefusal,
    renderRefusal,
    Ruling (..),
    rulingOf,
    Quoted (..),
    quoteRefusalIn,
) where

import Data.Either (rights)
import Data.Foldable (find, toList)
import Data.List (genericLength)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Plan.Work (
    AsSpan (..),
    Kind (..),
    SpanRefusal (SpanGraph),
    Work (breakdown),
 )
import Engine.Plan.Work qualified as Work
import Facts.Review.Data.Derived.ReviewLog (
    Logged (..),
    OrderedShard (..),
    ReviewLog (..),
    Triage (..),
 )
import Facts.Review.Data.Derived.Work (
    PastCap (..),
    ReviewerWork,
    SlotEdit (..),
 )
import Facts.Review.Data.Stored.Finding (
    Category (Requirement),
    ConcernId,
    Confidence (..),
    Decision (..),
    Discard (..),
    DiscardReason (..),
    DropReason (..),
    Finding (..),
    FindingId,
    LineCount (..),
    Location,
    Severity,
    Undecided (..),
    blocking,
    categoryConfidence,
    dropsOutside,
    lineAt,
    locationText,
    severityText,
 )
import Facts.Review.Data.Stored.Finding qualified as Finding
import Facts.Review.Data.Stored.Raise (RaisedIn (..))
import Facts.Review.Data.Stored.Reviewer (
    LockedReviewer,
    Reviewer (..),
    ReviewerId (..),
    laneOf,
 )
import Facts.Review.Data.Stored.Shard (Shard (..), ShardScope (..))
import Facts.Review.Data.Stored.Slot (Placed (..), Slot (..))
import Facts.Review.Data.Stored.Slot qualified as Slot
import Facts.Review.Data.Stored.Source (Change (..), Diff (..), DiffFile (..))
import Facts.Review.Data.Stored.Verification (
    Evidence (..),
    Verification (..),
 )
import Facts.Review.Data.Stored.Verification qualified as Verification
import Facts.Review.Logic.Evolve (ReviewerRefusal (..), kind, liveSlots)
import Facts.Review.Logic.Log (
    ReadOf (..),
    Refusal (..),
    covers,
    diffFiles,
    diffOf,
    gatheredHunks,
    outsideDiff,
    shardFiles,
    toCover,
    toPlan,
 )
import Facts.Review.Logic.Seed (plants, readings, shardsPerReviewer)
import Facts.Review.Logic.Verification (evidenceLocation, quoteText, quotes)
import Facts.Review.Logic.Verification qualified as Verification
import Numeric.Natural (Natural)
import Shared.Stored.FilePath (FileAt (..), Line, Path, pathText)
import Shared.Stored.FilePath qualified as Finding (FileAt (..))
import Shared.Stored.Fuel (Fuel, atFuel)
import Shared.Stored.Id (newShardId, seamsShard)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.StepArtifact (RunFlow)
import Shared.Stored.Words (tshow)

{- | Refused for a shard @state shard add@ must not plan: a tests-only
'seamsShard', one covering more than 'maxShardFiles' files of the diff to
plan ('shardFiles'), or one porting from a path neither in the checkout,
as the caller read it (@onDisk@), nor covering a file the diff deletes.
Checked as the shard is added, never in the fold, so an older log, whose
shards held any number of files, replays.
-}
plannable :: (Path -> Bool) -> Shard -> ReviewLog -> Either Refusal ()
plannable onDisk shard log'
    | shard.id == seamsShard, TestsOnly <- shard.scope = Left (SeamsTests shard)
    | Just missing <- nonEmpty (filter (not . ported) shard.ports) =
        Left (PortsMissing shard missing)
    | otherwise = readable (ReadShard shard) (shardFiles log' shard)
  where
    ported path = onDisk path || any (covers path) deleted
    deleted = [file.path | file <- diffFiles log', file.change == Deleted]

{- | Refused when a read holds more than 'maxShardFiles' files. A deferral
only shrinks a read, as none is undone, so a read that fits stays so.
-}
readable :: ReadOf -> [Path] -> Either Refusal ()
readable read' files = case nonEmpty files of
    Just some | length some > maxShardFiles -> Left (ShardTooLarge read' some)
    _ -> Right ()

{- | The most files of the diff a shard covers: a reviewer reads its whole
shard within its tool-call budget and still follows related code.
-}
maxShardFiles :: Int
maxShardFiles = 12

{- | Refused for a deferral @state shard defer@ must not log: of a path that
covers no file a reviewer would read ('toCover'). Checked as it is recorded,
never in the fold, so every log replays.
-}
deferrable :: Path -> ReviewLog -> Either Refusal ()
deferrable path log'
    | any (covers path) (toCover log') = Right ()
    | otherwise = Left (NothingToDefer path)

{- | The laws a plan of shards keeps as its reviewers are planted: every
file of the diff in some shard, every path assigned covering a file of it,
and a plan of two or more holding 'seamsShard'. A plan of no shard
reviews the whole diff, so it holds while one reviewer reads it whole
('maxShardFiles'); a review that gathered no diff index has no file to
cover. Checked as @review_plan.done@ is recorded, never in the fold, so
every log replays.
-}
planHolds :: ReviewLog -> Either Refusal ()
planHolds log' = case Map.elems log'.plan of
    [] -> readable ReadWhole (toPlan log')
    shards@(first : rest) -> diffCovered shards *> seamsPlanned (first :| rest)
  where
    diffCovered shards = case diffOf log' of
        Just diff ->
            refusedFor Unmatched (unmatched diff.files shards)
                *> refusedFor Unassigned (unassigned (toPlan log') shards)
        Nothing -> Right ()
    seamsPlanned shards = case shards of
        _ :| _ : _ | seamsShard `notElem` fmap (.id) shards -> Left (SeamsMissing shards)
        _ -> Right ()
    refusedFor refusal = maybe (Right ()) (Left . refusal) . nonEmpty

{- | The files of the diff to plan ('toPlan') that no shard's assigned path
covers ('covers'). Shards may overlap.
-}
unassigned :: [Path] -> [Shard] -> [Path]
unassigned files shards =
    [ path
    | path <- files
    , not (any (any (`covers` path) . (.assigned)) shards)
    ]

-- | The paths assigned that cover no file of the diff, generated or not.
unmatched :: [DiffFile] -> [Shard] -> [Path]
unmatched files shards =
    [ assigned
    | shard <- shards
    , assigned <- toList shard.assigned
    , not (any (covers assigned . (.path)) files)
    ]

{- | The events that plant a review's plan, its shards in order each with
its scope ('Facts.Review.Logic.Log.shardOrder'): each live group reviewer
dropped, then on each shard in order a reviewer for each locked lane it
lacks there whose slots start on it ('readings') and that 'plants' on its
scope, and, on 'seamsShard', else on the only shard, one per group,
numbered past every group the plan ever had, so no id comes back. The
locked slots planted stay.
-}
planting ::
    NonEmpty OrderedShard ->
    [LockedReviewer] ->
    [NonEmpty RequirementId] ->
    ReviewerWork ->
    [SlotEdit]
planting shards locked groups work =
    [DropSlot slot | slot@Slot {reviewer = GroupId _} <- live]
        <> [PlantSlot (Placed reviewer shard) | (shard, reviewer) <- new]
  where
    live = liveSlots work
    kept = [slot | slot@Slot {reviewer = LaneId _} <- live]
    order = [shard.ref | shard <- toList shards]
    newOn shard scope =
        [ Locked reviewer
        | reviewer <- locked
        , let lane = laneOf reviewer
              reach = shardsPerReviewer lane
        , plants scope reach
        , shard `elem` map NonEmpty.head (readings reach order)
        , Slot (LaneId lane) shard `notElem` kept
        ]
            <> [ Grouped n group
               | shard == groupsOn
               , (n, group) <- zip [next ..] groups
               ]
    -- A plan of two or more shards holds seams ('planHolds').
    groupsOn =
        fromMaybe (NonEmpty.head shards).ref (find (== Slot.Planned seamsShard) order)
    new =
        [ (shard.ref, reviewer)
        | shard <- toList shards
        , reviewer <- newOn shard.ref shard.shardScope
        ]
    next =
        1
            + maximum
                (0 : [n | Slot {reviewer = GroupId n} <- live <> Set.toList work.dropped])

{- | The plan these reviewers' events leave, past the cap of live slots at
this Fuel: checked as they are recorded, never in the fold.
-}
pastCap :: Fuel -> [SlotEdit] -> ReviewerWork -> Maybe PastCap
pastCap fuel edits work = case compare slots (toInteger cap) of
    GT -> Just (PastCap (fromInteger slots) cap)
    EQ -> Nothing
    LT -> Nothing
  where
    cap = atFuel fuel kind.runsAs.perPlan
    slots =
        genericLength (Work.nodesOf kind work)
            + genericLength [() | PlantSlot _ <- edits]
            - genericLength [() | DropSlot _ <- edits]

{- | The most shards a fresh plan of these locked lanes and groups may have
within the cap at this Fuel, as 'planting' plants it, paired lanes on two
shards a slot: one shard alone, or named shards and 'seamsShard'. None
when even one shard is past the cap.
-}
shardsFit :: Fuel -> [LockedReviewer] -> [NonEmpty RequirementId] -> Natural
shardsFit fuel locked groups =
    genericLength (takeWhile fits [1 .. 2 * atFuel fuel kind.runsAs.perPlan])
  where
    -- A paired lane's slot reads two shards, so past twice the cap no plan fits.
    fits count =
        isNothing
            (pastCap fuel (planting (freshPlan count) locked groups Work.empty) Work.empty)
    freshPlan count =
        fmap
            (\shard -> OrderedShard (Slot.Planned shard) Whole)
            (NonEmpty.prependList (rights (map named [1 .. count - 1])) (seamsShard :| []))
    -- "s1", "s2": one word each, so every one is a shard id.
    named n = newShardId ("s" <> tshow (n :: Natural))

{- | A worker's record naming this slot, refused when the plan holds
reviewers but not this slot: checked as it is recorded, since the fold
skips it ('Facts.Review.Logic.Evolve.sent'). A run with no reviewer planted
refuses none: a review-lead working as another run's worker spawns reviewers
its run never planted.
-}
unplanned :: Slot -> ReviewerWork -> Maybe ReviewerRefusal
unplanned slot work = case (work.breakdown, Work.lookupNode kind work slot) of
    (Just _, Nothing) -> Just (SpanRefused (SpanGraph (Work.Unknown slot)))
    (Just _, Just _) -> Nothing
    (Nothing, _) -> Nothing

{- | Why the slot takes no further worker, as 'Facts.Review.Logic.Evolve.sent'
refuses one before its span is logged.
-}
spent :: Fuel -> Slot -> ReviewerWork -> Maybe ReviewerRefusal
spent fuel reviewer work = case Work.lookupNode kind work reviewer of
    Just _ ->
        either (Just . SpanRefused) (const Nothing) $
            Work.admits kind fuel reviewer (Work.versionOf work reviewer) work
    Nothing -> Nothing

{- | Why a triage's decisions do not hold, checked by the command before it
logs them: the fold takes any, so every log replays.
-}
data TriageRefusal
    = -- | A finding kept as showing this requirement not met, which is no live requirement the review checks.
      NoLiveRequirement Undecided RequirementId
    | -- | A duplicate of this finding, which neither this triage nor an earlier one keeps.
      DuplicateNotKept Undecided FindingId
    | -- | Any decision but @outside_diff@ on a finding this location puts outside the diff ('outsideDiff').
      NotInDiff FindingId Location
    | -- | A false positive whose path holds no file at the reviewed head.
      NoFileAtHead Undecided Path
    | -- | A false positive whose line is past the end of its file, this long at the reviewed head.
      PastFileEnd Undecided Path Line LineCount
    deriving stock (Eq, Show)

-- | A false positive's evidence, beside its file at the reviewed head as git reads it.
data LineAtHead = LineAtHead {target :: Undecided, path :: Path, line :: Line, file :: FileAt}
    deriving stock (Eq, Show)

-- | Each discard of a triage's decisions on findings and its drops of concerns, in order.
discards ::
    [(FindingId, Decision)] -> [(ConcernId, Discard)] -> [(Undecided, Discard)]
discards findings concerns =
    [(OnFinding fid, discard) | (fid, Dropped (Discarded discard)) <- findings]
        <> [(OnConcern cid, discard) | (cid, discard) <- concerns]

-- | Each false positive's evidence the discards name, which the command reads at the reviewed head.
falsePositives :: [(Undecided, Discard)] -> [(Undecided, Path, Line)]
falsePositives given =
    [(target, path, line) | (target, Discard (FalsePositive path line) _) <- given]

{- | The first decision of a triage that does not hold, if any: any but
@outside_diff@ on this round's finding outside the diff ('outsideDiff'),
which would bring back one the kernel dropped; a keep whose requirement is
not one of the live ones the review checks, as a verdict's must be; a
duplicate whose finding the triage's own decisions, the last on it winning,
or else the log, do not keep; or a false positive whose line is not at the
reviewed head. As a kept finding is never a duplicate, no chain of
duplicates cycles.
-}
triageRefusal ::
    RunFlow ->
    -- | The live requirements the review checks, by id.
    [RequirementId] ->
    ReviewLog ->
    [(FindingId, Decision)] ->
    [(ConcernId, Discard)] ->
    [LineAtHead] ->
    Maybe TriageRefusal
triageRefusal flow live log' findings concerns atHead =
    listToMaybe
        ( [ NotInDiff fid logged.finding.location
          | (fid, decision) <- findings
          , not (dropsOutside decision)
          , Just logged@Logged {place = ThisRound _ _} <- [Map.lookup fid log'.found]
          , outsideDiff flow (gatheredHunks log') logged.finding.location
          ]
            <> [ NoLiveRequirement (OnFinding fid) rid
               | (fid, Kept _ (Requirement rid)) <- findings
               , rid `notElem` live
               ]
            <> [ DuplicateNotKept target original
               | (target, Discard (Duplicate original) _) <- discards findings concerns
               , not (kept original)
               ]
            <> mapMaybe missingLine atHead
        )
  where
    kept fid = case lookup fid (reverse findings) of
        Just decision -> keeps decision
        Nothing -> case (.triage) <$> Map.lookup fid log'.found of
            Just (Triaged decision) -> keeps decision
            Just Untriaged -> False
            Nothing -> False
    keeps = \case
        Kept _ _ -> True
        Dropped _ -> False

-- | The refusal a cited line meets at the PR head: its file is not there, or ends before it.
missingLine :: LineAtHead -> Maybe TriageRefusal
missingLine checked = case checked.file of
    Absent -> Just (NoFileAtHead checked.target checked.path)
    Present ls -> case lineAt checked.line ls of
        Just _ -> Nothing
        Nothing ->
            Just
                . PastFileEnd checked.target checked.path checked.line
                . LineCount
                . fromIntegral
                $ length ls

-- | Why the kernel refuses one verdict.
data VerifyRefusal
    = -- | Triage did not keep the finding.
      NotKept
    | -- | A Proven Potential finding with no reach to the line that makes its assumption true.
      NoAssumption
    | -- | A Proven Major or Blocker with no reach.
      NoReach Severity
    | -- | The quote is not on that line.
      QuoteNotAt Evidence
    | -- | The file is not at head, nor at base when the diff deleted it.
      FileAbsent Evidence
    | -- | The diff deleted the file, and no base commit is known to read it at.
      NoBase Evidence
    deriving stock (Eq, Show)

-- | The refusal a verdict meets from its finding's triage decision alone, before any file is read.
verdictRefusal :: Maybe Decision -> Verification -> Maybe VerifyRefusal
verdictRefusal decision verification = case decision of
    Just (Kept _ category) -> reachRefusal category verification
    Just (Dropped _) -> Just NotKept
    Nothing -> Just NotKept

{- | A Proven Potential finding must point at the line that makes its
assumption true, and a Proven Major or Blocker must say how input reaches it.
-}
reachRefusal :: Category -> Verification -> Maybe VerifyRefusal
reachRefusal category = \case
    Proven severity _ Nothing _ -> case categoryConfidence category of
        Just Potential -> Just NoAssumption
        Just Confirmed -> severityReach severity
        Nothing -> severityReach severity
    Proven _ _ (Just _) _ -> Nothing
    Unproven _ -> Nothing
    Disproven _ _ -> Nothing
  where
    severityReach severity = case blocking severity of
        Left _ -> Nothing
        Right _ -> Just (NoReach severity)

{- | Refused unless the quote is on the evidence's line among the file's
lines ('quotes'). One line only; a line past the end holds no quote.
-}
quoteRefusal :: Evidence -> [Text] -> Maybe VerifyRefusal
quoteRefusal evidence fileLines
    | any (evidence.quote `quotes`) (lineAt evidence.line fileLines) = Nothing
    | otherwise = Just (QuoteNotAt evidence)

-- | One sentence a verifier reads to fix its verdict.
renderRefusal :: VerifyRefusal -> Text
renderRefusal = \case
    NotKept -> "triage did not keep this finding, so it takes no verdict"
    NoAssumption ->
        "a Proven Potential finding needs a reach: the line that makes its assumption true, not the flagged line"
    NoReach severity ->
        "a Proven "
            <> severityText severity
            <> " needs a reach: the locations from an entry point to the flagged line. \
               \An entry point with no caller, such as a CLI or a script, is its own reach: \
               \the lines that read argv or main, or the workflow step or cron line that runs it"
    QuoteNotAt evidence ->
        "the quote `"
            <> quoteText evidence.quote
            <> "` is not on "
            <> evidenceAt evidence
    FileAbsent evidence ->
        "no file " <> pathText evidence.path <> " to quote at " <> evidenceAt evidence
    NoBase evidence ->
        "the diff deleted "
            <> pathText evidence.path
            <> ", and no base commit is known to read "
            <> evidenceAt evidence
            <> " at"

evidenceAt :: Evidence -> Text
evidenceAt = locationText . evidenceLocation

-- | A verdict ruled on before any file is read, or the evidence it still must quote.
data Ruling
    = Ruled (Either VerifyRefusal Verification.Verification)
    | ToQuote Verification.Evidence Verification.Verification

rulingOf :: Maybe Finding.Decision -> Verification.Verification -> Ruling
rulingOf decision verdict = case (verdictRefusal decision verdict, Verification.evidenceOf verdict) of
    (Just refusal, _) -> Ruled (Left refusal)
    (Nothing, Nothing) -> Ruled (Right verdict)
    (Nothing, Just evidence) -> ToQuote evidence verdict

-- | The file a quote is read in: at a commit, or none as no base commit is known.
data Quoted = NoBaseCommit | ReadAt Finding.FileAt

quoteRefusalIn ::
    Verification.Evidence -> Quoted -> Maybe VerifyRefusal
quoteRefusalIn evidence = \case
    NoBaseCommit -> Just (NoBase evidence)
    ReadAt Finding.Absent -> Just (FileAbsent evidence)
    ReadAt (Finding.Present fileLines) -> quoteRefusal evidence fileLines
