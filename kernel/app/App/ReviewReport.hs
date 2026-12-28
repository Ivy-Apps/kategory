{- | A review run as @state report review@ states it: the run, its PR, the
commit and round it reviewed, and once the run finished, its review. Each
finding is stated in SARIF 2.1.0's terms: how it stands against the earlier
rounds, how bad it is, and where the posted review shows it, or that the
lead suppressed it. The JSON is 'schemaName''s.
-}
module App.ReviewReport (
    ReviewReport (..),
    reportHead,
    Outcome (..),
    Unfinished (..),
    Latest (..),
    reviewReport,
    runFacts,
    statusOf,
    progressOf,
    postPlan,
    Format (..),
    printed,
    BaselineState (..),
    Level (..),
    level,
    Shown (..),
    Reported (..),
    KeptWeighed (..),
    DroppedWeighed (..),
    reported,
    verificationName,
    schemaName,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Aeson (Value, object, (.=))
import Data.Aeson qualified as Aeson
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (diffUTCTime)
import Engine.Graph.Flow (AgentRole)
import Engine.Run.Stored.Event (Start (..))
import Engine.Run.Stored.Span (Model (..), SpanStart (..), Usage (..), isSpawn)
import Facts.Review.Data.Stored.Finding (
    Category (..),
    Decision (..),
    Discard (..),
    DiscardReason (..),
    DropReason (..),
    Finding (..),
    FindingId,
    Location (..),
    MergeVerdict (..),
    NonBlocking (..),
    Origin (..),
    Progress (..),
    Round,
    Severity (..),
    Shortfall (..),
    Stage,
    Stated,
    Verdict (..),
    blocking,
    categoryCase,
    categoryCaseText,
    confidenceText,
    cweNumber,
    dropReasonCase,
    dropReasonCaseLabel,
    dropReasonCaseText,
    findingIdText,
    fingerprint,
    fingerprintText,
    lane,
    linesEnd,
    linesStart,
    origin,
    roundText,
    severityName,
    statedName,
 )
import Facts.Review.Data.Stored.Reviewer (
    ReviewerId,
    aspectText,
    reviewerIdText,
    ruleText,
 )
import Facts.Review.Data.Stored.Slot (ShardRef (..), Slot (..))
import Facts.Review.Data.Stored.Verification (
    VerificationCase (..),
    verificationCaseText,
 )
import Facts.Review.Logic.Clamp (Capped (..), capSourceName)
import Facts.Review.Logic.Evolve qualified as Reviewer
import Facts.Review.Logic.Log qualified as Log
import Facts.Review.Logic.Post (
    PartFile (..),
    PartInline (..),
    PostPart,
    PostPlan (..),
    parseBody,
    postPart,
    postPlanPairs,
    reportVersion3,
 )
import Facts.Review.Logic.Roles (skeptic)
import Facts.Review.Logic.Verification (
    Dropped (..),
    Treatment (..),
    Unverdicted (..),
    shownSeverity,
 )
import Facts.Review.Logic.Verifiers qualified as Verifier
import Facts.Review.View.Render (
    FileComment (..),
    Hunks,
    InlineComment (..),
    Kept (..),
    Placement (..),
    Posting (..),
    ReviewPart (..),
    ReviewView (..),
    RunFacts (..),
    Spender (..),
    Spent (..),
    Tokens (..),
    keptFinding,
    markdownText,
    placement,
    reviewParts,
    shortfallsOf,
    verdictOf,
    viewStage,
 )
import Run.Event (Envelope (..), spansOf)
import Run.Lifecycle (Standing (..), StatusCase (..), statusName)
import Run.State (RunState (..), fuelOf, standingOf)
import Shared.Show (jsonText)
import Shared.Stored.FilePath (Line, Path, lineNumber, pathText)
import Shared.Stored.FlowName (ReviewedFlow (..))
import Shared.Stored.Fuel (Fuel)
import Shared.Stored.Id (RunId, SpanId, runIdText, shardIdText)
import Shared.Stored.RequirementId (RequirementId, requirementIdText)
import Shared.Stored.StepArtifact (
    Judgement,
    NonBlank,
    Picks (..),
    RunFlow (..),
    Sha,
    Url,
    VerdictKey (..),
    nonBlankText,
    parseNonBlank,
    shaText,
    urlText,
 )
import Shared.Stored.Words (breaksLine, tshow)

data ReviewReport = ReviewReport
    { run :: RunId
    , pr :: Url
    , round :: Round
    , outcome :: Outcome
    }
    deriving stock (Eq, Show)

-- | The commit the review read, its view's own ('ReviewView' headSha): none before gather, and in a log an older kernel wrote.
reportHead :: ReviewReport -> Maybe Sha
reportHead report = (snd (postedView report.outcome)).headSha

{- | A review is final once its run finished: then the review it posts, from
the diff's hunks and the view. Until then, the review as far as it got.
-}
data Outcome = Unfinished Unfinished Latest | Finished Hunks ReviewView
    deriving stock (Eq, Show)

-- | A run that has not finished: it goes on, or a stop ended it.
data Unfinished = Going | Stopped
    deriving stock (Eq, Show)

{- | An unfinished run's review at the stage it reached: the decided
findings alone ('Log.latestView'), on the diff's hunks.
-}
data Latest = Latest {stage :: Stage, hunks :: Hunks, view :: ReviewView}
    deriving stock (Eq, Show)

{- | The report of the run, on this PR. Refused, as 'Log.reviewView' is,
when a finished run holds a finding or concern with no decision, which its
hand-back rules out: only @handback.done@ finishes a review, an override
never does, and a void that reopens one breaks the replay.
-}
reviewReport ::
    Url ->
    Map SpanId Usage ->
    NonEmpty Envelope ->
    RunState ->
    Either Log.Refusal ReviewReport
reviewReport pr totals events state =
    ReviewReport
        state.run
        pr
        (Log.currentRound state.review)
        <$> case standingOf state of
            RunActive -> Right (Unfinished Going latest)
            RunStopped _ -> Right (Unfinished Stopped latest)
            RunFinished ->
                Finished hunks <$> viewWith Log.reviewView
  where
    hunks = Log.hunks state.review
    -- A led run holds no review of its own: its child review is a run of the 'Review' flow.
    flow = case state.start.flow of
        Reviews reviewed _ -> reviewed
        Leads _ -> Review
    viewWith ::
        ( ReviewedFlow ->
          Url ->
          Fuel ->
          RunFacts ->
          Maybe NonBlank ->
          Map RequirementId Judgement ->
          Log.Staffing ->
          Log.ReviewLog ->
          view
        ) ->
        view
    viewWith build =
        build
            flow
            pr
            (fuelOf state)
            (runFacts totals events)
            state.assessment
            verdicts
            (staffingOf state)
            state.review
    latest =
        let view = viewWith Log.latestView
         in Latest
                { stage = viewStage state.judgement view
                , hunks
                , view
                }
    verdicts =
        Map.fromList
            [ (rid, judgement)
            | Just picks <- [state.judgement]
            , (Keyed rid _, judgement) <- Map.toList picks.verdicts
            ]

-- | Where the review's reviewers and verifiers stand at the run's Fuel.
staffingOf :: RunState -> Log.Staffing
staffingOf state =
    Log.Staffing
        { tiered = state.tiered
        , live = [(slot, standing slot) | slot <- Reviewer.liveSlots state.reviewers]
        , standings = Verifier.standings (fuelOf state) state.verifiers
        }
  where
    standing slot
        | Reviewer.failed (fuelOf state) state.reviewers slot = Log.LiveFailed
        | slot `elem` Reviewer.unsettled (fuelOf state) state.reviewers =
            Log.LiveUnsettled
        | otherwise = Log.LiveSettled

{- | How the run went, from each span's tokens, as the store's @v_spans@
derives them, and its whole log. 'spenderOf' says whose span each is. Each
spawn counts, a retry too, in log order; a continuation counts as none
('isSpawn'), its tokens join its spender's. A spender's tokens sum the spans
with both counts known: a span with none, as a failed one, adds nothing.
-}
runFacts :: Map SpanId Usage -> NonEmpty Envelope -> RunFacts
runFacts totals events =
    RunFacts
        { spent = foldl' continue spawned continued
        , wallTime = diffUTCTime (maximum stamps) (minimum stamps)
        }
  where
    spawned =
        Map.fromListWith
            (flip (<>))
            [ (spender, Spent {models = (modelName =<< start.model) :| [], tokens})
            | (spender, start, tokens) <- spends
            , isSpawn start
            ]
    continued = [(spender, tokens) | (spender, start, tokens) <- spends, not (isSpawn start)]
    continue spent (spender, tokens) =
        Map.adjust (\was -> was {tokens = was.tokens <> tokens}) spender spent
    spends =
        [ (spender, start, tokensOf =<< Map.lookup span' totals)
        | (span', start) <- spansOf events
        , Just spender <- [spenderOf start.role start.family start.brief]
        ]
    stamps = fmap (.ts) events
    -- Free text a spawn named: its line breaks as spaces, and a blank one names none.
    modelName model =
        parseNonBlank (Text.map (\c -> if breaksLine c then ' ' else c) model.name)

{- | Whose tokens a span spent: a reviewer's, a verifier's or a skeptic's; none
for any other span. A skeptic is known by its role: it joins the researchers'
fan, so its family is theirs.
-}
spenderOf :: AgentRole -> AgentRole -> Text -> Maybe Spender
spenderOf role family brief =
    Reviewers <$ Reviewer.briefSlot family brief
        <|> Verifiers <$ Verifier.briefGroup family brief
        <|> Skeptic <$ guard (role == skeptic)

-- | A span's total usage as tokens, when both counts are known.
tokensOf :: Usage -> Maybe Tokens
tokensOf usage =
    Tokens
        <$> usage.inputTokens
        <*> pure usage.cacheReadTokens
        <*> usage.outputTokens

-- | The run's status, as the store's @run_states.status@ spells it.
statusOf :: Outcome -> StatusCase
statusOf = \case
    Unfinished Going _ -> ActiveCase
    Unfinished Stopped _ -> StoppedCase
    Finished _ _ -> FinishedCase

-- | How far the review got: complete once its run finished, else at the stage it reached.
progressOf :: Outcome -> Progress
progressOf = \case
    Unfinished _ latest -> InProgress latest.stage
    Finished _ _ -> Complete

{- | The review as v3 posts it on this head, one GitHub review a part: the
latest stage's, so an unfinished run posts what it decided so far. The head
is the caller's to give, so a report with none has no plan. A review short
of 'Complete' posts as 'postedView' states it, so its verdict is incomplete.
-}
postPlan :: Sha -> ReviewReport -> PostPlan
postPlan headSha report =
    PostPlan
        { headSha
        , round = report.round
        , progress = progressOf report.outcome
        , parts = postedPart <$> reviewParts hunks view
        }
  where
    (hunks, view) = postedView report.outcome

{- | The review a plan posts, on its diff's hunks: the latest stage's, with
its 'NotTerminal' shortfall while the run is short of 'Complete'.
-}
postedView :: Outcome -> (Hunks, ReviewView)
postedView outcome = case outcome of
    Unfinished _ latest ->
        ( latest.hunks
        , latest.view {shortfalls = NotTerminal latest.stage : latest.view.shortfalls}
        )
    Finished hunks view -> (hunks, view)

{- | A rendered part as the poster takes it. 'reviewParts' fits each body
within 'bodyLimit', each with text, and each part within
'commentsPerReview' inline comments, so neither refusal can happen. One
that does is a bug in that fitting, not a state to handle, so it throws.
-}
postedPart :: ReviewPart -> PostPart
postedPart part =
    fromMaybe
        (error "postedPart: reviewParts keeps a part within commentsPerReview")
        ( postPart
            (posted part.body)
            [ PartInline {path, lines = lines', body = posted body}
            | InlineComment path lines' body <- part.inline
            ]
            [PartFile {path, body = posted body} | FileComment path body <- part.fileLevel]
        )
  where
    posted =
        fromMaybe
            (error "postedPart: reviewParts keeps every body within bodyLimit, with text")
            . parseBody
            . markdownText

{- | How the report prints: a few lines for people, the versioned JSON on
the head it plans for, or the summary the review posts, each part's body in
order without the markers the poster adds, which an unfinished run has
none of. The CLI reads the head as a @Maybe Sha@ and settles it
against the run's own before it prints.
-}
data Format sha = PlainText | Json sha | MarkdownSummary
    deriving stock (Eq, Show, Functor, Foldable, Traversable)

printed :: Format Sha -> ReviewReport -> Text
printed = \case
    PlainText -> plainText
    Json head' -> (<> "\n") . jsonText . json head'
    MarkdownSummary -> \report -> case report.outcome of
        Unfinished _ _ -> ""
        Finished hunks view ->
            Text.intercalate
                "\n\n"
                (map (markdownText . (.body)) (toList (reviewParts hunks view)))
                <> "\n"

plainText :: ReviewReport -> Text
plainText report =
    Text.unlines $
        [ "review run "
            <> runIdText report.run
            <> ": "
            <> statusName (statusOf report.outcome)
        , "pr: " <> urlText report.pr
        , "head: " <> maybe "unknown" shaText (reportHead report)
        , "round: " <> roundText report.round
        ]
            <> case report.outcome of
                Unfinished _ _ -> []
                Finished _ view ->
                    [ "verdict: " <> verdictName (verdictOf view)
                    , "findings: "
                        <> tshow (length [() | (_, Kept _ _) <- view.findings])
                        <> " kept, "
                        <> tshow (length [() | (_, Dropped _) <- view.findings])
                        <> " dropped"
                    ]

-- | The schema the JSON follows, in @kernel/schema/@.
schemaName :: Text
schemaName = "review-report.v" <> tshow reportVersion3 <> ".schema.json"

{- | The report as 'schemaName' states it: the plan it posts on this head,
and the run's optional fields beside it - the run, its PR, and of the
review the plan posts, the verdict, or why it has none, the files left
unread and each finding.
-}
json :: Sha -> ReviewReport -> Value
json head' report =
    object $
        postPlanPairs (postPlan head' report)
            <> [ "run"
                    .= object
                        [ "id" .= runIdText report.run
                        , "status" .= statusName (statusOf report.outcome)
                        ]
               , "pr" .= urlText report.pr
               , "verdict" .= verdictName (verdictOf view)
               , "shortfalls" .= map shortfallJson (shortfallsOf view)
               , "uncovered" .= uncoveredJson view.uncovered
               , "findings"
                    .= [ findingJson
                            finding
                            (reported hunks view (finding, decision))
                       | (finding, decision) <- view.findings
                       ]
               ]
  where
    (hunks, view) = postedView report.outcome

{- | Each aspect's unread files by its rule id, written even when none is
left, so an absent field means only an older kernel wrote the report.
-}
uncoveredJson :: Map ReviewerId (Set Path) -> Map Text [Text]
uncoveredJson =
    fmap (map pathText . Set.toAscList) . Map.mapKeysWith Set.union ruleText

{- | A SARIF @result@, by its names; what SARIF has no name for is a property.
Its @locations@ are where the review shows it: in an engineer's child review
the verifier's, when it moved the finding, even to another file. Its
fingerprint hashes the reviewer's path, so a verifier's move never changes
it, and the two may name different files.
-}
findingJson :: Finding FindingId -> Reported -> Value
findingJson finding stated =
    object $
        [ "ruleId" .= ruleText (lane finding)
        , "level" .= levelName (level stated.severity)
        , "message" .= object ["text" .= nonBlankText finding.title]
        , "locations" .= [locationJson stated.location]
        , "partialFingerprints"
            .= object ["reviewFinding/v1" .= fingerprintText (fingerprint finding)]
        , "baselineState" .= baselineName stated.baseline
        , "suppressions" .= suppressions stated.shown
        , "properties"
            .= object
                ( [ "findingId" .= findingIdText finding.id
                  , "severity" .= severityName stated.severity
                  , "reviewer" .= aspectText (lane finding)
                  ]
                    <> foldMap (\name -> ["placement" .= name]) (placementName stated.shown)
                    <> shownProperties stated.shown
                    <> weighedProperties stated.shown
                )
        ]
            <> taxa stated.shown

{- | What the lead decided, as properties: a kept finding's category and its
data, a dropped one's reason and evidence. Keys camelCase (SARIF §3.8.1),
values the log's wire names.
-}
shownProperties :: Shown -> [(Aeson.Key, Value)]
shownProperties = \case
    Posted category _ _ ->
        ("category" .= categoryCaseText (categoryCase category)) : case category of
            Bug confidence -> [confidenceJson confidence]
            Security confidence _ -> [confidenceJson confidence]
            DataIntegrity confidence -> [confidenceJson confidence]
            Requirement rid -> ["requirement" .= requirementIdText rid]
            Performance -> []
            Design -> []
            Rule path -> ["rulePath" .= pathText path]
            Tests -> []
            Other -> []
    Suppressed reason _ ->
        ("discardReason" .= dropReasonCaseText (dropReasonCase reason)) : case reason of
            Discarded discard -> case discard.reason of
                Duplicate fid -> ["duplicateOf" .= findingIdText fid]
                FalsePositive path line ->
                    ["evidence" .= physicalLocationJson path [lineRegion line line]]
                OutsideDiff -> []
                Disputed _ -> []
            Fixed -> []
            Refuted -> []
  where
    confidenceJson confidence = "confidence" .= confidenceText confidence

{- | How a pr-review weighed the finding, as properties: the exposure its
reviewer stated, and of a kept one the verifier's word on it and, of a
proven one, the severity it proved and the cap that lowered it, if any.
The result's @severity@ and @level@ are the one shown, after the caps.
-}
weighedProperties :: Shown -> [(Aeson.Key, Value)]
weighedProperties = \case
    Posted _ _ KeptUnweighed -> []
    Suppressed _ DroppedUnweighed -> []
    Suppressed _ (WeighedDropped stated) -> [exposureJson stated]
    Posted _ _ (WeighedKept stated treatment) ->
        exposureJson stated
            : ("verification" .= verificationName treatment)
            : clamped treatment
  where
    exposureJson stated = "exposure" .= statedName stated
    clamped = \case
        Counts proved cap _ _ ->
            ("reportedSeverity" .= severityName proved) : case cap of
                Uncapped -> []
                CappedBy source _ -> ["cappedBy" .= capSourceName source]
        CountsPending _ -> []
        CountsUnchecked _ _ -> []
        Flagged _ -> []
        Collapsed _ -> []

{- | A Security finding's CWE as a taxon reference (SARIF §3.27.8), into
the CWE taxonomy by its name, the id the CWE's number.
-}
taxa :: Shown -> [(Aeson.Key, Value)]
taxa = \case
    Posted category _ _ -> case category of
        Security _ (Just cwe) ->
            [ "taxa"
                .= [ object
                        [ "id" .= tshow (cweNumber cwe)
                        , "toolComponent" .= object ["name" .= ("CWE" :: Text)]
                        ]
                   ]
            ]
        Security _ Nothing -> []
        Bug _ -> []
        DataIntegrity _ -> []
        Requirement _ -> []
        Performance -> []
        Design -> []
        Rule _ -> []
        Tests -> []
        Other -> []
    Suppressed _ _ -> []

locationJson :: Location -> Value
locationJson location =
    object
        [ "physicalLocation" .= case location of
            InFile file -> physicalLocationJson file []
            AtLines file lines' ->
                physicalLocationJson file [lineRegion (linesStart lines') (linesEnd lines')]
        ]

-- | A SARIF @physicalLocation@: the file, and the region in it, if any.
physicalLocationJson :: Path -> [(Aeson.Key, Value)] -> Value
physicalLocationJson path region =
    object (("artifactLocation" .= object ["uri" .= pathText path]) : region)

lineRegion :: Line -> Line -> (Aeson.Key, Value)
lineRegion start end =
    "region"
        .= object ["startLine" .= lineNumber start, "endLine" .= lineNumber end]

-- | A suppressed finding's one suppression: the lead's drop, with its reason.
suppressions :: Shown -> [Value]
suppressions = \case
    Posted {} -> []
    Suppressed reason _ ->
        [ object
            [ "kind" .= ("external" :: Text)
            , "status" .= ("accepted" :: Text)
            , "justification" .= justification reason
            ]
        ]

{- | Why the lead dropped it, in the lead's words where it gave some: the
note, else the dispute, else the reason's label.
-}
justification :: DropReason -> Text
justification reason = case reason of
    Discarded discard -> case discard.note of
        Just note -> nonBlankText note
        Nothing -> case discard.reason of
            Disputed why -> nonBlankText why
            Duplicate _ -> label
            FalsePositive _ _ -> label
            OutsideDiff -> label
    Fixed -> label
    Refuted -> label
  where
    label = dropReasonCaseLabel (dropReasonCase reason)

{- | Where the posted review comments on a kept finding, beside its summary
bullet; @disproved@ for one its verifier disproved, @unproven@ for one it
could not prove (in an engineer's child review only a Minor or Nit), or
@unsettled@ for one of a pr-review no verifier settled, each listed in the
summary with no marker; none for a dropped one.
-}
placementName :: Shown -> Maybe Text
placementName = \case
    Posted _ (Posts (Inline _ _)) _ -> Just "inline"
    Posted _ (Posts (FileLevel _)) _ -> Just "file_level"
    Posted _ (Posts Summary) _ -> Just "summary"
    Posted _ (CollapsedAs (DroppedDisproven _)) _ -> Just "disproved"
    Posted _ (CollapsedAs (DroppedUnproven _)) _ -> Just "unproven"
    Posted _ (CollapsedAs (DroppedUnsettled _ _)) _ -> Just "unsettled"
    Suppressed _ _ -> Nothing

{- | Where a kept finding's verification stands, as its treatment holds it:
the verifier's verdict, else @pending@ or @not_checked@.
-}
verificationName :: Treatment -> Text
verificationName = \case
    Counts {} -> verificationCaseText ProvenCase
    Flagged _ -> verificationCaseText UnprovenCase
    Collapsed (DroppedUnproven _) -> verificationCaseText UnprovenCase
    Collapsed (DroppedDisproven _) -> verificationCaseText DisprovenCase
    CountsPending _ -> pending
    Collapsed (DroppedUnsettled _ AwaitingVerdict) -> pending
    CountsUnchecked _ _ -> notChecked
    Collapsed (DroppedUnsettled _ (NoVerdict _)) -> notChecked
  where
    pending = "pending"
    notChecked = "not_checked"

verdictName :: Verdict -> Text
verdictName = \case
    Judged Mergeable -> "mergeable"
    Judged ChangesNeeded -> "changes_needed"
    Judged DontMerge -> "dont_merge"
    Incomplete _ -> "incomplete"

{- | A shortfall by its @kind@, with the slot it names: its reviewer's id
and its shard's, null for the whole diff, so a reviewer on two shards
shows twice and each record names its own.
@not_terminal@ carries no stage: the plan's @progress.stage@ states it once,
so the two cannot disagree. @unsettled@ names its findings by id.
-}
shortfallJson :: Shortfall -> Value
shortfallJson = \case
    NoPlan -> object ["kind" .= ("no_plan" :: Text)]
    SlotFailed slot -> slotJson "slot_failed" slot
    SlotUnsettled slot -> slotJson "slot_unsettled" slot
    NoDiff -> object ["kind" .= ("no_diff" :: Text)]
    LowCoverage _ -> object ["kind" .= ("low_coverage" :: Text)]
    NotTerminal _ -> object ["kind" .= ("not_terminal" :: Text)]
    UnsettledFindings findings ->
        object
            [ "kind" .= ("unsettled" :: Text)
            , "findings" .= map findingIdText (toList findings)
            ]
  where
    slotJson kind slot =
        object
            [ "kind" .= (kind :: Text)
            , "reviewer" .= reviewerIdText slot.reviewer
            , "shard" .= case slot.shard of
                WholeDiff -> Nothing
                Planned shard -> Just (shardIdText shard)
            ]

baselineName :: BaselineState -> Text
baselineName = \case
    New -> "new"
    Unchanged -> "unchanged"
    Updated -> "updated"
    Absent -> "absent"

levelName :: Level -> Text
levelName = \case
    Error -> "error"
    Warning -> "warning"
    Note -> "note"

{- | SARIF's @baselineState@: a finding raised this round is new; an
earlier one kept at its posted severity is unchanged, at another updated;
one fixed since is absent; one refuted or rejected still stands as posted.
-}
data BaselineState = New | Unchanged | Updated | Absent
    deriving stock (Eq, Show, Enum, Bounded)

-- | SARIF's @level@ (§3.27.10), never its @kind@: every finding is a problem.
data Level = Error | Warning | Note
    deriving stock (Eq, Show, Enum, Bounded)

level :: Severity -> Level
level severity = case blocking severity of
    Right _ -> Error
    Left NonBlockingMinor -> Warning
    Left NonBlockingNit -> Note

{- | Where the report shows a finding, with how its review weighed it: kept
in its category and posted where 'placement' put it, or suppressed by the
lead's drop, with its reason, and posted nowhere. Each carries its own
weighing, so a kept finding never holds a dropped one's and back.
-}
data Shown
    = Posted Category Posting KeptWeighed
    | Suppressed DropReason DroppedWeighed
    deriving stock (Eq, Show)

{- | A finding as the report states it. The severity is the one its level
derives from: a kept one's as its 'Treatment' shows it, so the verifier's
when it proved another, else the one it was raised or posted at. The
location is where the review shows it: a kept one's as 'keptFinding' places
it, else the reviewer's.
-}
data Reported = Reported
    { baseline :: BaselineState
    , severity :: Severity
    , location :: Location
    , shown :: Shown
    }
    deriving stock (Eq, Show)

{- | How the review weighed a kept finding beyond its shown severity. An
engineer's child review states none of it, so its report reads as it did
before pr-review clamped severities.
-}
data KeptWeighed
    = -- | An engineer's child review's finding.
      KeptUnweighed
    | {- | A pr-review finding: the exposure its reviewer stated, and how the
      review treats it, which holds where its verification stands.
      -}
      WeighedKept Stated Treatment
    deriving stock (Eq, Show)

-- | How the review weighed a dropped finding: of a pr-review, by the exposure its reviewer stated.
data DroppedWeighed
    = -- | An engineer's child review's finding.
      DroppedUnweighed
    | WeighedDropped Stated
    deriving stock (Eq, Show)

reported :: Hunks -> ReviewView -> (Finding FindingId, Decision) -> Reported
reported hunks view (finding, decision) = case (origin current finding.id, decision) of
    (ThisRound, Kept kept category) -> shownAs New (keptAs kept category)
    (ThisRound, Dropped reason) -> suppressedAs New reason
    (Earlier _, Kept kept category) ->
        let held = keptAs kept category
         in shownAs
                (if shownSeverity held.treatment == finding.severity then Unchanged else Updated)
                held
    (Earlier _, Dropped Fixed) -> suppressedAs Absent Fixed
    (Earlier _, Dropped Refuted) -> suppressedAs Unchanged Refuted
    (Earlier _, Dropped reason@(Discarded _)) -> suppressedAs Unchanged reason
  where
    current = view.round
    keptAs = keptFinding view finding
    shownAs baseline held =
        Reported
            baseline
            (shownSeverity held.treatment)
            held.finding.location
            ( Posted
                held.category
                (placement hunks current held)
                ( case view.flow of
                    Review -> KeptUnweighed
                    PrReview -> WeighedKept finding.exposure held.treatment
                )
            )
    suppressedAs baseline reason =
        Reported
            baseline
            finding.severity
            finding.location
            ( Suppressed
                reason
                ( case view.flow of
                    Review -> DroppedUnweighed
                    PrReview -> WeighedDropped finding.exposure
                )
            )
