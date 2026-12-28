-- | How the log writes the review's events and reads them back.
module Facts.Review.Data.Stored.Codec (
    reviewEventData,
    reviewEventReaders,
    findingIdData,
    findingIdAt,
    repairData,
    repairOf,
) where

import Data.Aeson (Object, Value, withObject, (.!=), (.:), (.:?), (.=))
import Data.Aeson.Encoding (Encoding, list, pair, pairs)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, Series)
import Data.Foldable (find, toList)
import Data.Functor ((<&>))
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Codec (toldData, toldOf)
import Facts.Review.Data.Stored.BodyKind qualified as Log (BodyKind (..))
import Facts.Review.Data.Stored.Cause qualified as Cause (
    Listing (..),
    Owner (..),
    causeIdText,
    laneSlot,
    laneSlotOf,
    parseCauseId,
 )
import Facts.Review.Data.Stored.Conversation qualified as Conversation (
    Anchor (..),
    Association (..),
    Author (..),
    BotComment (..),
    Comment (..),
    Conversation (..),
    Entry (..),
    EntryKind (..),
    Owner,
    Reason (..),
    ReviewThread (..),
    ThreadFile (..),
    Trusted,
    Visibility (..),
    associationOf,
    associationText,
    trusted,
    trustedValue,
 )
import Facts.Review.Data.Stored.Event (ReviewEvent (..))
import Facts.Review.Data.Stored.Finding qualified as Review
import Facts.Review.Data.Stored.Raise (Raise (..), RaisedIn (..), raisedConcern)
import Facts.Review.Data.Stored.Repair (
    Repair (..),
    RepairCase (..),
    repairCase,
    repairCaseText,
 )
import Facts.Review.Data.Stored.Reviewer (
    Depth,
    Lane (..),
    LockedReviewer (..),
    Reviewer (..),
    ReviewerId (..),
    depthText,
    parseReviewerId,
    reviewerId,
    reviewerIdText,
 )
import Facts.Review.Data.Stored.ReviewerMove (ReviewerMove (..))
import Facts.Review.Data.Stored.Shard (Shard (..))
import Facts.Review.Data.Stored.Shard qualified as Log (ShardScope (..))
import Facts.Review.Data.Stored.Slot (Placed (..), ShardRef (..), Slot (..))
import Facts.Review.Data.Stored.Source (
    Change (..),
    ChangeCase (..),
    DiffFile (..),
    Hunk (..),
    SourceKind (..),
    TestMarks (..),
    changeCase,
    changeCaseText,
    filterName,
    sourceKind,
    sourceKindText,
    sourceOriginText,
 )
import Facts.Review.Data.Stored.Source qualified as Log (Diff (..), Source (..))
import Facts.Review.Data.Stored.Source qualified as Noise (AttrState (..))
import Facts.Review.Data.Stored.Verification qualified as Verification (
    Evidence (..),
    FixVerdict (..),
    FixVerdictCase (..),
    Reach (..),
    Reason (..),
    Verification (..),
    VerificationCase (..),
    VerifierGroup (..),
    fixVerdictCase,
    fixVerdictCaseText,
    verificationCase,
    verificationCaseText,
 )
import Numeric.Natural (Natural)
import Shared.Stored.Codec (
    headShaIn,
    ijsonNatural,
    lineKeyAt,
    linesData,
    linesOf,
    nonBlankAt,
    pathNamed,
    requirementIdAt,
    requirementIdData,
    spanIdOf,
 )
import Shared.Stored.Field qualified as Field
import Shared.Stored.FilePath qualified as Review (lineFrom, lineNumber)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.Id (ShardId, SpanId (..), parseShardId, shardIdText)
import Shared.Stored.Quote qualified as Verification (Quote (..))
import Shared.Stored.StepArtifact (Branch (..), named)
import Shared.Stored.StepArtifact qualified as Artifact

-- | Told how to render a conversation, as its text is stored beside it.
reviewEventData :: (Conversation.Conversation -> Text) -> ReviewEvent -> Series
reviewEventData render = \case
    ReviewerPlanted placed ->
        reviewerData placed.reviewer <> shardRefData placed.shard
    ReviewerDropped slot -> slotData slot
    ReviewerMoved slot move ->
        slotData slot <> case move of
            ReviewerSent -> mempty
            ReviewerHandedBack told handback -> toldData told <> foldMap ("handback" .=) handback
            ReviewerStopped -> mempty
    ReviewGathered origin source ->
        "source" .= sourceKindText (sourceKind source)
            <> "origin" .= sourceOriginText origin
            <> sourceData render source
    CausesListed listed ->
        "causes" .= map Artifact.nonBlankText listed.titles
            <> "silent" .= listed.silent
    CauseOwned cause owner ->
        "cause" .= Cause.causeIdText cause <> case owner of
            Cause.OwnedBy lane -> slotData (Cause.laneSlotOf lane)
            Cause.Settled why -> "settled" .= Artifact.nonBlankText why
    ShardPlanned shard ->
        "shard" .= shardIdText shard.id
            <> "title" .= Artifact.nonBlankText shard.title
            <> "why" .= Artifact.nonBlankText shard.why
            <> "assigned" .= fmap Review.pathText shard.assigned
            <> "context" .= map Review.pathText shard.context
            -- Optional, so a shard of no port writes what an older kernel wrote.
            <> case shard.ports of
                [] -> mempty
                ports -> "ports" .= map Review.pathText ports
            <> shardScopeData shard.scope
    ShardDropped shard -> "shard" .= shardIdText shard
    FileDeferred path reason ->
        "path" .= Review.pathText path <> "reason" .= Artifact.nonBlankText reason
    FileReviewed reviewer shard path ->
        reviewerIdData reviewer <> shardRefData shard <> "path" .= Review.pathText path
    FindingRaised raise finding ->
        findingIdData finding.id
            <> raiseData finding.id raise
            <> locationData finding.location
            <> "severity" .= Review.severityName finding.severity
            <> "title" .= Artifact.nonBlankText finding.title
            <> "why" .= Artifact.nonBlankText finding.why
            <> "fix" .= Artifact.nonBlankText finding.fix
            <> exposureData finding.exposure
    FindingTriaged fid decision ->
        findingIdData fid
            <> "decision" .= Review.decisionCaseText (Review.decisionCase decision)
            <> case decision of
                Review.Kept severity category ->
                    "severity" .= Review.severityName severity <> categoryData category
                Review.Dropped reason -> dropReasonData reason
    FindingVerified fid verification -> findingIdData fid <> verificationData verification
    VerifierPlanted (Verification.VerifierGroup n) findings ->
        "group" .= n <> findingIdsData findings
    VerifiersPastCap findings -> findingIdsData findings
    ConcernDropped cid discard ->
        "concern" .= Review.concernIdText cid
            <> dropReasonData (Review.Discarded discard)
    RequirementJudged slot rid judgement reason ->
        slotData slot
            <> requirementIdData rid
            <> "judgement" .= Artifact.judgementName judgement
            <> "reason" .= Artifact.nonBlankText reason

-- | Told who owns a thread, by its comments, as the owner is never stored.
reviewEventReaders ::
    ([Conversation.Comment] -> Conversation.Owner) ->
    [(Text, Object -> Parser ReviewEvent)]
reviewEventReaders threadOwner =
    [ {- @after@ is retired (v2, #838) with the shards' second wave. Old rows
      still hold it, so the key never comes back with another meaning.
      -}

        ( "reviewer_planted"
        , \obj ->
            ReviewerPlanted
                <$> (Placed <$> reviewerOf obj <*> shardRefAt obj)
        )
    , ("reviewer_dropped", fmap ReviewerDropped . slotAt)
    ,
        ( "reviewer_spawned"
        , \obj -> ReviewerMoved <$> slotAt obj <*> pure ReviewerSent
        )
    ,
        ( "reviewer_stopped"
        , \obj ->
            ReviewerMoved <$> slotAt obj <*> pure ReviewerStopped
        )
    ,
        ( "reviewer_handed_back"
        , \obj ->
            ReviewerMoved
                <$> slotAt obj
                <*> (ReviewerHandedBack <$> toldOf obj <*> obj .:? "handback")
        )
    ,
        ( "gathered"
        , \obj ->
            ReviewGathered
                <$> (obj .: "origin" >>= named "source origin" (parseByName sourceOriginText))
                <*> sourceOf threadOwner obj
        )
    ,
        ( "causes_listed"
        , \obj ->
            CausesListed
                <$> ( Cause.Listing
                        <$> (obj .: "causes" >>= traverse (named "cause title" Artifact.parseNonBlank))
                        <*> obj .: "silent"
                    )
        )
    ,
        ( "cause_owned"
        , \obj ->
            CauseOwned
                <$> (obj .: "cause" >>= named "cause id, C<n>" Cause.parseCauseId)
                <*> ( obj .:? "settled" >>= \case
                        Just why -> Cause.Settled <$> named "settled why" Artifact.parseNonBlank why
                        Nothing ->
                            slotAt obj
                                >>= maybe
                                    (fail "a cause's owner is a lane's slot, never a group's")
                                    (pure . Cause.OwnedBy)
                                    . Cause.laneSlot
                    )
        )
    , -- @after@ is retired here too, as on @reviewer_planted@.

        ( "shard"
        , \obj ->
            ShardPlanned
                <$> ( Shard
                        <$> (obj .: "shard" >>= shardIdNamed)
                        <*> nonBlankAt "title" obj
                        <*> nonBlankAt "why" obj
                        <*> (obj .: "assigned" >>= traverse pathNamed)
                        <*> (obj .: "context" >>= traverse pathNamed)
                        <*> (obj .:? "ports" .!= [] >>= traverse pathNamed)
                        <*> shardScopeOf obj
                    )
        )
    ,
        ( "shard_dropped"
        , \obj -> ShardDropped <$> (obj .: "shard" >>= shardIdNamed)
        )
    ,
        ( "file_deferred"
        , \obj ->
            FileDeferred
                <$> (obj .: "path" >>= pathNamed)
                <*> nonBlankAt "reason" obj
        )
    ,
        ( "file_reviewed"
        , \obj ->
            FileReviewed
                <$> reviewerIdAt obj
                <*> shardRefAt obj
                <*> (obj .: "path" >>= pathNamed)
        )
    ,
        ( "finding"
        , \obj -> do
            finding <-
                Review.Finding
                    <$> findingIdAt obj
                    <*> locationAt obj
                    <*> findingSeverityAt obj
                    <*> nonBlankAt "title" obj
                    <*> nonBlankAt "why" obj
                    <*> nonBlankAt "fix" obj
                    <*> exposureAt obj
            FindingRaised
                <$> raiseAt finding.id obj
                <*> pure finding
        )
    ,
        ( "concern_dropped"
        , \obj ->
            ConcernDropped
                <$> (obj .: "concern" >>= concernIdNamed)
                <*> ( dropReasonAt obj >>= \case
                        Review.Discarded discard -> pure discard
                        Review.Fixed -> fail "a concern is dropped as a new finding is, never fixed"
                        Review.Refuted -> fail "a concern is dropped as a new finding is, never refuted"
                    )
        )
    ,
        ( "triaged"
        , \obj ->
            FindingTriaged
                <$> findingIdAt obj
                <*> ( obj .: "decision" >>= named "decision" (parseByName Review.decisionCaseText) >>= \case
                        Review.KeptCase -> Review.Kept <$> findingSeverityAt obj <*> categoryAt obj
                        Review.DroppedCase -> Review.Dropped <$> dropReasonAt obj
                    )
        )
    ,
        ( "verified"
        , \obj ->
            FindingVerified
                <$> findingIdAt obj
                <*> verificationAt obj
        )
    ,
        ( "verifier_planted"
        , \obj ->
            VerifierPlanted
                <$> (obj .: "group" >>= verifierGroupOf)
                <*> findingIdsAt obj
        )
    , ("verifiers_past_cap", fmap VerifiersPastCap . findingIdsAt)
    ,
        ( "requirement_judged"
        , \obj ->
            RequirementJudged
                <$> slotAt obj
                <*> requirementIdAt obj
                <*> (obj .: "judgement" >>= named "judgement" (parseByName Artifact.judgementName))
                <*> nonBlankAt "reason" obj
        )
    ]

{- | A finding's place: @location@ is @path@ or @path:start@, as every kernel
reads it, and a range of more than one line adds its end as @end_line@, a
new optional key, so an older kernel still reads the event, at its start.
-}
locationData :: Review.Location -> Series
locationData = \case
    Review.InFile path -> "location" .= Review.pathText path
    Review.AtLines path lines' ->
        "location"
            .= Review.locationText (Review.atLine path (Review.linesStart lines'))
            <> foldMap (("end_line" .=) . Review.lineNumber) (Review.rangeEnd lines')

-- | Strict: an @end_line@ only on a line, and past it.
locationAt :: Object -> Parser Review.Location
locationAt obj = do
    location <-
        obj .: "location" >>= named "location, path[:line]" Review.parseLocation
    obj .:? "end_line" >>= \case
        Nothing -> pure location
        Just n -> case (location, Review.lineFrom n) of
            (Review.AtLines path lines', Just end)
                | end > Review.linesStart lines' ->
                    pure (Review.AtLines path (Review.spanning (Review.linesStart lines') end))
            _ -> fail "\"end_line\" is a line past the location's own"

-- | What the kernel repaired to read a finding: its case under @repair@, and the case's own fields.
repairData :: Repair -> Series
repairData repair =
    "repair" .= repairCaseText (repairCase repair) <> case repair of
        PlaceReread place -> "place" .= place
        PlaceUnread place -> "place" .= place
        ExposureUnread word -> "word" .= word
        VerdictReread line -> "line" .= line

repairOf :: Object -> Parser Repair
repairOf obj =
    obj .: "repair" >>= named "repair" (parseByName repairCaseText) >>= \case
        PlaceRereadCase -> PlaceReread <$> obj .: "place"
        PlaceUnreadCase -> PlaceUnread <$> obj .: "place"
        ExposureUnreadCase -> ExposureUnread <$> obj .: "word"
        VerdictRereadCase -> VerdictReread <$> obj .: "line"

{- | A reviewer, flat: its id under @reviewer@, a blockers reviewer's depth,
a group's requirements. The id says which: a lane's is locked.
-}
reviewerData :: Reviewer -> Series
reviewerData reviewer =
    reviewerIdData (reviewerId reviewer) <> case reviewer of
        Locked (Blockers depth) -> "depth" .= depthText depth
        Locked Regressions -> mempty
        Locked HouseRules -> mempty
        Locked DataModel -> mempty
        Locked Scream -> mempty
        Locked Tests -> mempty
        Grouped _ requirements ->
            "requirements" .= Artifact.requirementGroupData requirements

reviewerOf :: Object -> Parser Reviewer
reviewerOf obj =
    reviewerIdAt obj >>= \case
        LaneId BlockersLane -> Locked . Blockers <$> (obj .: "depth" >>= depthNamed)
        LaneId RegressionsLane -> pure (Locked Regressions)
        LaneId HouseRulesLane -> pure (Locked HouseRules)
        LaneId DataModelLane -> pure (Locked DataModel)
        LaneId ScreamLane -> pure (Locked Scream)
        LaneId TestsLane -> pure (Locked Tests)
        GroupId n ->
            Grouped n <$> (obj .: "requirements" >>= Artifact.requirementGroupOf)
  where
    depthNamed :: Text -> Parser Depth
    depthNamed = named "reviewer depth" (parseByName depthText)

reviewerIdData :: ReviewerId -> Series
reviewerIdData reviewer = "reviewer" .= reviewerIdText reviewer

reviewerIdAt :: Object -> Parser ReviewerId
reviewerIdAt obj = obj .: "reviewer" >>= named "reviewer id" parseReviewerId

-- | A slot, flat: its reviewer's id, and its shard's unless the whole diff's.
slotData :: Slot -> Series
slotData slot = reviewerIdData slot.reviewer <> shardRefData slot.shard

slotAt :: Object -> Parser Slot
slotAt obj = Slot <$> reviewerIdAt obj <*> shardRefAt obj

findingIdData :: Review.FindingId -> Series
findingIdData fid = "finding" .= Review.findingIdText fid

findingIdAt :: Object -> Parser Review.FindingId
findingIdAt obj = obj .: "finding" >>= findingIdNamed

-- | A verifier group's findings, one at least, under @findings@.
findingIdsData :: NonEmpty Review.FindingId -> Series
findingIdsData findings = "findings" .= fmap Review.findingIdText findings

findingIdsAt :: Object -> Parser (NonEmpty Review.FindingId)
findingIdsAt obj = obj .: "findings" >>= traverse findingIdNamed

findingIdNamed :: Text -> Parser Review.FindingId
findingIdNamed = named "finding id, <round>.<reviewer>.<n>" Review.parseFindingId

concernIdNamed :: Text -> Parser Review.ConcernId
concernIdNamed = named "concern id, <round>.<reviewer>.c<n>" Review.parseConcernId

findingSeverityAt :: Object -> Parser Review.Severity
findingSeverityAt obj = obj .: "severity" >>= named "severity" (parseByName Review.severityName)

{- | A raised finding's Exposure under an optional @exposure@: 'Review.Unstated'
writes none, so a line from before the key reads as 'Review.Unstated'.
-}
exposureData :: Review.Stated -> Series
exposureData = \case
    Review.Stated exposure -> "exposure" .= Review.exposureName exposure
    Review.Unstated -> mempty

exposureAt :: Object -> Parser Review.Stated
exposureAt obj =
    maybe Review.Unstated Review.Stated
        <$> ( obj .:? "exposure"
                >>= traverse (named "exposure" (parseByName Review.exposureName))
            )

{- | A kept finding's category, flat: its case under @category@, beside it
the case's data: @confidence@, @cwe@ (optional), @requirement@ or @rule_path@.
-}
categoryData :: Review.Category -> Series
categoryData category =
    "category" .= Review.categoryCaseText (Review.categoryCase category)
        <> case category of
            Review.Bug confidence -> confidenceData confidence
            Review.Security confidence cwe ->
                confidenceData confidence <> foldMap (("cwe" .=) . Review.cweIdText) cwe
            Review.DataIntegrity confidence -> confidenceData confidence
            Review.Requirement rid -> requirementIdData rid
            Review.Performance -> mempty
            Review.Design -> mempty
            Review.Rule path -> "rule_path" .= Review.pathText path
            Review.Tests -> mempty
            Review.Other -> mempty
  where
    confidenceData confidence = "confidence" .= Review.confidenceText confidence

categoryAt :: Object -> Parser Review.Category
categoryAt obj =
    obj .: "category" >>= named "category" (parseByName Review.categoryCaseText) >>= \case
        Review.BugCase -> Review.Bug <$> confidenceAt
        Review.SecurityCase ->
            Review.Security
                <$> confidenceAt
                <*> (obj .:? "cwe" >>= traverse (named "CWE id, CWE-<n>" Review.parseCweId))
        Review.DataIntegrityCase -> Review.DataIntegrity <$> confidenceAt
        Review.RequirementCase -> Review.Requirement <$> requirementIdAt obj
        Review.PerformanceCase -> pure Review.Performance
        Review.DesignCase -> pure Review.Design
        Review.RuleCase -> Review.Rule <$> (obj .: "rule_path" >>= pathNamed)
        Review.TestsCase -> pure Review.Tests
        Review.OtherCase -> pure Review.Other
  where
    confidenceAt =
        obj .: "confidence" >>= named "confidence" (parseByName Review.confidenceText)

{- | A drop reason, flat: its case under @reason@, beside it a discard's
evidence, @duplicate_of@, @path@ and @line@, or @dispute@, and its
optional @note@.
-}
dropReasonData :: Review.DropReason -> Series
dropReasonData reason =
    "reason" .= Review.dropReasonCaseText (Review.dropReasonCase reason)
        <> case reason of
            Review.Discarded discard ->
                evidenceData discard.reason
                    <> foldMap (("note" .=) . Artifact.nonBlankText) discard.note
            Review.Fixed -> mempty
            Review.Refuted -> mempty
  where
    evidenceData = \case
        Review.Duplicate fid -> "duplicate_of" .= Review.findingIdText fid
        Review.FalsePositive path line ->
            "path" .= Review.pathText path <> "line" .= Review.lineNumber line
        Review.OutsideDiff -> mempty
        Review.Disputed why -> "dispute" .= Artifact.nonBlankText why

dropReasonAt :: Object -> Parser Review.DropReason
dropReasonAt obj =
    obj .: "reason" >>= named "drop reason" (parseByName Review.dropReasonCaseText) >>= \case
        Review.DuplicateCase ->
            discarded
                (Review.Duplicate <$> (obj .: "duplicate_of" >>= findingIdNamed))
        Review.FalsePositiveCase ->
            discarded
                ( Review.FalsePositive
                    <$> (obj .: "path" >>= pathNamed)
                    <*> lineKeyAt obj
                )
        Review.OutsideDiffCase -> discarded (pure Review.OutsideDiff)
        Review.DisputedCase ->
            discarded
                ( Review.Disputed
                    <$> (obj .: "dispute" >>= named "non-blank line" Artifact.parseNonBlank)
                )
        Review.FixedCase -> pure Review.Fixed
        Review.RefutedCase -> pure Review.Refuted
  where
    discarded reason =
        Review.Discarded
            <$> ( Review.Discard
                    <$> reason
                    <*> (obj .:? "note" >>= traverse (named "non-blank line" Artifact.parseNonBlank))
                )

{- | A verifier's verdict, flat: its case under @verification@, beside it a
proven one's @severity@, evidence, optional @reach@ and fix verdict; an
unproven one's @reason@; a disproven one's @reason@ and evidence.
-}
verificationData :: Verification.Verification -> Series
verificationData verification =
    "verification"
        .= Verification.verificationCaseText (Verification.verificationCase verification)
        <> case verification of
            Verification.Proven severity evidence reach fix ->
                "severity" .= Review.severityName severity
                    <> verdictEvidenceData evidence
                    <> foldMap reachData reach
                    <> fixVerdictData fix
            Verification.Unproven reason -> reasonData "reason" reason
            Verification.Disproven reason evidence ->
                reasonData "reason" reason <> verdictEvidenceData evidence
  where
    reachData (Verification.Reach locations) =
        pair "reach" (list (pairs . locationData) (toList locations))
    fixVerdictData fix =
        "fix" .= Verification.fixVerdictCaseText (Verification.fixVerdictCase fix) <> case fix of
            Verification.FixKept -> mempty
            Verification.FixImproved better -> "improved_fix" .= Artifact.nonBlankText better
            Verification.FixDropped reason -> reasonData "fix_reason" reason
    reasonData key (Verification.Reason reason) = key .= Artifact.nonBlankText reason

verificationAt :: Object -> Parser Verification.Verification
verificationAt obj =
    obj .: "verification"
        >>= named "verification" (parseByName Verification.verificationCaseText)
        >>= \case
            Verification.ProvenCase ->
                Verification.Proven
                    <$> findingSeverityAt obj
                    <*> verdictEvidenceAt obj
                    <*> (obj .:? "reach" >>= traverse reachOf)
                    <*> fixVerdictAt
            Verification.UnprovenCase -> Verification.Unproven <$> reasonAt "reason"
            Verification.DisprovenCase ->
                Verification.Disproven <$> reasonAt "reason" <*> verdictEvidenceAt obj
  where
    reachOf = fmap Verification.Reach . traverse (withObject "reach location" locationAt)
    fixVerdictAt =
        obj .: "fix" >>= named "fix verdict" (parseByName Verification.fixVerdictCaseText) >>= \case
            Verification.FixKeptCase -> pure Verification.FixKept
            Verification.FixImprovedCase -> Verification.FixImproved <$> nonBlankAt "improved_fix" obj
            Verification.FixDroppedCase -> Verification.FixDropped <$> reasonAt "fix_reason"
    reasonAt key = Verification.Reason <$> nonBlankAt key obj

-- | A verdict's evidence, flat: @path@, @line@ and @quote@.
verdictEvidenceData :: Verification.Evidence -> Series
verdictEvidenceData (Verification.Evidence path line (Verification.Quote quote)) =
    "path" .= Review.pathText path
        <> "line" .= Review.lineNumber line
        <> "quote" .= Artifact.nonBlankText quote

verdictEvidenceAt :: Object -> Parser Verification.Evidence
verdictEvidenceAt obj =
    Verification.Evidence
        <$> (obj .: "path" >>= pathNamed)
        <*> lineKeyAt obj
        <*> (Verification.Quote <$> nonBlankAt "quote" obj)

-- | The whole diff leaves the @shard@ key out: a review that plans no shards names none.
shardRefData :: ShardRef -> Series
shardRefData = \case
    WholeDiff -> mempty
    Planned shard -> "shard" .= shardIdText shard

shardRefAt :: Object -> Parser ShardRef
shardRefAt obj = maybe WholeDiff Planned <$> (obj .:? "shard" >>= traverse shardIdNamed)

{- | A finding an earlier round posted carries the @posted@ round and no
@shard@: a finding without the key, as every one logged before it was,
was raised this round. One raised this round names the reviewer's @span@
when its writer knew it: a log older than the key names none.
-}
raisedInData :: RaisedIn -> Series
raisedInData = \case
    ThisRound shard by -> shardRefData shard <> foldMap (("span" .=) . (.spanSeq)) by
    PostedIn posted -> "posted" .= Review.roundNumber posted

{- | A finding the lead raised from a concern names the concern as
@from_concern@, its place the concern's slot; any other as 'raisedInData'.
-}
raiseData :: Review.FindingId -> Raise -> Series
raiseData fid = \case
    At raisedIn -> raisedInData raisedIn
    FromConcern n -> "from_concern" .= Review.concernIdText (raisedConcern fid n)

{- | A @from_concern@ is refused unless of the finding's own round and
reviewer, or beside a @posted@ round or a @span@. A @shard@ beside it, as the kernel that
first wrote the key logged its concern's, is not read: the concern's slot
places the finding.
-}
raiseAt :: Review.FindingId -> Object -> Parser Raise
raiseAt fid obj =
    obj .:? "from_concern" >>= \case
        Nothing -> At <$> raisedInAt obj
        Just raw -> concernIdNamed raw >>= fromConcern
  where
    fromConcern cid
        | KeyMap.member "posted" obj =
            fail "a finding raised from a concern names no posted round"
        | KeyMap.member "span" obj =
            fail "a finding the lead raised from a concern names no span"
        | raisedConcern fid cid.n /= cid =
            fail "a finding raised from a concern is of the concern's round and reviewer"
        | otherwise = pure (FromConcern cid.n)

raisedInAt :: Object -> Parser RaisedIn
raisedInAt obj =
    obj .:? "posted" >>= \case
        Nothing -> ThisRound <$> shardRefAt obj <*> (obj .:? "span" >>= traverse spanIdOf)
        Just n
            | KeyMap.member "shard" obj ->
                fail "a finding posted by an earlier round names no shard"
            | KeyMap.member "span" obj ->
                fail "a finding posted by an earlier round names no span"
            | otherwise -> PostedIn <$> roundOf n

roundOf :: Natural -> Parser Review.Round
roundOf n =
    ijsonNatural n
        >>= maybe (fail "a posted round counts from 1") pure . Review.roundFrom

verifierGroupOf :: Natural -> Parser Verification.VerifierGroup
verifierGroupOf n
    | n > 0 = Verification.VerifierGroup <$> ijsonNatural n
    | otherwise = fail "a verifier group counts from 1"

shardIdNamed :: Text -> Parser ShardId
shardIdNamed = either (fail . Text.unpack) pure . parseShardId

-- | What a gathered source read, beside its kind.
sourceData :: (Conversation.Conversation -> Text) -> Log.Source -> Series
sourceData render = \case
    Log.DiffIndex diff ->
        foldMap (\(Branch base) -> "base" .= base) diff.base
            <> foldMap (("head_sha" .=) . Field.encode Field.sha) diff.headSha
            <> foldMap (("posted" .=) . Review.roundNumber) diff.lastPosted
            <> pair "files" (list diffFileEncoding diff.files)
            <> foldMap linesData diff.lines
    Log.Body _ body -> "body" .= body
    -- The rendered text stays the body, so an older kernel still reads the line.
    {- The app bots' comments under a key of their own: an older
    kernel, which knows no bot author, reads the rest.
    -}
    Log.Conversation c ->
        "body" .= render c
            <> pair "conversation" (conversationEncoding c)
            <> case c.bots of
                [] -> mempty
                bots -> pair "bots" (list (pairs . botData) bots)
    -- An optional key: an older kernel reads the body alone.
    Log.Description author association body ->
        "body" .= body <> pair "author" (pairs (bylineData author association))

sourceOf ::
    ([Conversation.Comment] -> Conversation.Owner) -> Object -> Parser Log.Source
sourceOf threadOwner obj =
    obj .: "source" >>= named "source" (parseByName sourceKindText) >>= \case
        DiffIndexKind -> Log.DiffIndex <$> diffOf obj
        BodyOf kind -> bodyOf threadOwner kind obj

diffOf :: Object -> Parser Log.Diff
diffOf obj =
    Log.Diff . fmap Branch
        <$> obj .:? "base"
        <*> headShaIn obj
        <*> (obj .:? "posted" >>= traverse roundOf)
        <*> (obj .: "files" >>= traverse diffFileOf)
        <*> linesOf obj

-- | A body of this kind: only the earlier threads hold a conversation, and only the PR's own body an author.
bodyOf ::
    ([Conversation.Comment] -> Conversation.Owner) ->
    Log.BodyKind ->
    Object ->
    Parser Log.Source
bodyOf threadOwner kind obj =
    (,) <$> obj .:? "conversation" <*> obj .:? "author" >>= \case
        (Nothing, Nothing) -> Log.Body kind <$> obj .: "body"
        (Just threads, Nothing) -> case kind of
            Log.EarlierThreads -> Log.Conversation <$> conversationWithBots threads
            Log.PrBody -> noConversation
            Log.Risk -> noConversation
            Log.RepoRules -> noConversation
            Log.CodeContext -> noConversation
            Log.LinkedIssue -> noConversation
            Log.SimilarPrs -> noConversation
            Log.AdrIndex -> noConversation
        (Nothing, Just author) -> case kind of
            Log.PrBody -> do
                (by, association) <- withObject "author" bylineOf author
                Log.Description by association <$> obj .: "body"
            Log.EarlierThreads -> noAuthor
            Log.Risk -> noAuthor
            Log.RepoRules -> noAuthor
            Log.CodeContext -> noAuthor
            Log.LinkedIssue -> noAuthor
            Log.SimilarPrs -> noAuthor
            Log.AdrIndex -> noAuthor
        (Just _, Just _) -> noAuthor
  where
    conversationWithBots threads = do
        conversation <- conversationOf threadOwner threads
        bots <- obj .:? "bots" >>= maybe (pure []) (traverse (withObject "bot" botOf))
        pure conversation {Conversation.bots}
    noConversation = fail "only earlier_threads holds a conversation"
    noAuthor = fail "only pr_body names its author"

{- | A file of the diff. Its @status@ is the union's discriminator, as
@git diff --name-status@ names it: a rename or copy adds its @from@ path.
Its test marks are optional keys, each left out at its default, as an older
log has none.
-}
diffFileEncoding :: DiffFile -> Encoding
diffFileEncoding file =
    pairs $
        "path" .= Review.pathText file.path
            <> "status" .= changeCaseText (changeCase file.change)
            <> case file.change of
                Renamed from -> "from" .= Review.pathText from
                Copied from -> "from" .= Review.pathText from
                Added -> mempty
                Modified -> mempty
                Deleted -> mempty
                TypeChanged -> mempty
            <> foldMap (("filtered" .=) . filterName) file.filtered
            <> testMarksData file.marks
            <> pair "hunks" (list hunkEncoding file.hunks)

diffFileOf :: Value -> Parser DiffFile
diffFileOf = withObject "diff file" $ \obj ->
    DiffFile
        <$> (obj .: "path" >>= pathNamed)
        <*> ( obj .: "status" >>= named "file status" (parseByName changeCaseText) >>= \case
                AddedCase -> pure Added
                ModifiedCase -> pure Modified
                DeletedCase -> pure Deleted
                RenamedCase -> Renamed <$> (obj .: "from" >>= pathNamed)
                CopiedCase -> Copied <$> (obj .: "from" >>= pathNamed)
                TypeChangedCase -> pure TypeChanged
            )
        <*> (obj .:? "filtered" >>= traverse (named "filter" (parseByName filterName)))
        <*> testMarksOf obj
        <*> (obj .: "hunks" >>= traverse hunkOf)

{- | A file's @review-test@ attribute as @test_attr@, @set@ or @unset@, and
its Rust test spans as @test_spans@, new-side @start@ to @end@ lines.
-}
testMarksData :: TestMarks -> Series
testMarksData marks =
    foldMap ("test_attr" .=) (testAttrName marks.testAttr)
        <> case marks.testSpans of
            [] -> mempty
            spans -> pair "test_spans" (list testSpanEncoding spans)

testMarksOf :: Object -> Parser TestMarks
testMarksOf obj =
    TestMarks
        <$> ( obj .:? "test_attr"
                >>= maybe (pure Noise.Unspecified) (named "test attribute" testAttrNamed)
            )
        <*> (obj .:? "test_spans" >>= maybe (pure []) (traverse testSpanOf))
  where
    testAttrNamed raw =
        find ((== Just raw) . testAttrName) [minBound .. maxBound]

-- | Unspecified, the default, is never written.
testAttrName :: Noise.AttrState -> Maybe Text
testAttrName = \case
    Noise.Set -> Just "set"
    Noise.Unset -> Just "unset"
    Noise.Unspecified -> Nothing

testSpanEncoding :: Review.Lines -> Encoding
testSpanEncoding span' =
    pairs
        ( "start" .= Review.lineNumber (Review.linesStart span')
            <> "end" .= Review.lineNumber (Review.linesEnd span')
        )

testSpanOf :: Value -> Parser Review.Lines
testSpanOf = withObject "test span" $ \obj -> do
    start <- obj .: "start" >>= lineOf
    end <- obj .: "end" >>= lineOf
    if end < start
        then fail "a test span ends at its start or past it"
        else pure (Review.spanning start end)
  where
    lineOf n =
        ijsonNatural n >>= maybe (fail "a line counts from 1") pure . Review.lineFrom

hunkEncoding :: Hunk -> Encoding
hunkEncoding hunk = pairs ("start" .= hunk.start <> "count" .= hunk.count)

hunkOf :: Value -> Parser Hunk
hunkOf = withObject "hunk" $ \obj ->
    Hunk <$> (obj .: "start" >>= ijsonNatural) <*> (obj .: "count" >>= ijsonNatural)

{- | A shard's scope, an optional boolean key: absent on a 'Whole' shard,
so it writes what an older kernel wrote, and every older shard reads
'Whole'. A third scope would need a key of its own.
-}
shardScopeData :: Log.ShardScope -> Series
shardScopeData = \case
    Log.Whole -> mempty
    Log.TestsOnly -> "tests" .= True

shardScopeOf :: Object -> Parser Log.ShardScope
shardScopeOf obj =
    obj .:? "tests" <&> \case
        Just True -> Log.TestsOnly
        Just False -> Log.Whole
        Nothing -> Log.Whole

{- | The PR's conversation, optional beside the gathered @body@ of
@earlier_threads@. Each comment's author and association are stored, so the
decoder runs 'Conversation.trusted' again: no text it would leave out reads
back.
-}
conversationEncoding :: Conversation.Conversation -> Encoding
conversationEncoding c =
    pairs $
        pair "entries" (list entryEncoding c.entries)
            <> pair "threads" (list threadEncoding c.threads)
            <> "bullets_not_read" .= c.bulletsNotRead
            <> "comments_not_read" .= c.commentsNotRead
            <> "reviews_not_read" .= c.reviewsNotRead
            <> "threads_not_read" .= c.threadsNotRead
            <> "untrusted" .= c.untrusted
  where
    entryEncoding e = pairs ("kind" .= entryKindText e.kind <> commentData e.comment)
    threadEncoding t =
        pairs $
            ( case t.file of
                Conversation.AtPath path -> "path" .= Review.pathText path
                Conversation.AtOddPath raw -> "odd_path" .= raw
            )
                <> ( case t.anchor of
                        Conversation.OnLine n -> "line" .= n
                        Conversation.OnFile -> mempty
                   )
                <> "resolved" .= t.resolved
                <> "outdated" .= t.outdated
                <> pair "comments" (list (pairs . commentData) t.comments)
                <> "not_read" .= t.notRead
                <> "untrusted" .= t.untrusted

commentData :: Conversation.Trusted Conversation.Comment -> Series
commentData t =
    bylineData c.author c.association
        <> "created_at" .= Field.encode Field.time c.createdAt
        <> "body" .= c.body
        <> visibilityData c.visibility
  where
    c = Conversation.trustedValue t

-- | An app bot's comment: its login, time, body and whether it is hidden.
botData :: Conversation.BotComment -> Series
botData b =
    "login" .= b.login
        <> "created_at" .= Field.encode Field.time b.createdAt
        <> "body" .= b.body
        <> visibilityData b.visibility

-- | 'botData''s inverse.
botOf :: Object -> Parser Conversation.BotComment
botOf o =
    Conversation.BotComment
        <$> o .: "login"
        <*> (o .: "created_at" >>= named "time" (Field.decode Field.time))
        <*> o .: "body"
        <*> visibilityOf o

visibilityData :: Conversation.Visibility -> Series
visibilityData = \case
    Conversation.Shown -> mempty
    Conversation.Hidden reason ->
        "hidden" .= True
            <> foldMap (\(Conversation.Reason r) -> "hidden_reason" .= r) reason

-- | 'visibilityData''s inverse.
visibilityOf :: Object -> Parser Conversation.Visibility
visibilityOf o =
    o .:? "hidden" >>= \case
        Nothing -> pure Conversation.Shown
        Just True -> Conversation.Hidden . fmap Conversation.Reason <$> o .:? "hidden_reason"
        Just False -> fail "\"hidden\" is true or left out"

-- | Who wrote a text: ours (@viewer@) or by a @login@, and their tie to the repository.
bylineData :: Conversation.Author -> Conversation.Association -> Series
bylineData author association =
    ( case author of
        Conversation.Viewer -> "viewer" .= True
        Conversation.Login login -> "login" .= login
    )
        <> "association" .= Conversation.associationText association

-- | 'bylineData''s inverse.
bylineOf :: Object -> Parser (Conversation.Author, Conversation.Association)
bylineOf o = do
    viewer <- o .:? "viewer"
    login <- o .:? "login"
    author <- case (viewer, login) of
        (Just True, Nothing) -> pure Conversation.Viewer
        (Nothing, Just name) -> pure (Conversation.Login name)
        _ -> fail "a text is ours (\"viewer\") or by a \"login\""
    association <- Conversation.associationOf <$> o .: "association"
    pure (author, association)

entryKindText :: Conversation.EntryKind -> Text
entryKindText = \case
    Conversation.PrComment -> "comment"
    Conversation.ReviewBody -> "review"

conversationOf ::
    ([Conversation.Comment] -> Conversation.Owner) ->
    Value ->
    Parser Conversation.Conversation
conversationOf threadOwner = withObject "conversation" $ \obj ->
    Conversation.Conversation
        <$> (obj .: "entries" >>= traverse entryOf)
        <*> (obj .: "threads" >>= traverse threadOf)
        -- Stored beside the conversation: the caller reads them.
        <*> pure []
        <*> obj .: "bullets_not_read"
        <*> (obj .: "comments_not_read" >>= ijsonNatural)
        <*> (obj .: "reviews_not_read" >>= ijsonNatural)
        <*> (obj .: "threads_not_read" >>= ijsonNatural)
        <*> (obj .: "untrusted" >>= ijsonNatural)
  where
    entryOf = withObject "entry" $ \o ->
        Conversation.Entry
            <$> (o .: "kind" >>= named "entry kind" (parseByName entryKindText))
            <*> trustedOf o
    -- The owner is rebuilt from the comments, never stored: they cannot disagree.
    threadOf = withObject "thread" $ \o -> do
        comments <- o .: "comments" >>= traverse (withObject "comment" trustedOf)
        Conversation.ReviewThread
            <$> ( o .:? "path" >>= \case
                    Just path -> Conversation.AtPath <$> pathNamed path
                    Nothing -> Conversation.AtOddPath <$> o .: "odd_path"
                )
            <*> ( maybe Conversation.OnFile Conversation.OnLine
                    <$> (o .:? "line" >>= traverse ijsonNatural)
                )
            <*> o .: "resolved"
            <*> o .: "outdated"
            <*> pure (threadOwner (map Conversation.trustedValue comments))
            <*> pure comments
            <*> (o .: "not_read" >>= ijsonNatural)
            <*> (o .: "untrusted" >>= ijsonNatural)
    trustedOf o = do
        (author, association) <- bylineOf o
        createdAt <- o .: "created_at" >>= named "time" (Field.decode Field.time)
        body <- o .: "body"
        visibility <- visibilityOf o
        maybe
            (fail "a comment the gather would not trust")
            pure
            ( Conversation.trusted
                id
                Conversation.Comment {author, association, createdAt, body, visibility}
            )
