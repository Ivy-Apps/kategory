{- | A review reviewer's attempt as its hand-back settles it: the block it
carries read into the log's events, and the token its end records. Pure:
the shell dry-runs the events on the run before it writes them, and a
refusal there fails the attempt too ('Run.Event.Rejected').
-}
module Processes.Handbacks.Logic.Attempt (
    AttemptCtx (..),
    attemptCtx,
    Settled (..),
    settleAttempt,
    citedPlaces,
    kernelDrop,
    verdictsOf,
    Checked (..),
    settleVerdicts,
    Cover (..),
    Continuing (..),
    continuing,
    cover,
) where

import Data.Foldable (fold, toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (AgentRole)
import Engine.Plan.Work qualified as Work
import Engine.Run.LineOne (lineOneWord)
import Engine.Run.Stored.Concern (Concern (..))
import Engine.Run.Stored.Principal (Op (Continuer))
import Engine.Run.Stored.Span (TokenWord (..), Told (..))
import Facts.Gaps.Data.Stored.Gap (GapArea)
import Facts.Review.Api (
    ReviewEvent (
        FileReviewed,
        FindingRaised,
        FindingTriaged,
        FindingVerified,
        RequirementJudged
    ),
 )
import Facts.Review.Data.Stored.Finding (
    Decision (Dropped),
    Discard (..),
    DiscardReason (OutsideDiff),
    DropReason (Discarded),
    Finding (..),
    FindingId,
    Location,
    findingIdText,
 )
import Facts.Review.Data.Stored.Raise (Raise (..), RaisedIn (..))
import Facts.Review.Data.Stored.Repair (Repair)
import Facts.Review.Data.Stored.Reviewer (Reviewer (..))
import Facts.Review.Data.Stored.Slot (Placed (..), Slot (..))
import Facts.Review.Data.Stored.Verification (Verification)
import Facts.Review.Logic.DiffLines (Sections, sourcePlace)
import Facts.Review.Logic.Evolve (ReviewerWork)
import Facts.Review.Logic.Evolve qualified as Reviewer
import Facts.Review.Logic.Handback (
    ReviewBlock (..),
    VerdictBlock (..),
    VerdictError (..),
    foundFinding,
    foundRepairs,
    movedTo,
    omission,
    parseBlock,
    parseVerdicts,
    renderBlockError,
    verdictRepairs,
 )
import Facts.Review.Logic.Log (ReviewLog)
import Facts.Review.Logic.Log qualified as Log
import Facts.Review.Logic.Roles qualified as Roles
import Facts.Review.Logic.Verification (VerifyRefusal, renderRefusal)
import Facts.Review.View.Render (Hunks)
import Processes.Handbacks.Logic.Handback (
    messageGaps,
    parseHandback,
    proseLines,
    refusalText,
    tokenPayload,
 )
import Processes.Hooks.Data.Stored.Observation (Observation (HandbackRepaired))
import Run.Event (
    Event (Observed, OfReview),
 )
import Shared.Stored.FilePath (Path)
import Shared.Stored.Fuel (Fuel, UnreadFiles, atFuel, unreadFiles)
import Shared.Stored.Fuel qualified as Fuel
import Shared.Stored.Id (AgentId, SpanId)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.StepArtifact (NonBlank, RunFlow, knownNonBlank)

-- | What settling an attempt of a slot reads besides its hand-back.
data AttemptCtx = AttemptCtx
    { slot :: Slot
    , flow :: RunFlow
    -- ^ The run's flow, which decides whether a finding outside the diff is dropped ('Log.outsideDiff').
    , hunks :: Maybe Hunks
    {- ^ The diff's hunks, once gathered ('Log.gatheredHunks'). Their files say
    whether a path keeps or loses git's @a/@ @b/@ prefix.
    -}
    , listed :: Set RequirementId
    -- ^ The requirements the slot judges: a group's, none for a lane.
    , freshIds :: [FindingId]
    -- ^ The ids its findings take, in their local @F<k>@ order ('Log.freshFindingIds').
    , handover :: Log.Remaining
    -- ^ The files its attempts left to read, before this one ('Log.remaining').
    , by :: Maybe SpanId
    -- ^ The span of the worker whose hand-back this is: none for one piped in by hand.
    , sections :: Sections
    -- ^ The diff file's sections the hand-back's lines may count ('sourcePlace'): none when not read.
    }
    deriving stock (Eq, Show)

{- | The context of the slot's next settled attempt, by the span given, in
this review at its Fuel: none for a slot the plan lacks, whose end the work
graph refuses or ignores. A level that leaves unread files unread
('unreadFiles') never hands over: a @READY@ stays @READY@, and the files
stay in the review's unread list ('Log.uncovered').
-}
attemptCtx ::
    RunFlow ->
    Fuel ->
    ReviewLog ->
    ReviewerWork ->
    Slot ->
    Maybe SpanId ->
    Sections ->
    Maybe AttemptCtx
attemptCtx flow fuel log' work slot by sections =
    either (const Nothing) (Just . ctxOf) (Work.known Reviewer.kind slot work)
  where
    ctxOf placed =
        AttemptCtx
            { slot
            , flow
            , hunks = Log.gatheredHunks log'
            , listed = case placed.reviewer of
                Locked _ -> Set.empty
                Grouped _ requirements -> Set.fromList (toList requirements)
            , freshIds = Log.freshFindingIds slot.reviewer log'
            , handover = case atFuel fuel unreadFiles of
                Fuel.LeaveUnread -> Log.NeverHandsOver
                Fuel.HandToSuccessor -> Log.remaining slot log'
            , by
            , sections
            }

{- | Who reads the files a reviewer's worker handed over unread: none, at
a level that leaves them unread ('unreadFiles'); a fresh successor; or
that worker's agent, resumed with its context kept.
-}
data Cover = LeaveUnread | Successor (Set Path) | Resume AgentId (Set Path)
    deriving stock (Eq, Show)

-- | Whether the harness gives the lead a tool that continues an agent which handed back.
data Continuing = CanContinue | CannotContinue
    deriving stock (Eq, Show)

-- | Whether the run's interface continues an agent ('Continuer').
continuing :: Set Op -> Continuing
continuing interface
    | Set.member Continuer interface = CanContinue
    | otherwise = CannotContinue

{- | Who reads these files the slot's last worker left unread, by the
'unreadFiles' row at the run's Fuel, whether the harness continues an
agent, the agent bound to each span, and the slot's attempts, oldest first.
Its agent is resumed when that worker was sent as a span bound to a known
agent and handed over; a resumed worker that hands over again takes a
successor, so each agent is resumed once. The resume window's expiry is the
caller's to apply.
-}
cover ::
    UnreadFiles ->
    Continuing ->
    Map SpanId AgentId ->
    [Work.Attempt] ->
    Set Path ->
    Cover
cover row continues agents attempts files = case (row, continues, resumed) of
    (Fuel.LeaveUnread, _, _) -> LeaveUnread
    (Fuel.HandToSuccessor, CannotContinue, _) -> Successor files
    (Fuel.HandToSuccessor, CanContinue, Nothing) -> Successor files
    (Fuel.HandToSuccessor, CanContinue, Just agent) -> Resume agent files
  where
    resumed = (\(span', _) -> Map.lookup span' agents) =<< Work.resumable attempts

{- | How an attempt settles: its hand-back taken, with the events its block
adds, in order, the token its end records and what of it the kernel did not
read; or refused with the reason its retry reads, adding nothing.
-}
data Settled = Accepted [Event] TokenWord (Maybe Concern) | Refused NonBlank
    deriving stock (Eq, Show)

{- | The attempt a hand-back of this text settles, given why the run refuses
events, if it does, and the gaps its @Gap:@ lines log, met here by this
worker, however it settles. Under any token its block is taken as far as it
reads ('parseBlock'), and what does not read, a trailer among it, is its
concern; a hand-back that is not @READY@ did not finish, so a section or a
verdict it left out is none. A @READY@, or no token, ends @AWAIT@, handing
over to a successor, while files the slot must read stay unread
('Log.Remaining'); any other token is the worker's own word. Refused: a
hand-back whose events the run refuses, so its span still ends.
-}
settleAttempt ::
    AttemptCtx ->
    GapArea ->
    AgentRole ->
    ([Event] -> Maybe Text) ->
    Text ->
    ([Event], Settled)
settleAttempt ctx here agent refusal message =
    ( messageGaps here agent message
    , maybe
        ( Accepted
            events
            told
            (Concern <$> nonEmpty (trailers <> map renderBlockError unread))
        )
        (Refused . knownNonBlank)
        (refusal events)
    )
  where
    said = fromMaybe ReadyWord (lineOneWord message)
    (written, errors) =
        parseBlock
            (foldMap Map.keysSet ctx.hunks)
            ctx.listed
            (Text.unlines (proseLines message))
    block = inSource ctx written
    events = blockEvents ctx agent block
    (told, unread) = case said of
        ReadyWord -> (readWord ctx.handover block.coverage, errors)
        other -> (other, filter (not . omission) errors)
    trailers = either (pure . refusalText) (const []) (parseHandback message)

-- | The block with each finding whose line counts the diff file's lines at its source line ('sourcePlace').
inSource :: AttemptCtx -> ReviewBlock -> ReviewBlock
inSource ctx block = block {findings = map sourced block.findings}
  where
    located found = (foundFinding found).location
    source = sourcePlace ctx.sections (fold ctx.hunks) (map located block.findings)
    sourced found = maybe found (`movedTo` found) (source (located found))

-- | Where a hand-back's findings sit as written, given the diff's hunks.
citedPlaces :: Hunks -> Text -> [Location]
citedPlaces hunks message =
    map ((.location) . foundFinding) block.findings
  where
    (block, _) = parseBlock (Map.keysSet hunks) Set.empty (Text.unlines (proseLines message))

{- | The block as events: each file read, each finding under its fresh id in
its @F<k>@ order, raised by the attempt's span, each followed by the repairs
reading it took and the kernel's drop of it, if any ('kernelDrop'), then
each requirement's verdict.
-}
blockEvents :: AttemptCtx -> AgentRole -> ReviewBlock -> [Event]
blockEvents ctx agent block =
    [ OfReview (FileReviewed ctx.slot.reviewer ctx.slot.shard path)
    | path <- Set.toList (Set.fromList block.coverage)
    ]
        <> concat
            (zipWith raised ctx.freshIds (sortOn ((.id) . foundFinding) block.findings))
        <> [ OfReview (RequirementJudged ctx.slot rid judgement why)
           | (rid, (judgement, why)) <- Map.toList block.requirements
           ]
  where
    raised fid found =
        withRepairs
            agent
            fid
            (foundRepairs found)
            (OfReview (FindingRaised (At (ThisRound ctx.slot.shard ctx.by)) finding))
            <> toList (kernelDrop ctx.flow ctx.hunks fid finding.location)
      where
        finding = (foundFinding found) {id = fid}

{- | The discard the kernel logs right after it raises this finding, where
the run drops it as outside the diff ('Log.outsideDiff'): so no lead
decides it and no verifier checks it.
-}
kernelDrop :: RunFlow -> Maybe Hunks -> FindingId -> Location -> Maybe Event
kernelDrop flow hunks fid location
    | Log.outsideDiff flow hunks location =
        Just
            ( OfReview
                (FindingTriaged fid (Dropped (Discarded (Discard OutsideDiff Nothing))))
            )
    | otherwise = Nothing

-- | An event read from an agent's hand-back about a finding, then each repair reading it took.
withRepairs :: AgentRole -> FindingId -> [Repair] -> Event -> [Event]
withRepairs agent fid repairs event =
    event : map (Observed . HandbackRepaired agent fid) repairs

-- | @AWAIT@ while files the slot must read stay unread after this attempt, else @READY@.
readWord :: Log.Remaining -> [Path] -> TokenWord
readWord handover covered = case handover of
    Log.NeverHandsOver -> ReadyWord
    Log.Remaining left
        | Set.null (left `Set.difference` Set.fromList covered) -> ReadyWord
        | otherwise -> AwaitWord

{- | A verifier's verdicts as the shell checked them before the lock: each
by its finding, passed or refused; or none, as the reviewed head did not
fetch, for this reason.
-}
data Checked
    = Checked [(FindingId, Either VerifyRefusal Verification)]
    | Unread Text
    deriving stock (Eq, Show)

{- | How a verifier group's attempt settles: a 'FindingVerified' for each
verdict that passed, kept however it settles, each followed by the repair
reading its line took; @READY@ once every finding of
the group has a verdict, logged before or passed here; else rejected, its
reason naming each finding still without one and why, which its retry
reads. A head that did not fetch rejects it with that reason.
-}
settleVerdicts ::
    -- | The group's findings.
    NonEmpty FindingId ->
    -- | The verdicts logged before, by finding.
    Map FindingId Verification ->
    -- | The hand-back.
    Text ->
    Checked ->
    ([Event], Told)
settleVerdicts findings logged message = \case
    Unread why ->
        ( []
        , Rejected
            (knownNonBlank ("the head did not fetch to check the verdicts: " <> why))
        )
    Checked checked ->
        ( concat
            [ withRepairs
                Roles.verifier
                fid
                (foldMap verdictRepairs (Map.lookup fid written))
                (OfReview (FindingVerified fid verdict))
            | (fid, Right verdict) <- checked
            ]
        , maybe (Told ReadyWord) (rejected checked) $
            nonEmpty [fid | fid <- toList findings, not (verified checked fid)]
        )
  where
    verified checked fid =
        Map.member fid logged || fid `elem` [passed | (passed, Right _) <- checked]
    rejected checked =
        Rejected
            . knownNonBlank
            . Text.intercalate "; "
            . map (missing checked)
            . toList
    missing checked fid =
        findingIdText fid <> ": " <> case (lookup fid checked, lookup fid malformed) of
            (Just (Left refusal), _) -> renderRefusal refusal
            (_, Just line) -> "its line does not fit the grammar: " <> line
            _ -> "no verdict"
    VerdictBlock written errors = verdictsOf findings message
    malformed = [(fid, line) | MalformedVerdict fid line <- errors]

{- | A verifier group's verdicts in its hand-back ('parseVerdicts'): below
line 1, then line 1's text after its token word as a fallback.
-}
verdictsOf :: NonEmpty FindingId -> Text -> VerdictBlock
verdictsOf findings message =
    parseVerdicts
        (sole findings)
        (fromMaybe "" (tokenPayload message))
        (Text.unlines (proseLines message))
  where
    sole = \case
        fid :| [] -> Just fid
        _ :| (_ : _) -> Nothing
