-- | A hand-back taken: a worker's by its hook, a piped one by the lead, and how its span ends.
module App.Shell.Handback (
    sliceHalted,
    handbackAnswer,
    aheadOfWorked,
    pipedPlan,
    commandEnding,
) where

import App.Command (
    Command (..),
    CommandRefusal (..),
    RunCommand (..),
    failureText,
 )
import App.Next (pullRequestOf)
import App.Shell.Artifacts (Reread, ending, readBytes)
import App.Shell.Commit (
    Loaded (..),
    LockedRun (..),
    Output (..),
    Plan (..),
    Stamp (..),
    Unplanned (..),
    Written (..),
    childrenTold,
    commit,
    explainIn,
    handbackPlan,
    keptLines,
    nextAsk,
    printed,
    record,
    recordedLines,
    refusedText,
    strictHatch,
    unlogged,
 )
import App.Shell.Gather (runPrRef)
import App.Shell.HookStart (onHookRun, spanHead)
import App.Shell.PlanOf (heldFor, planOf)
import App.Shell.Plans (reviewerAlready)
import App.Shell.Program (Answer (..), Shell)
import App.Shell.Reads (
    CommandReads (..),
    namedFile,
    readAhead,
    verifierHandback,
 )
import App.Shell.Replay (runHere)
import App.Shell.Settled (dueBefore, settledFirst)
import App.Store.Log (Appending (..), Log, eventsOnly)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Bifunctor qualified as Bifunctor
import Data.Either (fromRight)
import Data.Foldable (toList, traverse_)
import Data.Functor ((<&>))
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Engine.Graph.Flow (AgentRole (..))
import Engine.Graph.Graph (OpenGraph (..))
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Event (Start (..))
import Engine.Run.Stored.Span (SpanEnding (WithHandback))
import Engine.Run.Stored.Span qualified as Event (Told (..))
import Facts.Review.Api (ReviewEvent (..), ReviewerMove (..))
import Facts.Review.Api qualified as Adr
import Facts.Review.Api qualified as Review
import Facts.Review.Api qualified as Reviewer
import Facts.Review.Effects.Ctx (Ctx)
import Facts.Workgraph.Api (SliceMove (..), WorkgraphEvent (..))
import Facts.Workgraph.Logic.Slice qualified as Slice
import Processes.Handbacks.Api (
    PipedIn (..),
    ReadAhead (..),
    Worked (..),
    endedWithHandback,
    endingOf,
    handbackFailure,
    handbackWord,
    sectionsAhead,
    tokenOf,
    unloggedGaps,
    verifierTold,
 )
import Processes.Handbacks.Api qualified as Attempt
import Processes.Handbacks.Api qualified as Handback
import Processes.Handbacks.Data.Stored.Refusal (refusalCase)
import Processes.Hooks.Api (
    Call (..),
    HandbackSpan (..),
    HandbackVerdict (..),
    HookHandback (..),
    SpanLink (..),
    aboutKnown,
    followedAt,
    handbackRefusedSource,
    handbackVerdict,
    hookSources,
    loggedAlready,
    runsNoStep,
    sliceStoppedSource,
    spanEnd,
    spanIn,
 )
import Processes.Hooks.Api qualified as Hook
import Processes.Hooks.Data.Stored.Observation qualified as Observation
import Processes.Hooks.Workflows.Slot (callerSpan)
import Run.Event (Envelope (..), Event (..), Source (..))
import Run.Fold qualified as Fold
import Run.State (RunState (..), WorkerNode (..), askedAt)
import Run.State qualified as State
import Run.Table (Steps, familyOf)
import Shared.Console (Failure (..))
import Shared.Effects.Git (Git)
import Shared.Effects.Github qualified as Gh
import Shared.Stored.Id (AgentId (..), Key (..), RunId, SliceId, SpanId (..))

{- | A hand-back no step of the run reads, its report its spawner's alone: it
ends its worker's span ('Fold.returnOf'), at its node if it names one,
whatever its report says (one with no token reads as ready). A role of no
step of this flow ('runsNoStep') logs its Gap: lines here, as a step's
hand-back logs them ('handbackPlan'); any other logs none here (a
reviewer's log as 'reviewerTold' settles it). It is silent but for each
Gap: line that logs no gap.
-}
returnedAlone ::
    Steps ->
    OpenGraph ->
    RunState ->
    AgentRole ->
    Maybe AgentId ->
    Maybe WorkerNode ->
    Text ->
    Plan
returnedAlone steps g state role agent node message =
    Plan
        (maybeToList (Fold.returnOf state role agent node (endingOf message)) <> gaps)
        (\_ _ -> printed (unloggedGaps (Handback.messageGapLines message)))
  where
    gaps
        | runsNoStep steps g role =
            Handback.messageGaps (Handback.stepArea (askedAt state)) role message
        | otherwise = []

{- | A reviewer's hand-back the lead pipes in when the hook missed it: it
ends that reviewer's worker as the kernel settles it ('reviewerTold'), with
the events its block adds first, and keeps the text on the event. It ends
the span the slot's worker holds too, if one is open ('Fold.returnOf'), so
no span stays open past its hand-back; a hook's later end of it writes
nothing ('plannedSource'). One the hook or the lead recorded already logs
nothing.
-}
reviewerHandback ::
    Stamp -> Loaded -> AgentRole -> Review.Slot -> ReadAhead -> Text -> Plan
reviewerHandback stamp run role reviewer ahead message
    | Reviewer.holds (State.fuelOf run.state) reviewer move run.state.reviewers =
        reviewerAlready run.state.review.rejected reviewer move
    | otherwise =
        Plan
            (added <> [OfReview (ReviewerMoved reviewer move)] <> maybeToList ended)
            ( \_ new ->
                printed (recordedLines new <> unloggedGaps (Handback.messageGapLines message))
            )
  where
    -- Piped in by hand, it names no span: its findings name none ('Log.RaisedIn').
    (added, told') = reviewerTold stamp run role reviewer Nothing ahead message
    move = ReviewerHandedBack told' (Just message)
    {- A known gap: this end has no usage to report, and a hook's later end
    of the span, which has its real usage, writes nothing: the span is no
    longer open. The replace path ('Fold.endSpan') takes only a span ended
    with no hand-back, so carrying the usage over needs a new parked state in the
    fold and a usage merge in the reports. It costs the span's token count
    only when the lead's pipe lands before the hook's end. -}
    ended =
        Fold.returnOf
            run.state
            role
            Nothing
            (Just (State.OnReviewer reviewer))
            (WithHandback told' message)

{- | What a reviewer's hand-back tells, and the events it adds, which the run
takes ('Attempt.settleAttempt'), raised by its worker's span when known:
its block's as far as it reads, the told keeping what did not read as its
concern; none when the run refuses its
events, so rejected. Its @Gap:@ lines log however it settles,
met at the step the run is at. Its findings' lines read by the diff
sections read before the lock ('readAhead'). A slot the plan lacks is told by its token,
as any hand-back is: the work graph refuses or ignores its end.
-}
reviewerTold ::
    Stamp ->
    Loaded ->
    AgentRole ->
    Review.Slot ->
    Maybe SpanId ->
    ReadAhead ->
    Text ->
    ([Event], Event.Told)
reviewerTold stamp run role reviewer by ahead message =
    case Attempt.attemptCtx
        run.state.start.flow
        (State.fuelOf run.state)
        run.state.review
        run.state.reviewers
        reviewer
        by
        (sectionsAhead ahead) of
        Nothing -> ([], Event.Told (handbackWord (tokenOf message)))
        Just ctx -> case Attempt.settleAttempt ctx here role refusal message of
            (gaps, Attempt.Accepted added word concern) ->
                (added <> gaps, maybe (Event.Told word) (Event.Concerned word) concern)
            (gaps, Attempt.Refused why) -> (gaps, Event.Rejected why)
  where
    here = Handback.stepArea (askedAt run.state)
    refusal added = case commit stamp run (map (Cli,) added) of
        Right _ -> Nothing
        Left refused' ->
            let failure = explainIn run.g run.state refused'
             in Just (failure.what <> " - " <> failure.why)

{- | A slice's worker stopped with its span, as @state slice stopped@
records it: none when the span works no slice of the plan, so a brief
naming another never keeps its span open, or a stop the lead recorded
holds already ('Slice.holds'). A run that is over moves no slice: only its
span ends.
-}
sliceHalted :: RunState -> SpanLink -> [(Source, Event)]
sliceHalted state link =
    [ ( sliceStoppedSource link.run link.spanId
      , OfWorkgraph (SliceMoved slice WorkerStopped)
      )
    | not (State.over state)
    , Just (OnSlice slice) <- [State.spanNode state link.spanId]
    , not (Slice.holds (State.fuelOf state) slice WorkerStopped state.slices)
    , Right _ <- [Work.known Slice.kind slice state.slices]
    ]

-- | A step runner's hand-back, recorded in the run found: its span is read first, then the run is locked.
handbackAnswer ::
    (Shell es) => Steps -> Call -> RunId -> HookHandback -> Eff es Answer
handbackAnswer steps call found handback = do
    link <- callerSpan call
    runExceptT (traverse spanRead link) >>= \case
        -- A run that does not replay is told, logging nothing: never read as no verifier's, its verdicts dropped.
        Left failure -> pure (Says (aboutKnown (Just found) (failureText "hook" failure)))
        Right spanned -> do
            pr <- runPr
            onHookRun found call.session pr $
                handbackSettled steps handback spanned
  where
    spanRead link =
        HandbackSpan link <$> lift (spanHead link) <*> ExceptT (spanAhead link)
    spanAhead link =
        readAhead link.run (\state -> State.spanNode state link.spanId) handback.message
    -- GitHub unread is no PR: the hook speaks.
    runPr = fromRight Nothing . pullRequestOf <$> (Gh.prView =<< runPrRef)

-- | The lines a step runner's hand-back logs, and what its hook answers.
handbackSettled ::
    Steps ->
    HookHandback ->
    Maybe HandbackSpan ->
    LockedRun ->
    ([Envelope], Answer)
handbackSettled steps handback spanned locked@(LockedRun stamp run) =
    case ( loggedAlready run.logged sources || pipedFirst
         , Fold.childRunsAwaited run.g run.state (familyOf steps role)
         , followedAt steps run.g run.state role
         ) of
        (True, _, _) -> ([], Says "")
        {- A child run's lead, at the await of its run: its hand-back ends its span,
        and settles the child first when the child's own never came. -}
        (False, Just (child : _), _) -> planned (Just child)
        (False, Just [], _) -> settled (Plan [] (\_ _ -> mempty))
        (False, Nothing, True) -> planned Nothing
        -- A worker beside the advice, a reviewer among them, or of no step of this flow.
        (False, Nothing, False) ->
            settled (returnedAlone steps run.g run.state role agentId Nothing message)
  where
    message = handback.message
    role = handback.role
    agentId = handback.agent.agentId
    sources = hookSources run.state.run handback.agent role message
    own = spanIn run.state.run ((.link) <$> spanned)
    node = State.spanNode run.state =<< own
    -- The lead piped this hand-back in first, ending the span with it: the hook's is held.
    pipedFirst = any (endedWithHandback (keptLines run)) own
    {- A reviewer never comes here: its family is spawned beside the advice, and the run
    awaits it at review_agents, never at its own forked review_group. So its unreadable
    hand-back still ends its span, rejected, through 'reviewerTold'. -}
    planned child =
        either
            (handbackRefused locked handback own child)
            settled
            ( handbackPlan
                steps
                stamp.head
                run.g
                run.state
                (nextAsk run)
                role
                agentId
                child
                (State.nodeSlice =<< node)
                message
            )
    settled plan =
        Says . either (failureText "handback") (.text)
            <$> recordEnding locked sources added ended plan
    (added, spanEnding) =
        spanSettled locked handback own node (maybe NoneAhead (.ahead) spanned)
    -- Its span ends with its hand-back, in one write: a refused hand-back ends none.
    ended = maybeToList $ do
        spanId <- own
        spanEnd run.state spanId spanEnding handback.usage ((.head) =<< spanned)

{- | What a hand-back's block adds, and how it ends its span: a reviewer's is
settled first ('reviewerTold'), then a verifier's verdicts ('verifierTold'), and
any other's is told by its token.
-}
spanSettled ::
    LockedRun ->
    HookHandback ->
    Maybe SpanId ->
    Maybe WorkerNode ->
    ReadAhead ->
    ([Event], SpanEnding)
spanSettled (LockedRun stamp run) handback own node ahead = case node of
    Just (OnReviewer slot) ->
        told (reviewerTold stamp run handback.role slot own ahead message)
    Just (OnSlice _) -> verifiedOrToken
    Just (OnVerifier _) -> verifiedOrToken
    Just OnNoNode -> verifiedOrToken
    Nothing -> verifiedOrToken
  where
    message = handback.message
    told = fmap (`WithHandback` message)
    verifiedOrToken = maybe ([], endingOf message) told (verifierTold run.state ahead message)

{- | Records a hand-back's plan, then the events its block adds, then its span's
end. The block's events only when that end moves the reviewer or the verifier:
the lead's pipe may have logged them.
-}
recordEnding ::
    LockedRun ->
    [Source] ->
    [Event] ->
    [(Source, Event)] ->
    Plan ->
    ([Envelope], Either Failure Output)
recordEnding (LockedRun stamp run) sources added ended plan =
    record
        stamp
        run
        (take (length plan.events + length blockEvents) sources <> map fst ended)
        ( Right
            plan
                { events = plan.events <> blockEvents <> map snd ended
                , say = childrenTold run.g plan.say
                }
        )
  where
    blockEvents = case commit stamp run ended of
        Right (_, after)
            | after.state.reviewers /= run.state.reviewers
                || after.state.verifiers /= run.state.verifiers ->
                added
            | otherwise -> []
        Left _ -> []

{- | A refused hand-back records nothing the flow reads: an observation keeps
it, so @state sql@ shows what the stop then ends with no hand-back.
-}
handbackRefused ::
    LockedRun ->
    HookHandback ->
    Maybe SpanId ->
    Maybe RunId ->
    Handback.Refusal ->
    ([Envelope], Answer)
handbackRefused (LockedRun stamp run) handback own child refusal =
    case commit stamp run [(source, Observed seen)] of
        Right (written, _) -> (map (.envelope) written, answer)
        -- Denied only once its refusal is logged: the retry reads it.
        Left refused' ->
            ( []
            , Says (failure <> refusedText "handback" run refused')
            )
  where
    message = handback.message
    role = handback.role
    agentId = handback.agent.agentId
    source = handbackRefusedSource run.state.run agentId role message
    seen = Observation.HandbackRefused key role own refusal message
    key = maybe Main AgentKey agentId
    failure = failureText "handback" (handbackFailure run.state role child refusal)
    -- Read before this refusal's write: a retry of the same text logs nothing new.
    answer = case handbackVerdict key (map (.event) (toList run.logged)) (refusalCase refusal) of
        LetThrough -> Says failure
        DenyOnce why -> Denies why failure

-- | What a verifier's or a reviewer's hand-back needs read before the lock.
aheadOfWorked ::
    (Ctx :> es, Git :> es, Log :> es) =>
    Maybe Worked -> Text -> Eff es (Either Failure ReadAhead)
aheadOfWorked worked message = case worked of
    Just (WorkedVerifier group) -> aheadOf (OnVerifier group)
    Just (WorkedReviewer reviewer) -> aheadOf (OnReviewer reviewer)
    Just (WorkedSlice _) -> pure (Right NoneAhead)
    Nothing -> pure (Right NoneAhead)
  where
    aheadOf node =
        runHere
            >>= maybe
                (pure (Right NoneAhead))
                (\run -> readAhead run (const (Just node)) message)

-- | What a piped hand-back records, by the node its worker worked. A strict run takes none.
pipedPlan ::
    Steps ->
    PipedIn ->
    Either Failure ReadAhead ->
    LockedRun ->
    Either Unplanned Plan
pipedPlan steps piped ahead locked@(LockedRun stamp run) = do
    traverse_
        (Left . Refusing . StrictHatch)
        (strictHatch run.state.start (HandbackOf piped.role piped.child piped.worked))
    unlogged $ case piped.worked of
        Just (WorkedReviewer reviewer) ->
            ahead <&> \read' ->
                reviewerHandback stamp run piped.role reviewer read' piped.message
        Just (WorkedSlice slice) -> pipedWorkerPlan steps piped (Just slice) locked
        Just (WorkedVerifier group) ->
            ahead >>= \read' -> verifierHandback run group read' piped.message
        Nothing -> pipedWorkerPlan steps piped Nothing locked

-- | 'pipedPlan' for a worker that is no reviewer or verifier, on the slice it names.
pipedWorkerPlan ::
    Steps -> PipedIn -> Maybe SliceId -> LockedRun -> Either Failure Plan
pipedWorkerPlan steps piped slice (LockedRun stamp run)
    -- The hook's rule ('followedAt'): no step of the run reads it.
    | runsNoStep steps run.g piped.role =
        Right
            ( returnedAlone
                steps
                run.g
                run.state
                piped.role
                Nothing
                (OnSlice <$> slice)
                piped.message
            )
    | otherwise =
        Bifunctor.first
            (handbackFailure run.state piped.role piped.child)
            ( handbackPlan
                steps
                stamp.head
                run.g
                run.state
                (nextAsk run)
                piped.role
                Nothing
                piped.child
                slice
                piped.message
            )

{- | What a command appends and prints, its run locked: a held one only its
refusal, any other its plan, after the events due before it.
-}
commandEnding ::
    Steps ->
    Reread ->
    CommandReads ->
    RunCommand ->
    LockedRun ->
    (Appending, Either Failure Output)
commandEnding steps again reads' command (LockedRun stamp run) =
    case heldFor reads'.answerer command stamp run of
        Just failure -> (eventsOnly [], Left failure)
        Nothing ->
            let (owed, asked) = dueBefore command stamp run
             in ending
                    again
                    (readBytes (toList (namedFile reads'.wordsRead)))
                    stamp
                    run
                    (settledFirst owed <$> planOf steps reads' (LockedRun stamp asked) command)
