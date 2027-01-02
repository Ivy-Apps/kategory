-- | A hand-back taken: a worker's by its hook, a piped one by the lead, and how its span ends.
module App.Shell.Handback (
    handbackAnswer,
    aheadOfWorked,
    pipedIn,
    commandEnding,
) where

import App.Command (
    Command (..),
    CommandRefusal (..),
    RunCommand (..),
    failureText,
 )
import App.Effects.Log (Appending (..), Log, eventsOnly)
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
    underState,
    unlogged,
 )
import App.Shell.Gather (runPrRef)
import App.Shell.HookStart (onHookRun, spanHead)
import App.Shell.PlanOf (heldFor, planOf)
import App.Shell.Plans (reviewerAlready)
import App.Shell.Program (Shell)
import App.Shell.Reads (
    CommandReads (..),
    namedFile,
    readAhead,
    verifierHandback,
 )
import App.Shell.Replay (runHere)
import App.Shell.Settled (dueBefore, settledFirst)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Bifunctor qualified as Bifunctor
import Data.Either (fromRight)
import Data.Foldable (find, toList)
import Data.Functor ((<&>))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, (:>))
import Engine.Graph.Graph (placeName)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Event (Start (..))
import Engine.Run.Stored.Span (SpanEnding (WithHandback))
import Engine.Run.Stored.Span qualified as Event (Told (..))
import Facts.Notes.Api qualified as Notes
import Facts.Review.Api (ReviewEvent (..), ReviewerMove (..))
import Facts.Review.Api qualified as Adr
import Facts.Review.Api qualified as Review
import Facts.Review.Api qualified as Reviewer
import Facts.Review.Effects.Ctx (Ctx)
import Facts.Workgraph.Api (researcher)
import Processes.Handbacks.Api (
    PipedIn (..),
    ReadAhead (..),
    Worked (..),
    endedWithHandback,
    endingOf,
    handbackFailure,
    handbackWord,
    refusalCase,
    sectionsAhead,
    tokenOf,
    verifierTold,
 )
import Processes.Handbacks.Api qualified as Attempt
import Processes.Handbacks.Api qualified as Handback
import Processes.Hooks.Api (
    Answer (..),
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
    mapSaid,
    runsNoStep,
    spanEnd,
    spanIn,
 )
import Processes.Hooks.Api qualified as Hook
import Processes.Hooks.Api qualified as Observation
import Processes.Hooks.Workflows.Slot (callerSpan)
import Run.Event (Envelope (..), Event (..), Source (..))
import Run.Fold qualified as Fold
import Run.State (RunState (..), WorkerNode (..), askedAt)
import Run.State qualified as State
import Run.Table (Steps, familyOf)
import Shared.Console (Failure (..))
import Shared.Effects.Git (Git)
import Shared.Effects.Github qualified as Gh
import Shared.Show (cut)
import Shared.Stored.Id (
    AgentId (..),
    EventRef (..),
    Key (..),
    RunId,
    SliceId,
    SpanId (..),
    storedLoad,
 )
import Shared.Stored.StepArtifact (RunFlow (..))
import Shared.Stored.Text (oneLineText, plainLine, verbatimText)
import Shared.Stored.Words (tshow)

{- | A hand-back no step of the run reads, its report its spawner's alone: it
ends its worker's span ('Fold.returnOf'), at its node if it names one,
whatever its report says (one with no token reads as ready). It is silent.
-}
returnedAlone ::
    RunState ->
    AgentRole ->
    Maybe AgentId ->
    Maybe WorkerNode ->
    Text ->
    Plan
returnedAlone state role agent node message =
    Plan
        (maybeToList (Fold.returnOf state role agent node (endingOf message)))
        (\_ _ -> mempty)

{- | A reviewer's hand-back the lead pipes in when the hook missed it: it
ends that reviewer's worker as the kernel settles it ('reviewerTold'), with
the events its block adds first, and keeps the text on the event. It ends
the span the slot's worker holds too, if one is open ('Fold.returnOf'), so
no span stays open past its hand-back; a hook's later end of it writes
nothing ('Processes.Hooks.Logic.Source.plannedSource'). One the hook or the lead recorded already logs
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
            (\_ new -> printed (recordedLines new))
  where
    -- Piped in by hand, it names no span: its findings name none ('Facts.Review.Data.Stored.Raise.RaisedIn').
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
events, so rejected. Its findings' lines read by the diff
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
        Just ctx -> case Attempt.settleAttempt ctx role refusal message of
            Attempt.Accepted added word concern ->
                (added, maybe (Event.Told word) (Event.Concerned word) concern)
            Attempt.Refused why -> ([], Event.Rejected why)
  where
    refusal added = case commit stamp run (map (Cli,) added) of
        Right _ -> Nothing
        Left refused' ->
            let failure = explainIn run.g run.state refused'
             in Just (failure.what <> " - " <> failure.why)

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

{- | What a step runner's hand-back logs, and what its hook answers: its
@Gap:@ and @Decided:@ lines first ('linesLogged'), whatever its route then
does. A replay logs and tells nothing.
-}
handbackSettled ::
    Steps ->
    HookHandback ->
    Maybe HandbackSpan ->
    LockedRun ->
    ([Envelope], Answer)
handbackSettled steps handback spanned locked@(LockedRun _ run)
    | loggedAlready run.logged sources = ([], Says "")
    | otherwise =
        let lines' =
                linesLogged
                    steps
                    handback.agent.agentId
                    (spanIn run.state.run ((.link) <$> spanned))
                    handback.role
                    handback.message
                    locked
            (routed, answer) = handbackRouted steps handback spanned sources lines'.after
         in (lines'.written <> routed, mapSaid (underState lines'.told <>) answer)
  where
    sources = hookSources run.state.run handback.agent handback.role handback.message

{- | What a hand-back's @Gap:@ and @Decided:@ lines and its facts wrote and told, and the
run after them, which the hand-back's route acts on: its question's qid
counts on from them, and its refusal takes none of them away.
-}
data LinesLogged = LinesLogged
    { written :: [Envelope]
    , told :: Text
    , after :: LockedRun
    }

-- | A hand-back's @Gap:@ and @Decided:@ lines logged ('workerLinesLogged'), then the facts of its report ('factsLogged').
linesLogged ::
    Steps ->
    Maybe AgentId ->
    Maybe SpanId ->
    AgentRole ->
    Text ->
    LockedRun ->
    LinesLogged
linesLogged steps agent own role message locked =
    LinesLogged
        (said.written <> facts.written)
        (said.told <> facts.told)
        facts.after
  where
    said = workerLinesLogged steps agent role message locked
    facts = factsLogged steps own role message said.after

{- | The facts of a research report, each text the run does not hold yet, from
the span that handed it back: with no span known they are the lead's, who
piped it in. A review run keeps none, as its findings are its record.
-}
factsLogged ::
    Steps -> Maybe SpanId -> AgentRole -> Text -> LockedRun -> LinesLogged
factsLogged steps own role message locked@(LockedRun stamp run)
    | keepsFacts = case commit stamp run (map sourced (Notes.reportFacts origin message)) of
        Right (new, after) ->
            LinesLogged
                (map (.envelope) new)
                (savedFacts run.state.run new)
                (LockedRun stamp after)
        Left refusal -> LinesLogged [] (refusedText "handback" run refusal) locked
    | otherwise = LinesLogged [] "" locked
  where
    sourced fact = (Hook.factSource run.state.run fact, OfNote (Notes.FactLogged fact))
    origin = maybe (const Notes.ByLead) Notes.FromReport own
    keepsFacts =
        familyOf steps role == researcher && case run.state.start.flow of
            Leads _ -> True
            Reviews _ _ -> False

{- | The facts saved, by number, then the report's other lines the kernel
reads nothing of: a lead told no more than the numbers saves them again.
-}
savedFacts :: RunId -> [Written] -> Text
savedFacts run written = case NonEmpty.nonEmpty saved of
    Nothing -> ""
    Just facts ->
        "saved "
            <> numbers ((.seq) . fst <$> facts)
            <> " from the report: save none of it again\n"
            <> foldMap unnumbered (if length facts > 1 then toList facts else [])
  where
    saved =
        [ (w.envelope, fact)
        | w <- written
        , OfNote (Notes.FactLogged fact) <- [w.envelope.event]
        ]
    -- Nothing is logged between them, so the numbers have no gap.
    numbers seqs
        | NonEmpty.head seqs == NonEmpty.last seqs =
            "fact " <> tshow (NonEmpty.head seqs)
        | otherwise =
            "facts " <> tshow (NonEmpty.head seqs) <> "-" <> tshow (NonEmpty.last seqs)
    unnumbered (line, fact) = case fact.origin of
        Notes.FromReport _ Notes.Remainder -> othersTold (EventRef run line.seq) (verbatimText fact.text)
        Notes.FromReport _ Notes.NumberedLine -> ""
        Notes.ByLead -> ""

-- | The lines of a report that it did not number, all of them in the fact at this line: the first ones, cut.
othersTold :: EventRef -> Text -> Text
othersTold ref others
    | null prose = ""
    | otherwise =
        Text.unlines $
            ["not numbered, together in " <> tshow ref.seq <> ":"]
                <> map (("  " <>) . cut 300 . oneLineText . plainLine) (take shown prose)
                <> ["  the rest: " <> storedLoad ref | length prose > shown]
  where
    prose = filter (not . Text.null . Text.strip) (Handback.proseLines others)
    -- A hook's output is small, and the lead has the report itself.
    shown = 20

{- | A hand-back's lines the run does not hold yet, logged, each line that
logs nothing told with its fix. A run that refuses them is left as it was,
and says why.
-}
workerLinesLogged ::
    Steps -> Maybe AgentId -> AgentRole -> Text -> LockedRun -> LinesLogged
workerLinesLogged steps agent role message locked@(LockedRun stamp run) =
    case commit stamp run (map sourced unheld) of
        Right (new, after) ->
            LinesLogged
                (map (.envelope) new)
                (recordedLines new <> untold)
                (LockedRun stamp after)
        Left refusal ->
            LinesLogged [] (refusedText "handback" run refusal <> untold) locked
  where
    sourced line = (Hook.lineSource run.state.run agent line, Handback.lineEvent line)
    unheld =
        Hook.unheldLines
            run.state.run
            agent
            run.logged
            (Handback.loggedLines area role message)
    area =
        Handback.stepArea
            ( maybe
                (askedAt run.state)
                (placeName . fst)
                (Handback.stepHere steps run.g run.state role)
            )
    untold = foldMap Handback.unloggedText (Handback.unloggedLines message)

-- | What a hand-back's route logs, on the run after its lines, and what its hook answers.
handbackRouted ::
    Steps ->
    HookHandback ->
    Maybe HandbackSpan ->
    [Source] ->
    LockedRun ->
    ([Envelope], Answer)
handbackRouted steps handback spanned sources locked@(LockedRun stamp run) =
    case ( pipedFirst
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
            settled (returnedAlone run.state role agentId Nothing message)
  where
    message = handback.message
    role = handback.role
    agentId = handback.agent.agentId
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

{- | What a piped hand-back appends and prints: its @Gap:@ and @Decided:@
lines first ('linesLogged'), whatever its plan then does. A strict run takes
none, its lines neither.
-}
pipedIn ::
    Steps ->
    Reread ->
    PipedIn ->
    Either Failure ReadAhead ->
    LockedRun ->
    (Appending, Either Failure Output)
pipedIn steps again piped ahead locked@(LockedRun stamp run) =
    case strictHatch run.state.start (HandbackOf piped.role piped.child piped.worked) of
        Just hatch -> ending again [] stamp run (Left (Refusing (StrictHatch hatch)))
        Nothing ->
            let lines' = linesLogged steps Nothing (atWork run.state) piped.role piped.message locked
                LockedRun _ after = lines'.after
                plan = unlogged (pipedPlan steps piped ahead lines'.after)
                (appending, result) = ending again [] stamp after plan
             in ( Appending (lines'.written <> appending.events) appending.blobs
                , (printed lines'.told <>) <$> result
                )
  where
    -- A piped hand-back names no agent: its role's oldest worker, as 'Fold.returnOf' ends it.
    atWork state =
        SpanId . (.spawnedAt) <$> find ((== piped.role) . (.role)) state.workers

-- | What a piped hand-back records, by the node its worker worked.
pipedPlan ::
    Steps ->
    PipedIn ->
    Either Failure ReadAhead ->
    LockedRun ->
    Either Failure Plan
pipedPlan steps piped ahead locked@(LockedRun stamp run) = case piped.worked of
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
