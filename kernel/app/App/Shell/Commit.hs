-- | Events appended to a run's log under its lock, and what a write prints: its plan, its output, its refusal.
module App.Shell.Commit (
    LockedRun (..),
    refusedText,
    loggedOnRun,
    loggedAs,
    loggedAll,
    loggedOr,
    Plan (..),
    Output (..),
    printed,
    askedLine,
    writtenDown,
    recorded,
    nextLine,
    sliceAlready,
    heldAlready,
    handbackPlan,
    childrenTold,
    recordedLines,
    Written (..),
    Stamp (..),
    Loaded (..),
    keptEvents,
    keptLines,
    commit,
    record,
    strictHatch,
    explainIn,
    explainedIn,
    Unplanned (..),
    unlogged,
    nextSeq,
    nextAsk,
    stamped,
    Over (..),
    sentEvent,
    downOf,
    now,
) where

import App.Command (
    Command (..),
    CommandRefusal (..),
    explain,
    explainRefusal,
    failureText,
    hatchOf,
    refusedNote,
 )
import App.Next qualified as Advice
import App.Recorded qualified as Recorded
import App.Resume (keptOf)
import App.Shell.Here (stateSession)
import Control.Applicative ((<|>))
import Control.Monad qualified as Monad
import Data.Bifunctor qualified as Bifunctor
import Data.Either (partitionEithers)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Effectful (Eff, (:>))
import Engine.Graph.Graph (OpenGraph (..))
import Engine.Graph.Stored.AgentRole (AgentRole (..), roleText)
import Engine.Graph.Stored.StateName (StateName)
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Child (Child (..))
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Facts.Gaps.Api qualified as Gap
import Facts.Questions.Api (
    Above (ParentRun),
    Asker (..),
    Asking (..),
    Decider (..),
    Down (..),
    Pending (asking),
    Question (..),
    QuestionEvent (..),
    Sent (..),
 )
import Facts.Questions.Api qualified as Ask
import Facts.Workgraph.Api (SliceMove (..), WorkgraphEvent (..), sliceMoveText)
import Facts.Workgraph.Api qualified as Slice
import Numeric.Natural (Natural)
import Processes.Handbacks.Api (
    Handback (..),
    Typed (..),
    parseHandback,
    typeHandback,
    unloggedGaps,
 )
import Processes.Handbacks.Api qualified as Handback
import Processes.Steps.Api qualified as Steps
import Run.Event (Envelope (..), Event (..), Source (..), eventType)
import Run.Fold (Append (..))
import Run.Fold qualified as Fold
import Run.State (RunState (..), askedAt)
import Run.State qualified as State
import Run.Strictness (Hatch, Strictness (..), strictness)
import Run.Table (Steps)
import Shared.Console (Failure (..))
import Shared.Effects.Clock (Clock)
import Shared.Effects.Clock qualified as Clock
import Shared.Effects.Environment (Environment)
import Shared.Effects.Git (Git)
import Shared.Effects.Git qualified as Git
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Id (
    AgentId (..),
    RunId,
    SessionId (..),
    SliceId,
    runIdText,
 )
import Shared.Stored.QId (QId (..), qidText)
import Shared.Stored.Reply qualified as Ask (Reply (..))
import Shared.Stored.StepArtifact (Sha, shellWord)
import Shared.Stored.Text (oneLineText)

-- | A run as a hook or a command found it under its lock, and the stamp of the lines it logs there.
data LockedRun = LockedRun Stamp Loaded

-- | A refusal of the run's own as a hook tells it.
refusedText :: Text -> Loaded -> State.Refusal -> Text
refusedText sub run = failureText sub . explainIn run.g run.state

-- | The event for the run's log, or why the run refuses it.
loggedOnRun :: Stamp -> Loaded -> Event -> ([Envelope], Either Failure ())
loggedOnRun = loggedAs Cli

-- | 'loggedOnRun', from this source.
loggedAs ::
    Source -> Stamp -> Loaded -> Event -> ([Envelope], Either Failure ())
loggedAs source stamp run event = Monad.void <$> loggedAll stamp run [(source, event)]

-- | These events for the run's log, each as written with the run they leave, or why the run refuses them.
loggedAll ::
    Stamp ->
    Loaded ->
    [(Source, Event)] ->
    ([Envelope], Either Failure ([Written], Loaded))
loggedAll stamp run = loggedOr (explainIn run.g run.state) stamp run

-- | 'loggedAll', a refusal told by this.
loggedOr ::
    (State.Refusal -> Failure) ->
    Stamp ->
    Loaded ->
    [(Source, Event)] ->
    ([Envelope], Either Failure ([Written], Loaded))
loggedOr inWords stamp run events = case commit stamp run events of
    Left refusal -> ([], Left (inWords refusal))
    Right (written, after) -> (map (.envelope) written, Right (written, after))

-- | What a command appends, and what it prints from the state reached and the lines written.
data Plan = Plan {events :: [Event], say :: RunState -> [Written] -> Output}

-- | What a command prints, the hand-back it delivers, and the answer it writes down, if any.
data Output = Output {text :: Text, handback :: Maybe Text, down :: Maybe Down}

instance Semigroup Output where
    Output a first firstDown <> Output b second secondDown = Output (a <> b) (first <|> second) (firstDown <|> secondDown)

instance Monoid Output where
    mempty = Output "" Nothing Nothing

-- | Text that delivers no hand-back.
printed :: Text -> Output
printed text = Output text Nothing Nothing

-- | The line naming the question a command asked.
askedLine :: Question -> Output
askedLine question = printed ("asked " <> qidText question.qid <> "\n")

{- | The answer to the question, written down to the child that asked it, if
one did: the asker read before the answer closed it, the answer after.
-}
writtenDown :: RunState -> RunState -> QId -> Output
writtenDown before after qid = Output "" Nothing (downOf before after qid)

-- | A line per event written, then the command to run next, delivering no hand-back.
recorded :: [Written] -> Output
recorded written = printed (recordedLines written <> nextLine)

-- | What every write that prints no advice of its own says to run next.
nextLine :: Text
nextLine = "next: state next\n"

-- | A slice's move that holds already, recorded by the hook and the lead both: it logs nothing.
sliceAlready :: SliceId -> SliceMove -> Plan
sliceAlready slice move = heldAlready (Slice.sliceText slice <> " " <> sliceMoveText move)

-- | A move, spelled so, that holds already: nothing is logged, and the lead runs @state next@.
heldAlready :: Text -> Plan
heldAlready move =
    Plan [] (\_ _ -> printed (move <> " already: nothing written\n" <> nextLine))

{- | A worker's hand-back as the run records it, or why it records nothing
('Processes.Handbacks.View.Refusal.handbackFailure' tells it). One with no kind on its question, or a
worker's BLOCKED or FAILED, is the run's to triage.
-}
handbackPlan ::
    Steps ->
    -- | The commit the hand-back is recorded at.
    Maybe Sha ->
    OpenGraph ->
    RunState ->
    -- | The id of the question it may ask.
    QId ->
    AgentRole ->
    Maybe AgentId ->
    Maybe RunId ->
    Maybe SliceId ->
    Text ->
    Either Handback.Refusal Plan
handbackPlan steps head' g state next role agent child slice message = do
    parsed <- parseHandback message
    let from = parsed.run <|> child
        -- A tasked child's AWAIT of its own handover, which already told this run its agent is gone.
        goneAlready = do
            Handback.AwaitHandover _ <- parsed.token
            find (Handback.childGone state) from
    case goneAlready of
        Just gone -> Right (heldAlready ("child " <> runIdText gone <> "'s agent gone"))
        Nothing -> do
            typed <-
                typeHandback
                    steps
                    g
                    state
                    head'
                    next
                    role
                    agent
                    slice
                    message
                    parsed {Handback.run = from}
            Right
                ( fromMaybe
                    (typedPlan (maybe (roleText role) runIdText from) parsed.gaps typed)
                    (typedAlready state from typed)
                )

{- | The plan of a typed hand-back: its events, then each line of it left to
triage, as asked by @from@ or as the run lists it ('Advice.listsHandbacks'),
and each gap it could not log.
-}
typedPlan :: Text -> [Gap.GapLine] -> Handback.Typed -> Plan
typedPlan from gaps typed =
    Plan
        typed.events
        ( \after new ->
            printed
                ( recordedLines new
                    <> foldMap (triage after new) typed.untriaged
                    <> unloggedGaps gaps
                )
        )
  where
    triage after new line
        | Advice.listsHandbacks after.start.flow =
            Text.unlines
                [ Advice.waitingLine waiting
                | waiting <- after.untriaged
                , waiting.seq `elem` map (.envelope.seq) new
                ]
        | otherwise =
            "triage: "
                <> oneLineText line
                <> "\nfix: state ask --kind <kind> --from "
                <> from
                <> " <question>\n"

-- | The plan of a typed hand-back the run holds already, if it does.
typedAlready :: RunState -> Maybe RunId -> Handback.Typed -> Maybe Plan
typedAlready state child typed = sliceHeld <|> childHeld
  where
    -- The hook and the lead both record one hand-back: the second finds its slice's end held.
    sliceHeld =
        listToMaybe
            [ sliceAlready slice move
            | OfWorkgraph (SliceMoved slice move) <- typed.events
            , Slice.sliceHolds (State.fuelOf state) slice move state.slices
            ]
    -- The child's own hand-back or stop came first: the lead's fallback finds it held.
    childHeld = do
        Monad.guard (null typed.events)
        over <- find (Handback.childOver state) child
        Just (heldAlready ("child " <> runIdText over <> " handed back"))

{- | What a hook tells of the lines it wrote: a child's spawn or hand-back by
its line and its budget ('Advice.childBudget'), then what the rest say, each
line under @state: @.
-}
childrenTold ::
    OpenGraph ->
    (RunState -> [Written] -> Output) ->
    RunState ->
    [Written] ->
    Output
childrenTold g say state new = printed (foldMap childText children) <> underState (say state others)
  where
    (others, children) =
        partitionEithers
            [ maybe (Left w) (Right . (w,)) (Advice.childBudget g state w.envelope.event)
            | w <- new
            ]
    childText (w, budget) =
        Text.unlines
            ("recorded event " <> Recorded.movedText (writtenMove w) : map ("  " <>) budget)
    underState (Output text handback down) = Output (Text.unlines (map ("state: " <>) (Text.lines text))) handback down

-- | A line per run of like events written, each with where it left the run.
recordedLines :: [Written] -> Text
recordedLines = Recorded.recordedText . map writtenMove

writtenMove :: Written -> Recorded.Moved
writtenMove w = Recorded.Moved w.envelope.seq (eventType w.envelope.event) w.reached

-- | A line written, and where the run is just after it.
data Written = Written {envelope :: Envelope, reached :: StateName}

-- | The time, commit and session every line written now carries.
data Stamp = Stamp {ts :: UTCTime, head :: Maybe Sha, session :: Maybe SessionId}

{- | The run as replayed under the lock, its log's lines, and its count of
rows, those this command wrote included: a retired row is counted, never
replayed.
-}
data Loaded = Loaded
    { g :: OpenGraph
    , state :: RunState
    , logged :: NonEmpty Envelope
    , rows :: Natural
    }

-- | The events of 'keptLines', as a self-resume reads them ("Processes.Handover.Logic.Relay").
keptEvents :: Loaded -> [Event]
keptEvents = map (.event) . keptLines

-- | The run's log, voided lines left out.
keptLines :: Loaded -> [Envelope]
keptLines = keptOf . (.logged)

{- | The lines for these events, each written by its source, in order, and the
run they reach, or the first refusal. An id already logged appends nothing.
A pr-review verifier group an event would leave spent with a blocking
finding unverified is planted again just before it ('Fold.replantsBefore'),
by the kernel: derived only as the event is newly appended, so a line
already logged adds none.
-}
commit ::
    Stamp -> Loaded -> [(Source, Event)] -> Either State.Refusal ([Written], Loaded)
commit stamp = go []
  where
    go written run = \case
        [] -> Right (reverse written, run)
        (source, event) : rest -> do
            let envelope = stamped stamp source run.state.run (nextSeq run) event
            Fold.appendTo run.g run.state run.logged envelope >>= \case
                Appended next -> case replants run next of
                    [] ->
                        go
                            (Written envelope (askedAt next) : written)
                            run {state = next, logged = run.logged <> pure envelope, rows = run.rows + 1}
                            rest
                    -- Once these are logged the event re-plants none: each finding sits in two groups.
                    plants -> go written run (map (Cli,) plants <> ((source, event) : rest))
                AlreadyLogged -> go written run rest
    replants run =
        Fold.replantsBefore stamp.ts (NonEmpty.head run.logged).ts run.state.verifiers

-- | The plan written by these sources, or its refusal logged so the next read warns of it.
record ::
    Stamp ->
    Loaded ->
    [Source] ->
    Either Unplanned Plan ->
    ([Envelope], Either Failure Output)
record stamp run sources = \case
    Left (Told failure) -> ([], Left failure)
    Left (Refusing refusal) -> refuse refusal
    Right plan -> case commit stamp run (zip sources plan.events) of
        Right (new, after) -> (map (.envelope) new, Right (plan.say after.state new))
        Left refusal -> refuse (StepRefused (Steps.ByFold refusal))
  where
    refuse refusal =
        (
            [ stamped
                stamp
                Cli
                run.state.run
                (nextSeq run)
                (OfEngine (Refused (refusedNote g strict fuel at refusal)))
            ]
        , Left (explainedIn run refusal)
        )
    g = run.g
    strict = strictness run.state.start
    fuel = State.fuelOf run.state
    at = run.state.at

-- | The hatch a command is ('hatchOf'), in a strict run alone: every other run keeps its hatches.
strictHatch :: Start -> Command -> Maybe Hatch
strictHatch start command = case strictness start of
    Strict -> hatchOf command
    Lenient -> Nothing

-- | Why the fold refused, told from where the run is and at its Fuel.
explainIn :: OpenGraph -> RunState -> State.Refusal -> Failure
explainIn g state = explain g (strictness state.start) (State.fuelOf state) state.at

-- | A command's refusal, told from where the run is and at its Fuel.
explainedIn :: Loaded -> CommandRefusal -> Failure
explainedIn run =
    explainRefusal
        run.g
        (strictness run.state.start)
        (State.fuelOf run.state)
        run.state.at

{- | Why a command plans no events: a failure it only tells, or a refusal it
also logs as @refused@.
-}
data Unplanned = Told Failure | Refusing CommandRefusal

-- | A failure that logs nothing.
unlogged :: Either Failure a -> Either Unplanned a
unlogged = Bifunctor.first Told

-- | Rows are numbered from 1 in the order written, @started@ first.
nextSeq :: Loaded -> Natural
nextSeq run = run.rows + 1

{- | The qid of a question the next line asks: that line's id, as CloudEvents'
@id@ names its event. A plan puts its question's line first, or counts on
from this. No line of a plan is skipped alone: a plan already logged drops
whole, so its seqs hold.
-}
nextAsk :: Loaded -> QId
nextAsk run = QId run.state.run (nextSeq run)

stamped :: Stamp -> Source -> RunId -> Natural -> Event -> Envelope
stamped stamp source run n event =
    Envelope
        { source
        , seq = n
        , ts = stamp.ts
        , run
        , head = stamp.head
        , session = stamp.session
        , event
        }

{- | A run whose worktrees go: its own, if it goes and the run has one,
and the relay worktree its launch dir names, if one stands there.
-}
data Over = Over {run :: RunId, own :: Bool, relay :: Maybe AbsPath}

-- | The event that writes it in the child's log, and the command that writes it there by hand.
sentEvent :: Down -> (Event, Text)
sentEvent down = case down.sent of
    Replied reply decider ->
        ( OfQuestion (Answered down.qid reply (ParentRun down.above) decider)
        , "state answer "
            <> qidText down.qid
            <> otherFlag reply
            <> shellWord (Ask.replyWords reply)
            <> " --by "
            <> runIdText down.above
        )
    ParkedFor why ->
        ( OfQuestion (QuestionParked down.qid why)
        , "state answer " <> qidText down.qid <> " --park " <> shellWord (oneLineText why)
        )
  where
    otherFlag = \case
        Ask.Chose _ -> " "
        Ask.Other _ -> " --other "

{- | The answer the run holds to the question, or why it parked it, for the
child that asked it: a fan-out's live child that asked it, in any of its
hand-backs, wherever the run's step is, else the direct child it came up
from. A fan-out's child that stopped, its stop asked here, is neither.
-}
downOf :: RunState -> RunState -> QId -> Maybe Down
downOf before after qid = do
    asker <-
        listToMaybe
            [(.child.run) found | fan <- fans, Just found <- [Work.askerOf fan qid]]
            <|> listToMaybe
                [ run
                | open <- maybeToList (State.pendingAt before qid)
                , ChildRun run <- [open.asking.from]
                , run `notElem` [childRun.child.run | fan <- fans, childRun <- fan.children]
                ]
    sent <-
        listToMaybe
            [ Replied reply decider
            | (answered, _, reply) <- State.given after
            , answered == qid
            ]
            <|> (ParkedFor <$> State.parkedFor after qid)
    Just (Down after.run asker qid sent)
  where
    fans = Map.elems before.fans
    -- The run's own ruling holds no answer: its agent gave it in its session.
    decider =
        maybe InAgentSession (.decider) (find ((== qid) . (.about.qid)) after.answers)

now :: (Clock :> es, Environment :> es, Git :> es) => Eff es Stamp
now =
    Stamp
        <$> Clock.now
        <*> Git.headSha
        <*> stateSession
