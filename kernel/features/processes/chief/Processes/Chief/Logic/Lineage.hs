{- | A run with the child runs it holds, read from their logs alone: the PRs
they hold, and who is at work for them. Whoever lists, merges or ends a
user's root run asks here, so all of them read one answer.

Nothing here reads the clock or GitHub: a reader that compares two answers
sees a change only when a log changed.
-}
module Processes.Chief.Logic.Lineage (
    Lineage (..),
    Member (..),
    PrClaim (..),
    leadCounts,
    HeldPr (..),
    heldPrs,
    heldAcross,
    PrKey,
    prKey,
    lastMove,
    lastMoved,
    movedSince,
    heldSince,
    Past (..),
    history,
    isActive,
    leadBegan,
    sinceBound,
    acts,
    AtWork (..),
    atWork,
    atWorkOn,
    unreadOn,
    endedSessions,
    endedFor,
    endClosedIn,
    everyRun,
    leaderOf,
    leadersOf,
    runsGoingOn,
    keptLines,
    unread,
) where

import Data.Foldable (find, toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Semigroup (sconcat)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Time (UTCTime)
import Engine.Graph.Graph (OpenGraph)
import Engine.Plan.Work (ChildRun (..))
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Child (Child (..), Stop (..), StopCause (..))
import Engine.Run.Stored.Event (EngineEvent (..), Session (..), Start (..))
import Engine.Run.Stored.Principal (ChildTask (..), principalShape)
import Engine.Run.Stored.Span (AgentGone (..))
import Facts.Feedback.Api (FeedbackEvent (..))
import Facts.Gaps.Api (GapEvent (..))
import Facts.Notes.Api (Fact (..), NoteEvent (..), Origin (..))
import Facts.Planning.Api (PlanningEvent (..))
import Facts.Questions.Api (Decider (..), QuestionEvent (..))
import Facts.Requirements.Api (RequirementEvent (..))
import Facts.Review.Api (ReviewEvent (..))
import Facts.Roadmap.Api (Writer (..), loggedBy, roadmapEventType)
import Facts.Workgraph.Api (
    Epic,
    TaskState (..),
    TaskWork,
    WorkgraphEvent (..),
    epicPr,
    fixer,
 )
import Facts.Workgraph.Api qualified as Epic (Epic (..))
import Facts.Workgraph.Api qualified as Task
import Numeric.Natural (Natural)
import Processes.Chief.Data.Stored.Event (ChiefEvent (..))
import Processes.Hooks.Data.Stored.Observation (
    Observation (SessionEnded),
    SessionEndReason (..),
 )
import Run.Claim (Claim (..), latestClaim)
import Run.Claim qualified as Claim (claims)
import Run.Event (
    Envelope (..),
    Event (..),
    Source (Cli),
    artifactsOf,
    isObservation,
 )
import Run.Fold (ChildId (..), Open (..))
import Run.Fold qualified as Fold
import Run.Lifecycle (Effect (..), Standing (..), effectOf)
import Run.Role (graphOf)
import Run.State (RunState (..))
import Run.State qualified as State
import Run.Table (ciFixer)
import Run.Wake (sinceArmed)
import Shared.List (lastMaybe)
import Shared.Stored.Artifact (UrlKind (Pr), uriText)
import Shared.Stored.Artifact qualified as Artifact (Artifact (..))
import Shared.Stored.Id (RunId, SessionId, SpanId (..), TaskRef (..))
import Shared.Stored.StepArtifact (
    PrAddress (..),
    RepoKey,
    RunFlow (..),
    Shape (..),
    Task (..),
    Url (..),
    prAddress,
    repoKey,
    runFlowName,
 )
import Shared.Stored.Trigger (Trigger (..))
import Shared.Stored.Trigger qualified as Trigger (StartSource (Compact))

-- | A run as its log tells it, and the child runs it holds, oldest first.
data Lineage = Lineage
    { logged :: NonEmpty Envelope
    , state :: RunState
    , children :: [Member]
    }
    deriving stock (Show)

-- | A run read, or one whose log this kernel cannot read: it may hold anything.
data Member = Read Lineage | Unread RunId
    deriving stock (Show)

-- | The run and the runs below it that were read, at any depth.
everyRun :: Lineage -> [Lineage]
everyRun lineage = lineage : [run | Read child <- lineage.children, run <- everyRun child]

-- | The session that leads the run of this log, or the one that started it when none bound it.
leaderOf :: NonEmpty Envelope -> Maybe SessionId
leaderOf logged = case latestClaim logged of
    Just bound -> Just bound.session
    Nothing -> (NonEmpty.head logged).session

-- | Every session that led the run: the one that started it and each that bound it.
leadersOf :: Lineage -> Set SessionId
leadersOf lineage =
    Set.fromList $
        toList (NonEmpty.head lineage.logged).session
            <> map (.session) (Claim.claims lineage.logged)

{- | A run goes on when it is unfinished, unless a run above it is over and the
same session led both.

A run may be given twice, in the tree of the run above it and as a tree of its
own: what the one says of it holds for both. The session is the one that leads
the run now, and any that ever led the one above it.
-}
runsGoingOn :: [Lineage] -> [Lineage]
runsGoingOn roots =
    [ run
    | run <- runs
    , not (State.over run.state)
    , run.state.run `Set.notMember` leftBehind
    ]
  where
    runs = foldMap everyRun roots
    leftBehind =
        Set.fromList
            [ run.state.run
            | above <- runs
            , State.over above.state
            , run <- drop 1 (everyRun above)
            , any (`Set.member` leadersOf above) (leaderOf run.logged)
            ]

-- | The run's lines a replay keeps: neither a void nor the line it names.
keptLines :: Lineage -> [Envelope]
keptLines = fst . Fold.unvoided . toList . (.logged)

-- | The runs below this one that this kernel cannot read, at any depth.
unread :: Lineage -> [RunId]
unread lineage = foldMap below lineage.children
  where
    below = \case
        Read child -> unread child
        Unread run -> [run]

{- | Where a PR stands as the log claims, never as GitHub says: a merge by
hand is in no log.
-}
data PrClaim
    = PrWorking
    | -- | Handed over, for its review or merge. Its run may still go on with other things.
      PrReady
    | -- | Its task was parked or dropped: nobody is to merge it.
      PrSetAside
    | PrMerged
    deriving stock (Bounded, Enum, Eq, Show)

{- | The stronger source is on the left and wins, but for a merge: no later
round undoes it, so it absorbs from either side.
-}
instance Semigroup PrClaim where
    PrMerged <> _ = PrMerged
    _ <> PrMerged = PrMerged
    claim <> _ = claim

-- | Whether the lead's own work still counts as work on the PR: once handed over, the lead may go on with other things.
leadCounts :: PrClaim -> Bool
leadCounts = \case
    PrWorking -> True
    PrReady -> False
    PrSetAside -> True
    PrMerged -> True

{- | A PR, and the run that holds it: the child run with the firmest 'Grip' on
it, the newest of equals, else the run above that only tracks it. So a 10x's
PR points at its own engineer, not at the 10x, which is at work for the
siblings too.
-}
data HeldPr = HeldPr {url :: Url, claim :: PrClaim, holder :: RunId}
    deriving stock (Eq, Show)

{- | The PRs the run and its child runs hold, one per PR whatever the case of
its URL. The firmest 'Grip' wins. Of equals, a run's own facts outweigh its
children's, and a newer child's an older one's.

Read 'unread' too: a child run this kernel cannot read may hold more PRs, and
no answer here says so.

A review run holds none: it only reads its PR. Known gap: an open epic's
draft PR is missing unless the run registered it, as no event names it before
the epic is ready.
-}
heldPrs :: Lineage -> [HeldPr]
heldPrs = map (.pr) . Map.elems . held

{- | The 'heldPrs' of these roots, in any order, one per PR: with the root
whose 'Grip' on it is the firmest. Of equals, the root that moved last
('lastMoved'), then the greater run id.

The claim need not be that root's. A merge any root logged wins. Else, of the
roots that hold the PR as firmly, the first by 'Bearing' says, then the one that
moved last. So a round hides a ready PR until it hands it over or its run is
over, an abandoned one too: a hidden PR costs a look, one merged mid-round costs
the round.
-}
heldAcross :: [Lineage] -> [(Lineage, HeldPr)]
heldAcross roots =
    map settled . Map.elems . Map.unionsWith (<>) $
        [NonEmpty.singleton . (root,) <$> held root | root <- lastFirst]
  where
    lastFirst = sortOn (\root -> Down (lastMoved root.logged, root.state.run)) roots
    settled holders = (owner, firmest.pr {claim = sconcat claims})
      where
        (owner, firmest) = NonEmpty.head . NonEmpty.sortWith (Down . (.grip) . snd) $ holders
        claims = (.pr.claim) . snd <$> NonEmpty.sortWith weight holders
    weight (root, Gripped grip pr) = (Down grip, bearing root.state pr.claim)

-- | How a root's claim weighs among those of roots that hold the PR as firmly, the strongest first.
data Bearing
    = -- | The root goes on and works on the PR.
      AtIt
    | -- | It said where the PR stands.
      Said
    | -- | It worked on the PR and is over: any other of them knows better.
      LeftIt
    deriving stock (Eq, Ord)

bearing :: RunState -> PrClaim -> Bearing
bearing state = \case
    PrWorking
        | State.over state -> LeftIt
        | otherwise -> AtIt
    PrReady -> Said
    PrSetAside -> Said
    PrMerged -> Said

{- | When the run last worked or stopped, which is when a run over got over:
later lines, as a gap sweep's, change nothing of that.
-}
lastMoved :: NonEmpty Envelope -> UTCTime
lastMoved = (.ts) . lastMove

-- | The line of 'lastMoved'.
lastMove :: NonEmpty Envelope -> Envelope
lastMove logged =
    fromMaybe (NonEmpty.head logged)
        . find (moves . effectOf . (.event))
        . NonEmpty.reverse
        $ logged
  where
    moves = \case
        Works -> True
        Stops _ -> True
        Logs -> False
        Reopens -> False

{- | The seq of the line since which this holds of the run as its log told it, or
held last: 0 when it never did. What an item's cause is keyed by: one that ended
and began again has another line, whatever ended it. Each prefix of the log is
folded as the kernel folds any, so a void, a reopen or a retired instruction
needs no word here. Two causes that hold now both do since the later of their lines.
-}
heldSince :: (Past -> Bool) -> Lineage -> Natural
heldSince holds =
    maybe 0 ((.seq) . NonEmpty.last . (.logged))
        . lastMaybe
        . takeWhile holds
        . dropWhile (not . holds)
        . history

-- | A run as its log told it once. The runs below it are not in it: only how they are now is known.
data Past = Past {logged :: NonEmpty Envelope, state :: RunState}

{- | The run after each line of its log that is no observation, which changes
nothing of it, the newest first. It ends early at a prefix this kernel does not
replay.

A fold gives the run after each line it keeps, so one fold serves every prefix
back to the newest void, and only a void costs another.
-}
history :: Lineage -> [Past]
history lineage = refolded (NonEmpty.reverse lineage.logged)
  where
    refolded newestFirst =
        case Fold.trace graph (NonEmpty.reverse newestFirst) of
            Left _ -> []
            Right kept -> back (reverse (toList kept)) newestFirst
    back kept newestFirst@(line :| older) =
        case dropWhile ((> line.seq) . (.seq) . fst) kept of
            [] -> []
            now@((_, state) : _) ->
                [ Past {logged = NonEmpty.reverse newestFirst, state}
                | not (isObservation line.event)
                ]
                    <> maybe [] (earlier line now) (nonEmpty older)
    earlier line now = case line.event of
        OfEngine (Voided _ _) -> refolded
        _ -> back now
    graph = flowGraph lineage.state.start.flow

flowGraph :: RunFlow -> OpenGraph
flowGraph = graphOf . runFlowName

-- | Whether the run is not over.
isActive :: RunState -> Bool
isActive = not . State.over

{- | The seq of the line by which the lead leads the run, which tells one from the
next: the newest start of a session that leads it, however it started, or its
handover. None for a run nobody bound. A compaction starts no other session.
-}
leadBegan :: Lineage -> Maybe Natural
leadBegan lineage =
    lastMaybe [line.seq | line <- sinceBound lineage.logged, begins line.event]
  where
    begins = \case
        HandedOver _ -> True
        OfEngine (SessionStarted session) -> session.trigger /= ByHarness Trigger.Compact
        _ -> False

-- | The log from the bind of the session that leads the run on: empty when none did.
sinceBound :: NonEmpty Envelope -> [Envelope]
sinceBound logged = case latestClaim logged of
    Just claim -> NonEmpty.dropWhile ((< claim.seq) . (.seq)) logged
    Nothing -> []

-- | A PR's address, whatever the case of its URL: every 'HeldPr' has one.
type PrKey = (RepoKey, Natural)

-- | How firmly a run names a PR, the weakest first.
data Grip
    = -- | A @pr@ artifact names it.
      Registered
    | -- | A child's READY names it, or a task since dropped had it.
      Reported
    | -- | The run made it, works on it, or has it in a live task or an epic.
      Claimed
    deriving stock (Eq, Ord)

data Gripped = Gripped {grip :: Grip, pr :: HeldPr}

held :: Lineage -> Map PrKey Gripped
held lineage = case lineage.state.start.flow of
    Reviews _ _ -> Map.empty
    Leads _ -> Map.unionWith tracks own (Map.unionsWith outweighs below)
  where
    own =
        Map.unionsWith
            outweighs
            [ Map.singleton key (Gripped grip (HeldPr url claim lineage.state.run))
            | (grip, prs) <-
                [ (Claimed, ownPrs lineage.state)
                , (Reported, reportedPrs lineage.state)
                , (Registered, registeredPrs lineage)
                ]
            , (url, claim) <- prs
            , Just key <- [prKey url]
            ]
    below =
        [ reclaimed (underTasks lineage.state child.state.run) <$> held child
        | Read child <- reverse lineage.children
        ]
    tracks above child =
        let firmest = above `outweighs` child
         in firmest {pr = firmest.pr {holder = child.pr.holder}}

{- | The firmer one's PR and holder, the left one's of equals, its claim joined
with the other's.
-}
outweighs :: Gripped -> Gripped -> Gripped
outweighs left right
    | right.grip > left.grip = right `over` left
    | otherwise = left `over` right
  where
    over strong weak = reclaimed (<> weak.pr.claim) strong

reclaimed :: (PrClaim -> PrClaim) -> Gripped -> Gripped
reclaimed change held' = held' {pr = held'.pr {claim = change held'.pr.claim}}

prKey :: Url -> Maybe PrKey
prKey url = (\pr -> (repoKey pr.repo, pr.number)) <$> prAddress url

-- | What the run's tasks make of a claim of this child run.
underTasks :: RunState -> RunId -> PrClaim -> PrClaim
underTasks state run claim =
    foldr
        ($)
        claim
        [ underTask plan sent.child
        | plan <- plansOf state
        , sent <- plan.children
        , sent.child.run == run
        ]

{- | What the task a child was sent for makes of its claim: a parked one sets
its ready PR aside, whichever PR the park names, and a dropped one any PR but
a merged one.
-}
underTask :: TaskWork -> Child -> PrClaim -> PrClaim
underTask plan child claim = case child.task of
    Untasked -> claim
    Tasked ref
        | ref.task `Set.member` plan.dropped -> dropped claim
        | (taskClaim <$> Work.statusOf plan ref.task) == Just PrSetAside -> parked claim
        | otherwise -> claim

parked :: PrClaim -> PrClaim
parked = \case
    PrReady -> PrSetAside
    PrWorking -> PrWorking
    PrSetAside -> PrSetAside
    PrMerged -> PrMerged

dropped :: PrClaim -> PrClaim
dropped claim = PrSetAside <> claim

-- | What the run itself recorded of its PRs, the strongest first.
ownPrs :: RunState -> [(Url, PrClaim)]
ownPrs state =
    [(url, handedOver) | url <- roundPr <> toList (State.recordedPrUrl state)]
        <> [ (url, taskClaim status)
           | plan <- plansOf state
           , task <- Work.nodesOf Task.kind plan
           , Just status <- [Work.statusOf plan task.id]
           , Just url <- [Task.statePr status]
           ]
        <> [ (url, claim)
           | epic <- Map.elems state.epics
           , Just url <- [epicPr epic]
           , Just claim <- [epicClaim epic]
           ]
  where
    handedOver = maybe PrWorking (const PrReady) state.published
    roundPr = case principalShape state.start.principal of
        OwnPr -> []
        RoundOn url -> [url]

taskClaim :: TaskState -> PrClaim
taskClaim = \case
    InCi _ -> PrWorking
    Round _ -> PrWorking
    InReview _ -> PrReady
    Kept _ -> PrReady
    Delivered _ -> PrReady
    Parked _ _ -> PrSetAside
    Merged _ -> PrMerged

epicClaim :: Epic -> Maybe PrClaim
epicClaim = \case
    Epic.Open _ -> Nothing
    Epic.Ready _ -> Just PrReady
    Epic.MergedInto _ -> Just PrMerged

{- | The PRs its children's READYs name, newest child first, then those its
dropped tasks had.
-}
reportedPrs :: RunState -> [(Url, PrClaim)]
reportedPrs state =
    [ (url, underTask plan sent.child PrReady)
    | plan <- plansOf state
    , sent <- reverse plan.children
    , url <- Task.finishedPrs plan {Work.children = [sent]}
    ]
        <> [ (url, dropped (taskClaim status))
           | plan <- plansOf state
           , task <- toList plan.dropped
           , Just status <- [Work.statusOf plan task]
           , Just url <- [Task.statePr status]
           ]

{- | The PRs the run's artifacts name, less the voided ones. A run registers a PR
to hand it over, so each is ready, but a stopped run's: it gave its work up.
-}
registeredPrs :: Lineage -> [(Url, PrClaim)]
registeredPrs lineage =
    [ (Url (uriText uri), claim)
    | (_, Artifact.Url Pr uri) <- artifactsOf (keptLines lineage)
    ]
  where
    claim = case State.standingOf lineage.state of
        RunFinished -> PrReady
        RunActive -> PrReady
        RunStopped _ -> PrWorking

-- | The plans of the run's fan-outs, each fan-out's newest first: the replaced ones count too.
plansOf :: RunState -> [TaskWork]
plansOf state =
    [ plan
    | fan <- Map.elems state.fans
    , plan <- fan : map Work.asWork (reverse fan.replaced)
    ]

-- | One at work for a root run.
data AtWork
    = -- | The root's lead, in its turn.
      Turn
    | -- | A span or child run open in this run's 'Fold.ledger'.
      OpenChild RunId Open
    deriving stock (Eq, Show)

{- | Who works for this root run, in it or in any child run still running.
Everyone counts, untasked children and fixers too: 'Processes.Hooks.Logic.Session.atWork'
and 'Processes.Handover.Data.Derived.Drain.AtWork' hold only the workers a handover drains.

The log can be wrong either way, so ask the session too. About 1 in 8 turns
logs nothing: with nobody here, is it idle? One killed with no end logged
still counts: is it alive?

A session's end takes its agents with it. Only the root has a turn: a child
run's lead is a subagent, which its parent's 'OpenChild' holds.
-}
atWork :: Lineage -> [AtWork]
atWork root
    | any ended (latestClaim root.logged) = []
    | not (State.over root.state) && any inTurn (leadLines root.logged) =
        Turn : openIn root
    | otherwise = openIn root
  where
    ended claim = claim.session `Set.member` endedSessions [root.logged]

{- | Who of the root's 'atWork' works on this PR: the run that holds it while its
parent has it open, and any fixer of a run from the root down to it or below it,
as no log says which PR one is sent for. The holder's turn and its other agents
count until it hands the PR over ('leadCounts'). So a sibling task's engineer
never holds a PR up.
-}
atWorkOn :: (Lineage, HeldPr) -> [AtWork]
atWorkOn (root, pr) = filter onIt (atWork root)
  where
    onIt = \case
        Turn -> leadCounts pr.claim && pr.holder == root.state.run
        OpenChild parent open ->
            open.child == RunChild pr.holder
                || (leadCounts pr.claim && parent `elem` fromHolder)
                || ( open.family `elem` [fixer, ciFixer]
                        && parent `elem` (downToHolder <> fromHolder)
                   )
    fromHolder = map (.state.run) . foldMap everyRun $ holderOf root pr
    downToHolder =
        [ run.state.run
        | run <- everyRun root
        , pr.holder `elem` map (.state.run) (everyRun run)
        ]

-- | The runs below the PR's holder that this kernel cannot read: any may be at work on it.
unreadOn :: (Lineage, HeldPr) -> [RunId]
unreadOn (root, pr) =
    foldMap unread (holderOf root pr)

-- | The PR's holder, itself or one below this root.
holderOf :: Lineage -> HeldPr -> Maybe Lineage
holderOf root pr = find ((== pr.holder) . (.state.run)) (everyRun root)

{- | The sessions whose newest line over these logs is their end: a line after
it, in any of them, is a session resumed. Of two logs' newest at one time, an
end wins.
-}
endedSessions :: [NonEmpty Envelope] -> Set SessionId
endedSessions = Map.keysSet . Map.filter snd . Map.unionsWith max . map newest
  where
    newest logged =
        Map.fromList
            [ (session, (line.ts, (session, line.seq) `elem` sessionEnds logged))
            | line <- toList logged
            , Just session <- [line.session]
            ]

{- | Whether the session ended, for this one of the roots: a session's one end
may be in the log of another run it led. But the end chief logs as it closes a
dead run is that run's alone, so it never hides another run of the session.
Partly applied to the roots, it reads their logs once.
-}
endedFor :: [Lineage] -> Lineage -> SessionId -> Bool
endedFor roots = \root session ->
    session `Set.member` ended || endClosedIn root.logged session
  where
    ended =
        endedSessions
            . mapMaybe (nonEmpty . NonEmpty.filter (not . isClosing) . (.logged))
            . foldMap everyRun
            $ roots

-- | Whether this session's last line in the log is the end chief gave it, closing the run.
endClosedIn :: NonEmpty Envelope -> SessionId -> Bool
endClosedIn logged session =
    any isClosing
        . find ((== Just session) . (.session))
        . NonEmpty.reverse
        $ logged

-- | The end of a session as chief closes its dead run.
isClosing :: Envelope -> Bool
isClosing line = case line.event of
    Observed (SessionEnded reason _) -> case reason of
        EndedByChiefsClose -> True
        EndedByClear -> False
        EndedByResume -> False
        EndedByLogout -> False
        EndedByExit -> False
        EndedOtherwise -> False
    _ -> False

-- | Each end of a session this log holds, and its seq.
sessionEnds :: NonEmpty Envelope -> [(SessionId, Natural)]
sessionEnds logged =
    [ (session, line.seq)
    | line <- toList logged
    , Observed (SessionEnded _ _) <- [line.event]
    , Just session <- [line.session]
    ]

-- | The run's lines that the session leading it wrote. Nothing when none leads it.
leadLines :: NonEmpty Envelope -> Maybe [Envelope]
leadLines logged = linesOf <$> latestClaim logged
  where
    linesOf claim = filter ((== Just claim.session) . (.session)) (toList logged)

{- | The session acted since its turn last ended, or never ended one. Only its
own lines count, as a relay's predecessor ends its turn after its successor
began.
-}
inTurn :: [Envelope] -> Bool
inTurn leads = all (any (acts . (.event))) (sinceArmed leads)

-- | Whether an event shows an agent in its turn, not only the harness.
acts :: Event -> Bool
acts event = case showsOf event of
    Observes -> False
    Elsewhere -> True
    Moves -> True

{- | Whether the run's own agent went on with its work after the line of this
seq. Over the raw log, as a voided act was still an act.

Known gap: an agent that only edits code logs nothing.
-}
movedSince :: Natural -> NonEmpty Envelope -> Bool
movedSince seq' = any (\line -> line.seq > seq' && goesOn line)

{- | Whether the line shows the run's own agent going on with its work. A hook's
line may tell of a worker sent before it, but for a spawn, which only the hook logs.
-}
goesOn :: Envelope -> Bool
goesOn line = case line.event of
    OfEngine (SpanStarted _) -> True
    event -> line.source == Cli && showsOf event == Moves

-- | What an event shows of the agent that leads its run.
data Shows
    = -- | Nothing: the harness saw something, or a watch printed.
      Observes
    | {- | An act, but none that takes the run's work on: a session or a run begun
      again, a run chief closed, a worker sent earlier that ended, words brought
      in from outside, a line another run may write, or what chief did about
      another agent.
      -}
      Elsewhere
    | -- | The agent went on with the run's work.
      Moves
    deriving stock (Eq)

-- | One row per event, no @_@: a new event gets its row before it builds.
showsOf :: Event -> Shows
showsOf = \case
    Observed _ -> Observes
    OfEngine (SessionStarted session) -> case session.trigger of
        ByInit _ -> Elsewhere
        ByHarness _ -> Observes
    OfEngine (Refused _) -> Elsewhere
    OfFeedback (FedBack _ _) -> Moves
    SelfResumed _ -> Elsewhere
    HandedOut _ -> Elsewhere
    OfEngine (Titled _) -> Elsewhere
    Chief event -> case event of
        -- A watch prints while its chief is at rest.
        ItemsShown _ -> Observes
        Acted _ -> Elsewhere
    Roadmap event -> case loggedBy (roadmapEventType event) of
        AnyRun -> Moves
        ChiefsAgent -> Elsewhere
        -- The watch logs while its chief is at rest.
        ChiefsWatch -> Observes
    OfGap (Gapped _) -> Moves
    OfGap (GapMoved _ _) -> Elsewhere
    OfGap (GapSourced _ _) -> Elsewhere
    OfGap (GapSame _ _) -> Elsewhere
    OfQuestion (UserNeededDone _ _) -> Elsewhere
    OfEngine (Voided _ _) -> Elsewhere
    OfQuestion (Answered _ _ _ decider) -> case decider of
        InAgentSession -> Moves
        UserSaid _ -> Elsewhere
        ByProof _ -> Elsewhere
    OfNote Noted {} -> Moves
    OfNote ArtifactLogged {} -> Moves
    OfNote (Retiered _ _) -> Moves
    OfEngine Restarted -> Elsewhere
    OfEngine (SpanStarted _) -> Moves
    OfEngine SpanEnded {} -> Elsewhere
    OfEngine SpanBound {} -> Elsewhere
    OfEngine (AgentEnded _) -> Elsewhere
    OfEngine (Stopped stop) -> case stop.reason of
        ClosedByChief -> Elsewhere
        Gave _ -> Moves
    OfEngine (Reopened _) -> Elsewhere
    OfEngine (Started _) -> Elsewhere
    OfEngine (Extended _) -> Moves
    Took _ _ -> Moves
    OfEngine (Overridden _ _) -> Moves
    OfQuestion (Asked _ _) -> Moves
    OfQuestion (RetaggedSecurity _) -> Moves
    OfQuestion (RuledOn _ _) -> Moves
    OfQuestion (Forwarded _ _) -> Moves
    OfQuestion (QuestionParked _ _) -> Moves
    OfWorkgraph (Spawning _) -> Moves
    OfWorkgraph (Spawned _) -> Moves
    OfWorkgraph (Resumed _ _) -> Moves
    OfWorkgraph (Gone _ _) -> Moves
    OfWorkgraph HandedBack {} -> Moves
    OfWorkgraph (TaskMoved _ _) -> Moves
    OfWorkgraph (Held _ _) -> Moves
    OfWorkgraph (ActedOn _ _) -> Moves
    OfWorkgraph (TaskAdded _ _) -> Moves
    OfWorkgraph (TaskChanged _ _) -> Moves
    OfWorkgraph (TaskDropped _) -> Moves
    OfEngine (WorkerHandedBack _ _) -> Moves
    OfEngine (WorktreeMoved _ _) -> Elsewhere
    HandedOver _ -> Moves
    OfWorkgraph (EpicMoved _ _) -> Moves
    OfWorkgraph (TaskHead _ _) -> Moves
    OfWorkgraph TaskBaseChanged {} -> Moves
    OfNote (Instructed _ _) -> Elsewhere
    OfEngine (Launched _) -> Moves
    OfQuestion (UserNeeded _) -> Moves
    OfNote StopgapSet {} -> Moves
    OfNote (StopgapUnset _ _) -> Moves
    OfNote (UserMessage _) -> Elsewhere
    OfNote (FactLogged fact) -> case fact.origin of
        ByLead -> Moves
        FromReport _ _ -> Elsewhere
    OfPlanning (PlanChanged _) -> Moves
    OfWorkgraph (SliceAdded _) -> Moves
    OfWorkgraph (SliceChanged _) -> Moves
    OfWorkgraph (SliceDropped _) -> Moves
    OfWorkgraph (SliceMoved _ _) -> Moves
    OfRequirement (RequirementAdded _ _) -> Moves
    OfRequirement (RequirementChanged _ _) -> Moves
    OfRequirement (RequirementDropped _) -> Moves
    OfReview (ReviewerPlanted _) -> Moves
    OfReview (ReviewerDropped _) -> Moves
    OfReview (ReviewerMoved _ _) -> Moves
    OfReview (ReviewGathered _ _) -> Moves
    OfReview (CausesListed _) -> Moves
    OfReview (CauseOwned _ _) -> Moves
    OfReview (ShardPlanned _) -> Moves
    OfReview (ShardDropped _) -> Moves
    OfReview (FileDeferred _ _) -> Moves
    OfReview FileReviewed {} -> Moves
    OfReview FindingRaised {} -> Moves
    OfReview (FindingTriaged _ _) -> Moves
    OfReview (FindingVerified _ _) -> Moves
    OfReview (VerifierPlanted _ _) -> Moves
    OfReview (VerifiersPastCap _) -> Moves
    OfReview (ConcernDropped _ _) -> Moves
    OfReview RequirementJudged {} -> Moves

{- | The run's open children, then theirs. Even an over run may still have a
worker, and so may a child whose own agent is gone ('isGone'): only that child
is left out.
-}
openIn :: Lineage -> [AtWork]
openIn lineage =
    map (OpenChild lineage.state.run) (filter ((`notElem` gone) . (.child)) open)
        <> [ below
           | Read child <- lineage.children
           , RunChild child.state.run `elem` map (.child) open
           , below <- openIn child
           ]
  where
    open =
        filter
            ((`notElem` lostSpans lineage.logged) . (.child))
            (Fold.ledger (flowGraph lineage.state.start.flow) lineage.state)
    gone =
        [ RunChild child.state.run
        | Read child <- lineage.children
        , isGone (keptLines lineage) (map (.child) open) child
        ]

{- | Whether the child's lead, whose kept lines and open children these are,
recorded its agent as gone, and nothing since shows one at work on it. It lets a
PR be merged, so any doubt says no:

- The child acted, or a session bound it. Its log and its lead's share no seq,
  only a clock, so 'ts' tells, and a tie counts as since.
- A command on the child was refused: its agent may be alive and get nothing
  else logged. Another run's command on a line of the child, such as a gap it
  moves, may be the one refused: that holds the PR too, the safe side. Not every
  act counts, as chief's own close of the child would hold the PR for good.
- Its lead sent an agent that is still open. One that resumes the child in the
  session that led it logs nothing there, and the span names no run, so any counts.

Known gap: a write that waited for the store may carry an older 'ts' than a line
logged before it, so an act made just before the gone and logged after it is missed.
-}
isGone :: [Envelope] -> [ChildId] -> Lineage -> Bool
isGone leadKept open child = case releaseOf child.state.run leadKept of
    Nothing -> False
    Just release ->
        not
            ( any ((>= release.ts) . (.ts)) (filter goesOn (toList child.logged) <> refusals)
                || any ((>= release.ts) . (.ts)) (latestClaim child.logged)
                || any (sentAfter release) open
            )
  where
    refusals =
        [ line
        | line <- toList child.logged
        , line.source == Cli
        , OfEngine (Refused _) <- [line.event]
        ]
    sentAfter release = \case
        SpanChild (SpanId sent) -> sent > release.seq
        RunChild _ -> False

{- | The line by which the lead released the child's agent, when it is the lead's
newest word on the child.
-}
releaseOf :: RunId -> [Envelope] -> Maybe Envelope
releaseOf child leadKept = do
    (newest, word) <-
        lastMaybe
            [ (line, word)
            | line <- leadKept
            , OfWorkgraph event <- [line.event]
            , Just (named, word) <- [wordOn event]
            , named == child
            ]
    case word of
        LetGo -> Just newest
        Expected -> Nothing

-- | What a lead's line says of the agent on a child run.
data LeadWord
    = -- | It is gone, and no other is on its way.
      LetGo
    | -- | It worked until this line, or it or a successor works after it.
      Expected

-- | The child run whose agent the event tells of, and what it says.
wordOn :: WorkgraphEvent -> Maybe (RunId, LeadWord)
wordOn = \case
    Gone child cause -> case cause of
        Released _ -> Just (child, LetGo)
        HandoverBy _ -> Just (child, Expected)
    Resumed child _ -> Just (child, Expected)
    HandedBack child _ _ -> Just (child, Expected)
    Spawning _ -> Nothing
    -- The child's first line in this log, so never the newest after a 'Gone'.
    Spawned _ -> Nothing
    TaskMoved _ _ -> Nothing
    Held _ _ -> Nothing
    ActedOn _ _ -> Nothing
    TaskAdded _ _ -> Nothing
    TaskChanged _ _ -> Nothing
    TaskDropped _ -> Nothing
    EpicMoved _ _ -> Nothing
    TaskHead _ _ -> Nothing
    TaskBaseChanged {} -> Nothing
    SliceAdded _ -> Nothing
    SliceChanged _ -> Nothing
    SliceDropped _ -> Nothing
    SliceMoved _ _ -> Nothing

{- | The spans whose agents went with their session: it ended after it started
them, though it may be resumed since, or it is not the one that leads the run
now, which bound it later. A @restarted@ line closes most, but none is logged
when only agents no drain waits on, as a fixer, were open.
-}
lostSpans :: NonEmpty Envelope -> [ChildId]
lostSpans logged =
    [ SpanChild (SpanId line.seq)
    | line <- toList logged
    , OfEngine (SpanStarted _) <- [line.event]
    , Just session <- [line.session]
    , any (endsAfter session line.seq) ends
        || any (takesOver session line.seq) (latestClaim logged)
    ]
  where
    ends = sessionEnds logged
    endsAfter session started (ended, end) = ended == session && end > started
    takesOver session started claim = claim.session /= session && claim.seq > started
