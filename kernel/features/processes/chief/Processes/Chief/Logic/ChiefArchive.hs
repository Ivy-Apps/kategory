{- | Whether chief may end an agent's session, and which worktrees it then
unlocks. Pure: the caller gathers the facts in this order.

@
target    the named run and its session, or why it is not to be ended
scopeOf   all the session leads: 'prsToAsk' and 'placesToCheck' say what to read
          ('treeOf' a run whose session is gone, for "Processes.Chief.Logic.DeadRuns")
gate      every reason to refuse, or a 'Pass', whose 'passJson' the wrapper reads
          (the wrapper ends the session)
unlocks, endLogged, outputLine
@

A fact the caller did not gather refuses, or keeps the lock: it never passes.
An open PR refuses too, unless chief itself still watches it: one that a run of
the user's, now over, handed over ('readyPrs').
-}
module Processes.Chief.Logic.ChiefArchive (
    -- * What to end
    Target,
    target,
    endedTarget,
    leadingSession,
    Scope,
    scopeOf,
    treeOf,
    sessionOf,
    closedRoots,

    -- * What to read
    prsToAsk,
    PrState (..),
    prStateQuery,
    parsePrState,
    Place (..),
    Check (..),
    placesToCheck,
    LocalWork (..),
    Checkout (..),

    -- * The gate
    gate,
    mayArchive,
    Refusal (..),
    Unsafe (..),
    Worded (..),
    worded,
    Fix (..),
    fixLines,
    Pass,
    passJson,

    -- * After the end
    endLogged,
    Lock (..),
    Use (..),
    sharers,
    Unlocks (..),
    unlocks,
    Kept (..),
    Ending (..),
    Ended (..),
    outputLine,
    keptLine,
) where

import Control.Monad (when)
import Data.Aeson (Value, object, withObject, (.:), (.=))
import Data.Aeson.Types (parseEither)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (partitionEithers)
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Semigroup (sconcat)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (roleText)
import Engine.Plan.Work (ChildRun (..))
import Engine.Plan.Work qualified as Work
import Engine.Run.Codec (reasonText, stopText)
import Engine.Run.Stored.Child (
    Child (..),
    Stop (..),
    StopCause (..),
    StopReason (..),
 )
import Engine.Run.Stored.Event (
    AgentLaunch (..),
    EngineEvent (SessionStarted),
    Session (..),
    Start (..),
 )
import Engine.Run.Stored.Principal (ChildTask (..))
import Engine.Run.Stored.Span (Harness (..))
import Facts.Questions.Data.Derived.Pending (Pending (..), Waits (..))
import Facts.Questions.Data.Stored.Asking (Asking (..))
import Facts.Questions.Data.Stored.Question (Question (..))
import Facts.Workgraph.Logic.Task qualified as Task
import Processes.Chief.Logic.Lineage (
    AtWork (..),
    HeldPr (..),
    Lineage (..),
    Member (..),
    atWork,
    endedFor,
    everyRun,
    heldAcross,
    keptLines,
    leaderOf,
    leadersOf,
    runsGoingOn,
    unread,
 )
import Processes.Chief.Logic.LiveSessions (Activity)
import Processes.Chief.Logic.LiveSessions qualified as LiveSessions
import Processes.Chief.Logic.Waiting (readyPrs)
import Processes.Handover.Data.Stored.SelfResume (
    SelfResume (SuccessorLaunched),
 )
import Run.Claim (Claim (..), latestClaim)
import Run.Commands (
    Slot (WhySlot),
    answerCommand,
    commented,
    forwardCommand,
    goneCommand,
    reopenInit,
    resumeInit,
    slot,
    tellToStop,
    voidCommand,
 )
import Run.Event (Envelope (..), Event (OfEngine, SelfResumed), placeOf)
import Run.Fold (ChildId (..), Open (..))
import Run.Lifecycle (Standing (..))
import Run.State (RunState (..))
import Run.State qualified as State
import Shared.Github.GraphQl (GraphQl (..), Variable (..), repoVariables)
import Shared.Show (jsonText, onOneLine)
import Shared.Stored.Artifact (AbsPath, pathText)
import Shared.Stored.FlowName (FlowName, LedFlow (..), flowText)
import Shared.Stored.Id (RunId, SessionId, SpanId (..), runIdText, sessionText)
import Shared.Stored.QId (qidText)
import Shared.Stored.StepArtifact (
    PrAddress (..),
    RunFlow (..),
    Sha,
    Url,
    parseSha,
    runFlowName,
    shellWord,
    urlText,
 )
import Shared.Stored.Text (oneLineText)
import Shared.Stored.Words (tshow)

-- | A run whose own standing lets its session end, and that session: 'target' alone makes one.
data Target = Target {named :: Lineage, session :: SessionId}

{- | The session that leads this run, or the one that started it when none bound
it. Refused for a session that is chief's own, given first, or is being handed
over, and for a run that goes on, but an architect's. Chief's own comes first: the
fix of a run that goes on has its agent stop it.
-}
target :: SessionId -> Lineage -> Either Refusal Target
target chief lineage = do
    when (leader == Just chief) (Left (ChiefsOwn run))
    when (goesOn lineage) (Left (GoesOn run (flowOf lineage)))
    session <- maybe (Left (NoSession run)) Right leader
    when handingOver (Left (HandingOver run))
    Right (Target lineage session)
  where
    run = lineage.state.run
    claim = latestClaim lineage.logged
    leader = leaderOf lineage.logged
    handingOver =
        or
            [ all ((line.seq >) . (.seq)) claim
            | line <- keptLines lineage
            , SelfResumed (SuccessorLaunched _) <- [line.event]
            ]

{- | The 'target' once this session, given first, ended. Refused when another
one leads the run since: that one lives, so its worktrees stay locked.
-}
endedTarget :: SessionId -> SessionId -> Lineage -> Either Refusal Target
endedTarget ended chief lineage = case leaderOf lineage.logged of
    Just now | now /= ended -> Left (TakenOver lineage.state.run ended now)
    _ -> target chief lineage

-- | The session that leads the target.
leadingSession :: Target -> SessionId
leadingSession = (.session)

-- | The runs to settle for the session that leads one of them, and what chief launched.
data Scope = Scope
    { named :: RunId
    , session :: SessionId
    , roots :: [Lineage]
    -- ^ Below no other of them.
    , unreadRuns :: [RunId]
    , launched :: [AgentLaunch]
    }

{- | From the target, every run its session started or bound, and the launches
chief's run keeps. A run another session leads since is left out. One that
does not read stays in: the session may lead it.
-}
scopeOf :: Target -> [Member] -> [AgentLaunch] -> Scope
scopeOf aim bound launched =
    Scope
        { named = aim.named.state.run
        , session = aim.session
        , roots
        , unreadRuns
        , launched
        }
  where
    led =
        nubOrdOn
            (.state.run)
            (aim.named : [lineage | Read lineage <- bound, isLed lineage])
    isLed lineage = leaderOf lineage.logged == Just aim.session
    roots = filter ((`Set.notMember` below) . (.state.run)) led
    below = Set.fromList (map (.state.run) (foldMap (drop 1 . everyRun) led))
    unreadRuns = nubOrd ([run | Unread run <- bound] <> foldMap unread roots)

-- | This root run that this session leads and the runs below it, whatever else the session leads.
treeOf :: Lineage -> SessionId -> [AgentLaunch] -> Scope
treeOf root session launched =
    Scope
        { named = root.state.run
        , session
        , roots = [root]
        , unreadRuns = unread root
        , launched
        }

-- | The session to end.
sessionOf :: Scope -> SessionId
sessionOf = (.session)

-- | The root runs that close with the session, the named one first.
closedRoots :: Scope -> [Lineage]
closedRoots = (.roots)

runsOf :: Scope -> [Lineage]
runsOf = foldMap everyRun . (.roots)

-- | The PRs to ask GitHub about, each by the URL its 'PrState' is given under.
prsToAsk :: Scope -> [Url]
prsToAsk = map (.url) . heldBy

heldBy :: Scope -> [HeldPr]
heldBy scope = map snd (heldAcross scope.roots)

-- | A PR as GitHub says it is now.
data PrState
    = PrOpen
    | -- | With the head it was merged at, which a worktree may still be on.
      PrMerged Sha
    | PrClosed
    | -- | GitHub did not say, and why.
      PrUnknown Text
    deriving stock (Eq, Show)

-- | A PR's state and head, and nothing else of it.
prStateQuery :: PrAddress -> GraphQl
prStateQuery pr =
    GraphQl
        { document =
            Text.unlines
                [ "query PrState($owner: String!, $name: String!, $number: Int!) {"
                , "  repository(owner: $owner, name: $name) {"
                , "    pullRequest(number: $number) { state headRefOid }"
                , "  }"
                , "}"
                ]
        , variables = repoVariables pr.repo <> [("number", IntVariable pr.number)]
        }

-- | 'prStateQuery''s reply. One that shows no PR is unknown, never closed.
parsePrState :: Value -> PrState
parsePrState =
    either (PrUnknown . ("its reply shows no PR: " <>) . Text.pack) id
        . parseEither shown
  where
    shown = withObject "reply" $ \o -> do
        pr <- o .: "data" >>= (.: "repository") >>= (.: "pullRequest")
        (pr .: "state") >>= \case
            "OPEN" -> pure PrOpen
            "CLOSED" -> pure PrClosed
            "MERGED" ->
                pr .: "headRefOid"
                    >>= maybe (fail "its head is no sha") (pure . PrMerged) . parseSha
            other -> fail ("no PR state: " <> Text.unpack other)

-- | A worktree to read the 'LocalWork' of.
data Place = Place {path :: AbsPath, check :: Check}
    deriving stock (Eq, Show)

-- | When a place is to be read: one that is not gets 'LeftOut'. The wider is first.
data Check
    = -- | Whenever it is there.
      IfThere
    | {- | Only when it is a linked git worktree: the session was merely launched
      there, and a main checkout's changes may be anyone's.
      -}
      IfLinked
    deriving stock (Bounded, Enum, Eq, Ord, Show)

{- | Where each run works, where chief launched a session that led one, and where
the session to end was launched, each path once. A revived or relayed run is led
by a later session than chief launched, in a worktree still locked for the first.
-}
placesToCheck :: Scope -> [Place]
placesToCheck scope = map (uncurry Place) (Map.toList (Map.fromListWith min candidates))
  where
    candidates =
        [(workplace lineage, IfThere) | lineage <- runsOf scope]
            <> [ (launch.worktree, IfThere)
               | launch <- scope.launched
               , launch.session `Set.member` leaders
               ]
            <> [ (dir, IfLinked)
               | lineage <- runsOf scope
               , line <- toList lineage.logged
               , line.session == Just (sessionOf scope)
               , OfEngine (SessionStarted begun) <- [line.event]
               , Just dir <- [begun.launchDir]
               ]
    leaders = foldMap leadersOf (runsOf scope)

workplace :: Lineage -> AbsPath
workplace lineage = fst (placeOf lineage.state.start (keptLines lineage))

-- | What a worktree holds that is nowhere else.
data LocalWork
    = NoLocalWork
    | -- | Uncommitted or unpushed, and which.
      Holds Text
    | -- | Its repository has nowhere to push to.
      NoRemote Checkout
    | Unreadable Text
    | -- | It is not there, or 'Check' leaves it out.
      LeftOut
    deriving stock (Eq, Show)

-- | A repository's own checkout, or a worktree linked to it.
data Checkout = MainCheckout | LinkedWorktree
    deriving stock (Bounded, Enum, Eq, Show)

-- | Why a worktree is not known to be safe to give up.
data Unsafe = HoldsWork Text | NowhereToPush | CannotCheck Text
    deriving stock (Eq, Show)

{- | None for a 10x root's own run directory with no remote: it holds the run's
notes and stays on disk. That is a main checkout: a linked worktree is one of a
project, where the 10x merely ran.
-}
unsafe :: Scope -> Map AbsPath LocalWork -> AbsPath -> Maybe Unsafe
unsafe scope work path = case Map.lookup path work of
    Nothing -> Just (CannotCheck "it was not checked")
    Just NoLocalWork -> Nothing
    Just LeftOut -> Nothing
    Just (Holds what) -> Just (HoldsWork what)
    Just (Unreadable why) -> Just (CannotCheck why)
    Just (NoRemote MainCheckout) | path `elem` runDirs -> Nothing
    Just (NoRemote _) -> Just NowhereToPush
  where
    runDirs = [workplace root | root <- scope.roots, root.state.start.flow == Leads TenX]

-- | Why chief may not end the session.
data Refusal
    = -- | The named run, or another the session leads, is not over.
      GoesOn RunId FlowName
    | NoSession RunId
    | ChiefsOwn RunId
    | -- | A successor session was launched and has not taken the run over.
      HandingOver RunId
    | -- | The session that ended, and the one that leads the run since.
      TakenOver RunId SessionId SessionId
    | CannotRead RunId
    | -- | A question the run still waits on, over or not, as its 'Standing' says.
      Asks RunId SessionId Question Waits Standing
    | OpenPr HeldPr
    | -- | A PR whose state is not known, and why.
      UnknownPr HeldPr Text
    | UnsafePlace AbsPath Unsafe
    deriving stock (Eq, Show)

-- | The session may end, once nobody is at work in it.
data Pass = Pass
    { session :: SessionId
    , harness :: Maybe Harness
    -- ^ As the session's runs last name it: the wrapper knows which it can end.
    , transcript :: Maybe AbsPath
    -- ^ As they last name it too.
    , unfinished :: Bool
    {- ^ What its text asks still counts: a run of it stopped short of its end or
    goes on, or a PR it holds is not known to be merged or closed.
    -}
    , working :: [(RunId, AtWork)]
    , releasable :: Map RunId Release
    -- ^ The child runs at work that @state record gone@ takes: see 'releases'.
    }
    deriving stock (Eq, Show)

-- | Every reason to refuse, or the pass.
gate ::
    Scope ->
    [(Url, PrState)] ->
    Map AbsPath LocalWork ->
    Either (NonEmpty Refusal) Pass
gate scope prs work = maybe (Right pass) Left (NonEmpty.nonEmpty refusals)
  where
    pass =
        Pass
            { session = sessionOf scope
            , harness = lastSaid (Just . (.harness)) scope
            , transcript = lastSaid (.transcript) scope
            , unfinished =
                any ((/= RunFinished) . State.standingOf . (.state)) scope.roots
                    || any (isJust . unsettled) (heldBy scope)
            , working = [(root.state.run, one) | root <- scope.roots, one <- stillAtWork root]
            , releasable = foldMap (releases . (.state)) (runsOf scope)
            }
    refusals =
        map CannotRead scope.unreadRuns
            <> [ GoesOn root.state.run (flowOf root)
               | root <- scope.roots
               , goesOn root
               ]
            <> asked
            <> unsettledPrs
            <> [ UnsafePlace place.path why
               | place <- placesToCheck scope
               , Just why <- [unsafe scope work place.path]
               ]
    unsettledPrs =
        mapMaybe unsettled . filter ((`notElem` handedOver) . (.url)) . heldBy $ scope
    -- Chief sees these without the session. One nobody asked GitHub about still refuses.
    handedOver =
        [ pr.url
        | (root, pr) <- readyPrs (map Read scope.roots)
        , State.over root.state
        , isJust (lookup pr.url prs)
        ]
    -- A child's question waits in the run above too, whose word on it counts.
    asked =
        [ Asks
            state.run
            (sessionOf scope)
            pending.asking.question
            pending.waits
            (State.standingOf state)
        | (state, pending) <-
            nubOrdOn
                (\(_, pending) -> pending.asking.question.qid)
                [ (lineage.state, pending)
                | lineage <- runsOf scope
                , pending <- lineage.state.pending
                ]
        ]
    unsettled pr = case lookup pr.url prs of
        Nothing -> Just (UnknownPr pr "it was not asked about")
        Just PrOpen -> Just (OpenPr pr)
        Just (PrUnknown why) -> Just (UnknownPr pr why)
        Just (PrMerged _) -> Nothing
        Just PrClosed -> Nothing

{- | Whether the gate passes this run for the chief of this session, by what a
watch knows: the runs each session may lead, and the PRs that are known to be
merged or closed. Any other PR holds it, one handed over too: before the merge
chief archives only on the user's word. A worktree is taken as safe: only git can
tell, when chief archives. What the session does holds it as the wrapper does: with an agent at
work, or an unfinished run and a question in its text or a dialog. One that does
nothing is gone only if its transcript says that chief would see it run.

Known gap: an agent that died with no end logged counts as at work until its
line is voided, so its run may not be archived while the session lives.
-}
mayArchive ::
    SessionId ->
    (SessionId -> [Activity]) ->
    (Maybe AbsPath -> Bool) ->
    (SessionId -> [Member]) ->
    (Url -> Bool) ->
    Lineage ->
    Bool
mayArchive chief activitiesOf wouldShow mayBeLedBy isSettled root = case target chief root of
    Left _ -> False
    Right aim ->
        let scope = scopeOf aim (mayBeLedBy (leadingSession aim)) []
            prs = [(url, PrClosed) | url <- prsToAsk scope, isSettled url]
            work = Map.fromList [(place.path, LeftOut) | place <- placesToCheck scope]
         in case gate scope prs work of
                Left _ -> False
                Right pass -> case activitiesOf pass.session of
                    [] -> wouldShow pass.transcript
                    live -> null pass.working && not (pass.unfinished && any asks live)
  where
    asks = \case
        LiveSessions.Asking _ -> True
        LiveSessions.AtDialog _ -> True
        LiveSessions.Resting -> False
        LiveSessions.Working _ -> False

-- | What the session's starts say of it, by the last one that says it.
lastSaid :: (Session -> Maybe a) -> Scope -> Maybe a
lastSaid saidIn scope =
    listToMaybe . map snd $
        sortOn
            (Down . fst)
            [ (line.ts, said)
            | lineage <- runsOf scope
            , line <- toList lineage.logged
            , line.session == Just (sessionOf scope)
            , OfEngine (SessionStarted begun) <- [line.event]
            , Just said <- [saidIn begun]
            ]

{- | Who works for this root run, without the child runs whose agent is recorded as
gone: such a run waits on its lead to resume it, so nobody works in it.
-}
stillAtWork :: Lineage -> [AtWork]
stillAtWork root = filter works (atWork root)
  where
    works = \case
        Turn -> True
        OpenChild _ open -> open.child `notElem` left
    left =
        [ RunChild child.child.run
        | lineage <- everyRun root
        , fan <- Map.elems lineage.state.fans
        , child <- Work.waiting Task.kind fan
        ]

-- | How the lead of a run records that the agent of its child is gone.
data Release
    = AsItGoesOn
    | -- | The run stopped so: reopened first, and stopped again after.
      Reopened (Stop StopCause)
    deriving stock (Eq, Show)

{- | The children whose agent this run's lead may record as gone: those on a task,
while the run goes on or is reopened. The hand-back alone ends a child on no task.
-}
releases :: RunState -> Map RunId Release
releases state = case State.standingOf state of
    RunActive -> onTask AsItGoesOn
    RunFinished -> Map.empty
    RunStopped stop -> onTask (Reopened stop)
  where
    onTask release =
        Map.fromList
            [ (child.child.run, release)
            | fan <- Map.elems state.fans
            , child <- Work.running fan
            , Tasked _ <- [child.child.task]
            ]

{- | A refusal in words: what is refused, why, and what to do next, a command
or a sentence each.
-}
data Worded = Worded {what :: Text, why :: Text, fixes :: NonEmpty Fix}
    deriving stock (Eq, Show)

data Fix
    = Do Text
    | -- | What the agent of this session runs in its run, stopped so, while it is reopened.
      WhileReopened RunId SessionId (Stop StopCause) [Text]
    deriving stock (Eq, Show)

{- | The fixes line by line, each once. All that one stopped run needs goes between
one reopen and one stop: a second fix would find it stopped again.
-}
fixLines :: NonEmpty Fix -> NonEmpty Text
fixLines fixes = sconcat (printed <$> NonEmpty.nub (whole <$> fixes))
  where
    whole = \case
        Do line -> Do line
        WhileReopened run session stop _ ->
            WhileReopened
                run
                session
                stop
                (concat [steps | WhileReopened other _ _ steps <- toList fixes, other == run])
    printed = \case
        Do line -> pure line
        WhileReopened run session stop steps ->
            (reopenLine run `commented` (inIts session <> ", then"))
                :| steps
                <> [stopLine stop `commented` (inIts session <> ", last")]

worded :: Refusal -> Worded
worded = \case
    GoesOn run flow ->
        ofRun
            run
            ("this " <> flowText flow <> " run goes on")
            ( "wait until it finishes, then archive again"
                :| [tellToStop (runIdText run) Nothing]
            )
    NoSession run -> ofRun run "its log names no session" (pure byHand)
    ChiefsOwn run ->
        ofRun
            run
            "chief's own session leads it"
            (pure "name a run of an agent chief launched")
    HandingOver run ->
        ofRun
            run
            "a successor session was launched and has not taken it over yet"
            ( "wait until the successor takes it over, then archive again"
                :| [resumeInit run `commented` "in a new session, if the successor never came up"]
            )
    TakenOver run ended now ->
        ofRun
            run
            ( "session "
                <> sessionText now
                <> " leads it now, not session "
                <> sessionText ended
                <> ", which ended: nothing was unlocked"
            )
            (pure "archive again, to end the session that leads it now")
    CannotRead run ->
        ofRun
            run
            "this session may lead it, and this kernel cannot read its log"
            ( (("state dump " <> runIdText run) `commented` "to see what it holds")
                :| [byHand]
            )
    Asks run session question waits standing ->
        Worded
            ("question " <> qidText question.qid)
            ("run " <> runIdText run <> " still asks it: " <> oneLineText question.text)
            (settle run session question waits standing)
    OpenPr pr ->
        ofPr
            pr
            "it is open"
            ( pure
                ( ("gh pr view " <> urlText pr.url)
                    `commented` "merge or close it, then archive again"
                )
            )
    UnknownPr pr why -> ofPr pr ("GitHub did not say where it stands: " <> why) (pure again)
    UnsafePlace path why ->
        Worded ("worktree " <> pathText path) (unsafeText why) . fmap Do $ case why of
            HoldsWork _ ->
                pure
                    ( ("git -C " <> shellWord (pathText path) <> " status")
                        `commented` "commit and push the work, or drop it if the user says so, then archive again"
                    )
            NowhereToPush -> "add a remote and push the work, then archive again" :| [byHand]
            CannotCheck _ -> pure again
  where
    ofRun run why = Worded ("run " <> runIdText run) why . fmap Do
    ofPr pr why =
        Worded
            ("PR " <> urlText pr.url)
            (why <> ", held by run " <> runIdText pr.holder)
            . fmap Do
    again = "archive again once it can be read"

byHand :: Text
byHand = "ask the user to end the session by hand"

{- | How the session's agent settles a question it still waits on. A run that is
over takes the answer to a question it forwarded, but forwards none: a stopped
one is reopened first and stopped again after, and a finished one never settles it.
-}
settle :: RunId -> SessionId -> Question -> Waits -> Standing -> NonEmpty Fix
settle run session question waits standing = case (waits, standing) of
    (ForAnswer, _) -> pure (Do answer)
    (ForLater _, _) -> pure (Do answer)
    (ForTriage, RunActive) -> Do forward :| [Do answer]
    (ForTriage, RunStopped stop) -> pure (WhileReopened run session stop [forward, answer])
    (ForTriage, RunFinished) -> pure (Do byHand)
  where
    forward = forwardCommand question.qid `commented` (inIts session <> ", then")
    answer =
        answerCommand question.qid
            `commented` (inIts session <> ", with the user's answer")

inIts :: SessionId -> Text
inIts session = "in session " <> sessionText session

-- | A stopped run takes a repair only between these two: it is reopened, then stopped again.
reopenLine :: RunId -> Text
reopenLine run = reopenInit run (slot WhySlot)

-- | Stops the run again for the reason it had, or as blocked where only chief gives it.
stopLine :: Stop StopCause -> Text
stopLine stop = "state stop " <> reasonText reason <> " " <> slot WhySlot
  where
    reason = case stop.reason of
        Gave given -> given
        ClosedByChief -> Blocked

{- | The one JSON object the wrapper reads, every key always there:
@refuse_if_live@ refuses only while the session lives, as a dead one works on
nothing.
-}
passJson :: Pass -> Text
passJson pass =
    jsonText
        ( object
            [ "session" .= sessionText pass.session
            , "harness" .= ((\(Harness name) -> name) <$> pass.harness)
            , "transcript" .= (pathText <$> pass.transcript)
            , "unfinished" .= pass.unfinished
            , "refuse_if_live"
                .= (atWorkText pass.releasable <$> NonEmpty.nonEmpty pass.working)
            ]
        )

atWorkText :: Map RunId Release -> NonEmpty (RunId, AtWork) -> Text
atWorkText releasable working =
    "still at work: "
        <> Text.intercalate "; " (map (uncurry atWorkIn) (toList working) <> repairs)
        <> ". Then archive again, or ask the user to end the session by hand"
  where
    -- One entry a run: a stopped one is reopened and stopped again once for all its children.
    repairs =
        [ "for each child whose agent is gone, in run "
            <> runIdText run
            <> ": "
            <> Text.intercalate ", then " (released run release gone)
        | (run, (release, gone)) <- Map.toList lost
        ]
    lost =
        Map.fromListWith
            (\(_, later) (release, sooner) -> (release, sooner <> later))
            [ (run, (release, [goneCommand (runIdText child)]))
            | (_, OpenChild run Open {child = RunChild child}) <- toList working
            , Just release <- [Map.lookup child releasable]
            ]
    released run release gone = case release of
        AsItGoesOn -> gone
        Reopened stop -> reopenLine run : gone <> [stopLine stop]

-- | Who still works for this root run, and what to wait for.
atWorkIn :: RunId -> AtWork -> Text
atWorkIn root = \case
    Turn -> "run " <> runIdText root <> " is in its turn: wait until the turn ends"
    OpenChild run open -> case open.child of
        RunChild child ->
            "child run "
                <> runIdText child
                <> " ("
                <> roleText open.family
                <> ") of run "
                <> runIdText run
                <> " has not handed back: wait for it"
        SpanChild (SpanId n) ->
            "agent "
                <> roleText open.family
                <> " (span "
                <> tshow n
                <> ") of run "
                <> runIdText run
                <> " has not ended: wait for it"
                <> ", or if its agent is gone, in run "
                <> runIdText run
                <> ": "
                <> voidCommand (tshow n)

-- | Whether the session's end is in its runs' logs, with no line of it since.
endLogged :: Scope -> Bool
endLogged scope = all (\root -> endedFor scope.roots root (sessionOf scope)) scope.roots

-- | A worktree's git lock.
data Lock
    = NotLocked
    | -- | With the reason chief's start gives.
      LockedByChief
    | -- | With another reason, or none.
      LockedOtherwise (Maybe Text)
    | LockUnreadable Text
    deriving stock (Eq, Show)

-- | A worktree's lock, and the runs that go on there, whoever leads them.
data Use = Use {lock :: Lock, goingOn :: [Member]}

-- | The launches into these worktrees: read the runs each session started or bound.
sharers :: Scope -> [AgentLaunch]
sharers scope =
    [ launch
    | launch <- scope.launched
    , launch.worktree `elem` map (.path) (placesToCheck scope)
    ]

data Unlocks = Unlocks {unlock :: [AbsPath], kept :: [(AbsPath, Kept)]}
    deriving stock (Eq, Show)

-- | Why a worktree stays locked, or what else the archive leaves there.
data Kept
    = -- | Chief's own lock.
      KeptUnsafe Unsafe
    | -- | Under another's lock or none: the archive has no lock of its own to keep.
      Unsaved Unsafe
    | {- | A run goes on that is not of the 'Scope' or that another session
      leads, there or of a session launched there, and who leads it if it is known.
      -}
      UsedBy RunId (Maybe SessionId)
    | -- | Chief launched another session there, which has no run yet.
      LaunchedThere SessionId
    | NotChiefs (Maybe Text)
    | LockUnknown Text
    | -- | Git refused the unlock, and why: for the caller, who tried it.
      UnlockFailed Text
    deriving stock (Eq, Show)

{- | The worktrees to unlock, and what to say of the others: why one stays
locked, and work in it that is nowhere else, whoever locked it or nobody. The
last argument holds the runs of each of the 'sharers', wherever they are placed,
as a 10x run is in a directory of its own.

Known gap: a child run left unfinished in the worktree keeps the lock when the
run above it is not of the 'Scope' and none of the 'sharers' started or bound it.
-}
unlocks ::
    Scope ->
    Map AbsPath LocalWork ->
    Map AbsPath Use ->
    Map SessionId [Member] ->
    Unlocks
unlocks scope work uses theirs = Unlocks {unlock, kept}
  where
    (unlock, kept) =
        partitionEithers
            [ decided
            | place <- placesToCheck scope
            , Map.lookup place.path work /= Just LeftOut
            , decided <- decide place.path
            ]
    decide path = case use.lock of
        NotLocked -> unsaved
        LockedOtherwise reason -> says (NotChiefs reason) : unsaved
        LockUnreadable why -> says (LockUnknown why) : unsaved
        LockedByChief -> case (holds, usersOf path use.goingOn) of
            (Just why, _) -> [says (KeptUnsafe why)]
            (Nothing, user : _) -> [says user]
            (Nothing, []) -> [Left path]
      where
        holds = unsafe scope work path
        unsaved = [says (Unsaved why) | Just why <- [holds]]
        use =
            fromMaybe (Use (LockUnreadable "it was not read") []) (Map.lookup path uses)
        says why = Right (path, why)
    usersOf path goingOn =
        mapMaybe userOf goingOn
            <> [ user
               | launch <- sharers scope
               , launch.worktree == path
               , user <- usersBy launch.session
               ]
    usersBy sharer = case Map.findWithDefault [] sharer theirs of
        [] -> [LaunchedThere sharer]
        runs -> mapMaybe userOf runs
    userOf = \case
        Unread run -> Just (UsedBy run Nothing)
        Read lineage
            | lineage.state.run `Set.notMember` going -> Nothing
            | otherwise -> case leaderOf lineage.logged of
                Just leader
                    | leader == sessionOf scope && lineage.state.run `Set.member` ours -> Nothing
                leader -> Just (UsedBy lineage.state.run leader)
    going =
        Set.fromList . map (.state.run) . runsGoingOn $
            scope.roots
                <> [ lineage
                   | Read lineage <- foldMap (.goingOn) uses <> concat theirs
                   ]
    ours = Set.fromList (map (.state.run) (runsOf scope))

-- | How the session got to be gone.
data Ending
    = WasGone
    | EndedByInterrupt
    | EndedByTerm
    deriving stock (Bounded, Enum, Eq, Show)

-- | The session that is gone, as the wrapper that ended it tells.
data Ended = Ended {how :: Ending, session :: SessionId}
    deriving stock (Eq, Show)

-- | What the archive did, on one line whatever the reasons in it hold.
outputLine :: Scope -> Ending -> [(AbsPath, Kept)] -> Text
outputLine scope ending kept =
    onOneLine (Text.intercalate "; " (gone <> map keptLine kept <> backTo))
  where
    -- The user's way back into each stopped run, once its session is resumed.
    backTo =
        [ "to go on with it, in that session: " <> reopenLine root.state.run
        | root <- closedRoots scope
        , RunStopped _ <- [State.standingOf root.state]
        ]
    closed root =
        runIdText root.state.run
            <> " "
            <> flowText (flowOf root)
            <> ", "
            <> case State.standingOf root.state of
                RunFinished -> "finished"
                RunStopped stop -> "stopped: " <> stopText stop
                RunActive -> "not finished"
    said how =
        "archived "
            <> Text.intercalate " and " (map closed (closedRoots scope))
            <> ": session "
            <> sessionText (sessionOf scope)
            <> how
    gone = case ending of
        WasGone -> [said " was already gone"]
        EndedByInterrupt -> [said " ended"]
        EndedByTerm -> [said " ended"]

-- | A worktree, and why it stays locked or what it holds.
keptLine :: (AbsPath, Kept) -> Text
keptLine (path, kept) = "worktree " <> pathText path <> keptText kept

keptText :: Kept -> Text
keptText = \case
    Unsaved why -> ": " <> unsafeText why
    KeptUnsafe why -> locked (unsafeText why)
    UsedBy run leader ->
        locked $
            "run "
                <> runIdText run
                <> " goes on"
                <> maybe "" ((", led by session " <>) . sessionText) leader
    LaunchedThere session ->
        locked $
            "session "
                <> sessionText session
                <> " was launched there and has started no run"
    NotChiefs Nothing -> locked "chief did not lock it, and its lock gives no reason"
    NotChiefs (Just reason) -> locked ("chief did not lock it, its lock says: " <> reason)
    LockUnknown why -> locked ("its lock could not be read: " <> why)
    UnlockFailed why -> locked ("git did not unlock it: " <> why)
  where
    locked = (" stays locked: " <>)

unsafeText :: Unsafe -> Text
unsafeText = \case
    HoldsWork what -> "it holds work that is nowhere else: " <> what
    NowhereToPush -> "its repository has no remote, so its work is nowhere else"
    CannotCheck why -> "it could not be checked for local work: " <> why

-- | An architect's run has no end of its own, so it never holds its session.
goesOn :: Lineage -> Bool
goesOn lineage = not (State.over lineage.state || isArchitect lineage)

isArchitect :: Lineage -> Bool
isArchitect lineage = lineage.state.start.flow == Leads Architect

flowOf :: Lineage -> FlowName
flowOf lineage = runFlowName lineage.state.start.flow
