{- | Chief's inbox: what chief must act on now, and what to do about each. An
item is there while its cause holds and chief has not acted on it, so what is
open is derived from the runs, the sessions, GitHub and chief's own log.
-}
module Processes.Chief.Logic.Inbox (
    -- * What there is
    Facts (..),
    Sessions (..),
    GitHub (..),
    PullNow (..),
    RoadmapNow (..),
    Presence (..),
    Item (..),
    Answerer (..),
    MayRevive (..),
    itemsOf,
    itemsToldTwice,
    Silence (..),
    rootIn,
    runShownFor,
    shownForPr,

    -- * What to do about it
    Kind (..),
    kindOf,
    kindText,
    Todo (..),
    actOf,
    todoText,
    mayAnswer,

    -- * What is open
    keyOf,
    shownAs,
    Showing (..),
    openAt,
    lastRoadmapEvent,
    plansIn,
    printsForChief,

    -- * What an act names
    answerKeys,
    pullKeys,
    runKeys,
    revivedKeys,
    Unresolved (..),
    resolved,
) where

import Control.Applicative ((<|>))
import Data.Foldable (find, toList)
import Data.List (partition)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime (utctDay), addUTCTime)
import Engine.Run.Stored.Child (Stop (..), StopCause (..))
import Engine.Run.Stored.Event (Start (..))
import Facts.Questions.Api (Question (qid))
import Facts.Roadmap.Api (ItemId, aboutItem)
import Numeric.Natural (Natural)
import Processes.Chief.Data.Derived.LiveSessions (
    Activity (..),
    LiveSession (..),
    LiveSessions (..),
 )
import Processes.Chief.Data.Stored.Event (
    ChiefEvent (..),
    Handle (..),
    ItemKey (..),
    Settling (..),
    Shown (..),
    actItems,
    claimFor,
    settles,
 )
import Processes.Chief.Data.Stored.Event qualified as Chief (
    Act (..),
    Deed (..),
    Receiver (..),
 )
import Processes.Chief.Logic.Acts (stillWithin)
import Processes.Chief.Logic.ChiefArchive (mayArchive)
import Processes.Chief.Logic.ChiefStart (revivable)
import Processes.Chief.Logic.DeadRuns (
    DeadRun (..),
    DeadRuns (..),
    deadRuns,
    graceText,
    leading,
    leadsToTell,
 )
import Processes.Chief.Logic.Lineage (
    HeldPr (..),
    Lineage (..),
    Member (Read, Unread),
    Past (..),
    PrClaim (..),
    PrKey,
    endClosedIn,
    everyRun,
    heldPrs,
    heldSince,
    history,
    isActive,
    lastMove,
    leadBegan,
    leaderOf,
    prKey,
    unread,
 )
import Processes.Chief.Logic.LiveSessions (tellOf)
import Processes.Chief.Logic.Open (Agent (..), AgentRun (..), agentsNow)
import Processes.Chief.Logic.ProvenAnswer (
    answerable,
    openQuestion,
    planToConfirm,
    waitingQuestion,
 )
import Processes.Chief.Logic.Pull (
    Approval (..),
    Approver (..),
    Block (..),
    PullState (..),
    WhyNoApprover (..),
    lastTouched,
 )
import Processes.Chief.Logic.Pull.Reads (UnreadRoot (..))
import Processes.Chief.Logic.Snapshot (
    Found (..),
    PullRead (..),
    PullRow (..),
    wentOnSince,
 )
import Processes.Chief.Logic.Waiting (
    Due (..),
    Ending (..),
    Lead (..),
    OpenQuestion (..),
    OverRun (..),
    Relayed (..),
    Root (..),
    endingOf,
    lastProgress,
    lastTurnByWake,
    leadOf,
    leftAsked,
    openQuestions,
    openedAt,
    overRun,
    rootOf,
    sessionsGoingOn,
    unaskedConfirm,
    unmoved,
    usersPrs,
    usersRoots,
    waitsForMerge,
 )
import Processes.Hooks.Data.Stored.Observation (
    ErrorKind,
    Observation (AgentErrored, WakeChecked),
    WakeDecision (..),
 )
import Processes.RoadmapWatch.Api (Wake (..), wakeKey)
import Run.Commands (hungAfter)
import Run.Event (Envelope (..), Event (Chief, Observed, Roadmap))
import Run.Lifecycle (Standing (..))
import Run.Stall (lastActivity)
import Run.State (RunState (..))
import Run.State qualified as State
import Shared.Id (digestOf)
import Shared.Show (spanText)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.FlowName (LedFlow (Fleet))
import Shared.Stored.Id (
    Digest (..),
    Key (Main),
    RunId,
    SessionId,
    runIdText,
    sessionText,
 )
import Shared.Stored.QId (QId, qidText)
import Shared.Stored.StepArtifact (
    PrAddress,
    Repo,
    RunFlow (Leads),
    Sha,
    Url (..),
    nonBlankText,
    prUrl,
    repoText,
    shaText,
    urlText,
 )
import Shared.Stored.Words (timeText, tshow)

-- * What there is

data Facts = Facts
    { chief :: SessionId
    , chiefRun :: RunId
    , launched :: Set RunId
    -- ^ The runs of the agents a chief started.
    , launchedHere :: Set RunId
    -- ^ Those of them this chief's run started: it may answer no other.
    , members :: [Member]
    , unreadRoots :: [UnreadRoot]
    , listing :: Sessions
    , github :: GitHub
    , roadmap :: RoadmapNow
    }

-- | What the roadmap of chief's run needs now.
data RoadmapNow = RoadmapNow
    { wakes :: [(Wake, Text)]
    -- ^ Each with what chief does next, as one line.
    , prs :: Map ItemId PrAddress
    -- ^ The PR of every item that has one, whether it wakes chief or not.
    , unshown :: [Url]
    -- ^ The PRs of items that GitHub does not show, by two replies.
    }

-- | The sessions that run, as their program last told.
data Sessions
    = AllTold LiveSessions
    | -- | Since when they cannot all be read, why, and those that can: none when it gave no answer.
      NotAllTold UTCTime Text [LiveSession]

-- | What GitHub last told.
data GitHub = GitHub
    { approver :: Approver
    , redMains :: [(Repo, Sha)]
    -- ^ Each with the head of its default branch.
    , pulls :: [PullNow]
    , failing :: Maybe (UTCTime, Text)
    -- ^ Since when it gives no answer, and why.
    }

-- | A PR as read, and since when its checks are awaited, if GitHub told: else they are never called slow.
data PullNow = PullNow {read :: PullRead, awaited :: Maybe UTCTime}

-- | The sessions that lead a run now, as far as the listing tells.
data Presence
    = NotSeen
    | -- | Not among those told, but the list is not whole.
      Unsure
    | -- | One of them works, or is at a dialog.
      AtWork
    | -- | None works, since then if the harness recorded it.
      Idle (Maybe UTCTime)
    deriving stock (Eq, Show)

-- | Whose answer an agent's question takes.
data Answerer
    = -- | Chief's own too, on proof.
      ChiefOnProof
    | -- | Chief's own too, on a permission: it confirms the plan at this path.
      ChiefOnPlan AbsPath
    | -- | The user's, or chief's on a permission alone.
      ChiefOnPermission
    | -- | The user's alone: it waits for no answer now, as when parked, so the kernel refuses chief's.
      UserAlone
    | -- | Chief's own, parked or not: the autonomous mode is on by the line at this seq. With the path of the plan it confirms, if it asks that.
      ChiefInMode Natural (Maybe AbsPath)
    deriving stock (Eq, Show)

-- | On whose word chief may start a new session for a run, once its own is gone.
data MayRevive
    = -- | A chief launched it.
      OnChiefsWord
    | OnUsersWord
    | -- | The gate of @chief start revive@ refuses it, as for a review.
      NoRevive
    deriving stock (Bounded, Enum, Eq, Show)

data Item
    = QuestionItem OpenQuestion Answerer
    | {- | A session of a run, the only place its last question or a dialog shows,
      and whether chief may tell it to log what it asks.
      -}
      AgentItem Root Agent Bool
    | UnmovedItem Relayed
    | -- | Its session is gone. With the seq of 'lostSince'.
      LostLead Root Natural MayRevive
    | -- | The same, quiet for so long that @chief archive --dead@ closes it.
      QuietLead Root Natural
    | -- | With the seq of 'settlesSince', and whether chief may archive it.
      OverItem OverRun Natural Presence Bool
    | -- | Its last turn failed: the seq of the failure 'errored' names.
      ErroredItem Root Natural ErrorKind Text
    | -- | An active run whose whole tree made no progress since then, the session that leads it, what its sessions show, and whether chief may archive it.
      QuietItem Root SessionId Silence UTCTime Presence Bool
    | PullItem PullRow Presence MayRevive
    | -- | A required check that runs, or did not report, for long.
      SlowCheck PullRow Presence MayRevive
    | -- | With its PR, and what chief does next.
      RoadmapItem Wake (Maybe Url) Text
    | MainRed Repo Sha
    | PrNotFound Url
    | ApproverMissing WhyNoApprover
    | -- | The sessions cannot all be read, and why.
      SessionsUnread UTCTime Text
    | GitHubUnread UTCTime Text
    deriving stock (Eq, Show)

-- | How a run is quiet.
data Silence
    = -- | At the confirm of its plan, with no question to the user.
      NoPlanQuestion
    | Still
    | -- | For 'hungAfter', and any session at work did the same for as long: since when both hold.
      StillSixHours UTCTime
    deriving stock (Eq, Show)

{- | Every item now, those chief acted on too. A run this kernel cannot read and
a session with no run give none. Only a whole list of the sessions proves one gone.
-}
itemsOf :: UTCTime -> Facts -> [Item]
itemsOf time facts = exact <> mapMaybe quiet (filter mayBeQuiet leads)
  where
    exact =
        [ QuestionItem open (answererOf mode (startedHere root) root open.question.qid)
        | root <- leads
        , open <- openQuestions root
        ]
            <> [ AgentItem root agent (startedHere lead && not (State.over lead.state))
               | agent <- agentsNow facts.chief facts.members facts.unreadRoots sessions
               , InRun root _ <- [agent.run]
               , Just lead <- [Map.lookup root.run ledRuns]
               ]
            <> foldMap ofLead leads
            <> lost
            <> filter (not . isRoadmapMerge) (mapMaybe ofPull facts.github.pulls)
            <> [ RoadmapItem due (prUrl <$> Map.lookup due.item facts.roadmap.prs) next
               | (due, next) <- facts.roadmap.wakes
               ]
            <> map PrNotFound (filter (not . isAskedForARun) facts.roadmap.unshown)
            <> map (uncurry MainRed) facts.github.redMains
            <> [ApproverMissing why | NoApprover why <- [facts.github.approver]]
            <> blindItems time facts.listing facts.github.failing
    now = Now time
    mode =
        listToMaybe
            [ line
            | Read root <- facts.members
            , root.state.run == facts.chiefRun
            , Just line <- [State.autonomousNow root.state]
            ]
    leads =
        [root | root <- usersRoots facts.members, root.state.start.flow /= Leads Fleet]
    ledRuns = Map.fromList [(root.state.run, root) | root <- leads]
    startedHere root = root.state.run `Set.member` facts.launchedHere
    mayRevive = mayReviveOf facts.chiefRun facts.launched
    sessions = sessionsTold facts.listing
    presence = presenceIn facts.listing
    settled = settledPrs facts.members facts.github.pulls
    goingOn = sessionsGoingOn [root | Read root <- facts.members]
    led = runsLed facts.members sessions
    toldOf = Set.fromList . map (.run) . mapMaybe rootIn . filter holdsRun $ exact

    -- Its wrapper ends no session at work, and only the one the log names: none for a run
    -- that a later session, as after a /clear, may lead.
    archivable root seen =
        isRested seen
            && all ((== leaderOf root.logged) . Just . (.id)) (leading root.logged sessions)
            && mayArchive
                facts.chief
                (\session -> [one.activity | one <- sessions, one.id == session])
                (wouldShow facts.listing)
                (mayBeLedBy facts.members facts.unreadRoots)
                (any (`Set.member` settled) . prKey)
                root

    ofLead root = case (endingOf root.state, presence root) of
        -- The archive refuses while any session is in doubt, and chief is told of a run over
        -- once: it waits for a whole list. 'SessionsUnread' tells of one that stays partial.
        (Just _, seen) ->
            [ item
            | isWhole facts.listing
            , Just over <- [overRun (`Set.member` goingOn) root]
            , Just item <- [overItem now seen (archivable root seen) root over]
            ]
        (Nothing, Idle since) -> idleItems now since root
        (Nothing, AtWork) -> []
        (Nothing, NotSeen) -> []
        (Nothing, Unsure) -> []

    lost = case facts.listing of
        NotAllTold {} -> []
        AllTold live -> lostItems now mayRevive (deadRuns time live facts.members)

    ofPull pull = pullItem now (presence pull.read.owner) (mayRevive pull.read.owner) pull

    -- An approval is not yet the go for an item's PR: its own item says when to merge it.
    isRoadmapMerge item =
        kindOf item == PrApproved && any (`Set.member` roadmapPrs) (prKey =<< prIn item)
    roadmapPrs = Set.fromList . mapMaybe (prKey . prUrl) . toList $ facts.roadmap.prs

    -- The runs' own replies tell of it then.
    isAskedForARun url = prKey url `elem` map (prKey . (.read.url)) facts.github.pulls

    quiet root = quietItem now sessions (archivable root) root
    -- One silent agent is one item, the most exact one: an open question is
    -- its own item. Any doubt means not quiet.
    mayBeQuiet root =
        isWhole facts.listing
            && root.state.run `Set.member` led
            && root.state.run `Set.notMember` toldOf
            && null (unread root)
            && not (any (isOpen settled) (heldPrs root))
            && not (waitsForMerge root)

-- | The time the items are read at, apart from the times things began.
newtype Now = Now UTCTime

-- | Whether at least this long went by since then.
past :: Now -> NominalDiffTime -> UTCTime -> Bool
past (Now now) wait since = addUTCTime wait since <= now

-- | By the seq of the autonomous mode's line, if the mode is on, and whether chief started the run.
answererOf :: Maybe Natural -> Bool -> Lineage -> QId -> Answerer
answererOf mode startedHere root qid = case mode of
    Just line -> case waitingQuestion root.state qid of
        Left _ -> UserAlone
        Right asking -> ChiefInMode line (planToConfirm root asking)
    Nothing -> case openQuestion root.state qid of
        Left _ -> UserAlone
        Right asking
            | Just path <- planToConfirm root asking -> ChiefOnPlan path
            | startedHere, Right _ <- answerable root qid -> ChiefOnProof
            | otherwise -> ChiefOnPermission

-- | For chief's own run, and the runs of the agents a chief started.
mayReviveOf :: RunId -> Set RunId -> Lineage -> MayRevive
mayReviveOf chiefRun launched root = case revivable chiefRun root.state root.logged of
    Left _ -> NoRevive
    Right _
        | root.state.run `Set.member` launched -> OnChiefsWord
        | otherwise -> OnUsersWord

sessionsTold :: Sessions -> [LiveSession]
sessionsTold = \case
    AllTold live -> live.sessions
    NotAllTold _ _ told -> told

-- | Whether every session that runs is told.
isWhole :: Sessions -> Bool
isWhole = \case
    AllTold _ -> True
    NotAllTold {} -> False

-- | Whether the listing would show a session in this directory.
wouldShow :: Sessions -> Maybe AbsPath -> Bool
wouldShow = \case
    AllTold live -> tellOf live
    NotAllTold {} -> const False

presenceIn :: Sessions -> Lineage -> Presence
presenceIn listing root = presenceOf whenGone (leading root.logged (sessionsTold listing))
  where
    whenGone = if isWhole listing then NotSeen else Unsure

mayBeLedBy :: [Member] -> [UnreadRoot] -> SessionId -> [Member]
mayBeLedBy members unreadRoots session =
    [one | one@(Read _) <- members]
        <> [Unread root.run | root <- unreadRoots, session `elem` root.leads]

{- | The active runs with a session, each session at the newest of those it leads.
Not by the claim alone, as 'agentsNow' goes: a session after a /clear claims none.
-}
runsLed :: [Member] -> [LiveSession] -> Set RunId
runsLed members sessions =
    Set.fromList . Map.elems . Map.fromList $
        [ (session.id, root.state.run)
        | Read root <- members
        , isNothing (endingOf root.state)
        , session <- leading root.logged sessions
        ]

-- | Whether its run waits for it: one goes on without the answer to a question it parked.
holdsRun :: Item -> Bool
holdsRun = \case
    QuestionItem open _ -> open.due == DueNow
    item -> actOf (kindOf item) /= LeaveAlone

-- | The PRs merged or closed, as a log or GitHub says.
settledPrs :: [Member] -> [PullNow] -> Set PrKey
settledPrs members pulls =
    Set.fromList . mapMaybe prKey $
        [pr.url | (_, pr) <- usersPrs members, pr.claim == PrMerged]
            <> [ pull.read.url
               | pull <- pulls
               , Found _ state <- [pull.read.found]
               , phaseOf state `notElem` [ChecksOpen, StillOpen]
               ]

{- | One handed over counts as open until a log or GitHub says it is not. GitHub
is asked for no other, so one never handed over, or set aside, holds nothing.
-}
isOpen :: Set PrKey -> HeldPr -> Bool
isOpen settled pr = case pr.claim of
    PrReady -> all (`Set.notMember` settled) (prKey pr.url)
    PrWorking -> False
    PrSetAside -> False
    PrMerged -> False

-- | The item of a run over, if there is something to settle. The flag: whether chief may archive it.
overItem :: Now -> Presence -> Bool -> Lineage -> OverRun -> Maybe Item
overItem now seen archivable root over
    | toSettle = Just (OverItem over (settlesSince over root) seen archivable)
    | otherwise = Nothing
  where
    toSettle = case over.ending of
        -- One that left a question is told of too, as nobody else will.
        EndFinished -> case seen of
            Idle _ -> archivable || leftQuestions
            NotSeen -> leftQuestions && isRecent
            AtWork -> False
            Unsure -> False
        -- Only once nobody is, or may be, at work: chief is told of it once, and that
        -- is when the archive is offered.
        EndStopped _ ->
            not (closedByChief root) && isRested seen && (isThere seen || isRecent)
    leftQuestions = not (null over.asks)
    isRecent = not (past now stoppedFor (lastMove root.logged).ts)

-- | The items of an active run whose sessions rest, since then if known.
idleItems :: Now -> Maybe UTCTime -> Lineage -> [Item]
idleItems now since root =
    [ UnmovedItem answer
    | answer <- unmoved root
    , past now unmovedAfter (maybe id max since answer.decidedAt)
    ]
        <> errored root

lostItems :: Now -> (Lineage -> MayRevive) -> DeadRuns -> [Item]
lostItems now mayRevive dead =
    [ LostLead (rootOf root) line (mayRevive root)
    | (root, line) <- causes dead.young
    ]
        <> [QuietLead (rootOf root) line | (root, line) <- causes dead.closable]
  where
    causes runs =
        [ (run.named, line)
        | run <- runs
        , isNothing (endingOf run.named.state)
        , past now lostAfter (NonEmpty.last run.named.logged).ts
        , Just line <- [lostSince run.named]
        ]

pullItem :: Now -> Presence -> MayRevive -> PullNow -> Maybe Item
pullItem now seen mayRevive pull = case pull.read.found of
    NotFound -> Just (PrNotFound pull.read.url)
    Found head' state
        | phase == ChecksOpen && any (past now slowAfter) pull.awaited ->
            Just (SlowCheck row seen mayRevive)
        | isTold -> Nothing
        | otherwise -> Just (PullItem row seen mayRevive)
      where
        phase = phaseOf state
        row = rowOf pull.read head' state
        -- A merge is for an owner that still waits for it.
        isTold = case phase of
            MergedPhase at -> State.over owner.state || not (isThere seen) || wentOnSince owner at
            ClosedPhase -> False
            ChecksOpen -> False
            StillOpen -> False
  where
    owner = pull.read.owner

-- | The item of an active run if it is quiet. The function: whether chief may archive it when its sessions show this.
quietItem :: Now -> [LiveSession] -> (Presence -> Bool) -> Lineage -> Maybe Item
quietItem now sessions archivable root = do
    silence <- silenceOf now inTree root
    session <- find (`elem` map (.id) sessions) (leadsToTell root.logged)
    pure $ QuietItem (rootOf root) session silence progress seen (archivable seen)
  where
    progress = lastProgress root
    seen = presenceOf NotSeen inTree
    inTree = foldMap (\run -> leading run.logged sessions) (everyRun root)

-- | How a run is quiet, if it is, by the sessions of its whole tree.
silenceOf :: Now -> [LiveSession] -> Lineage -> Maybe Silence
silenceOf now inTree root
    -- One that came to rest just now is not hung, however old its last progress.
    | Just since <- sameWork
    , past now hungAfter since
    , isStill || isNothing idle =
        Just (StillSixHours since)
    | isStill = Just (if unaskedConfirm root then NoPlanQuestion else Still)
    | otherwise = Nothing
  where
    isStill =
        any (past now quietAfter) idle
            || (any (past now wokenAfter) idle && lastTurnByWake progress root)
    progress = lastProgress root
    -- Since when nothing went on and those at work do the same.
    sameWork = unchangedSince (filter (isBusy . (.activity)) inTree)
    -- Since when all rest and nothing went on: none when one works.
    idle = case presenceOf NotSeen inTree of
        Idle _ -> unchangedSince inTree
        AtWork -> Nothing
        NotSeen -> Nothing
        Unsure -> Nothing
    -- None when the start of one is not known.
    unchangedSince = fmap (maximum . (progress :)) . traverse (.since)

-- | What gives no whole answer for long, the sessions or GitHub.
blindItems :: UTCTime -> Sessions -> Maybe (UTCTime, Text) -> [Item]
blindItems time listing failing =
    [ SessionsUnread time why
    | NotAllTold since why _ <- [listing]
    , past (Now time) untoldAfter since
    ]
        <> [ GitHubUnread time why
           | Just (since, why) <- [failing]
           , past (Now time) blindAfter since
           ]

{- | The items now, those GitHub tells of only if it told of them the time before
too: a check that registers late then wakes nobody.
-}
itemsToldTwice :: UTCTime -> Facts -> GitHub -> [Item]
itemsToldTwice now facts before =
    [ item
    | item <- itemsOf now facts
    , not (fromGitHub item) || keyOf item `Set.member` toldBefore
    ]
  where
    toldBefore = Set.fromList (map keyOf (itemsOf now facts {github = before}))
    fromGitHub = \case
        PullItem {} -> True
        SlowCheck {} -> True
        MainRed _ _ -> True
        PrNotFound _ -> True
        QuestionItem _ _ -> False
        AgentItem {} -> False
        UnmovedItem _ -> False
        LostLead {} -> False
        QuietLead _ _ -> False
        OverItem {} -> False
        ErroredItem {} -> False
        QuietItem {} -> False
        -- The watch logs a sighting only after two replies that agree.
        RoadmapItem {} -> False
        ApproverMissing _ -> False
        SessionsUnread _ _ -> False
        GitHubUnread _ _ -> False

-- | The run an item is about, if it is about one.
rootIn :: Item -> Maybe Root
rootIn = \case
    QuestionItem open _ -> Just open.root
    AgentItem root _ _ -> Just root
    UnmovedItem answer -> Just answer.root
    LostLead root _ _ -> Just root
    QuietLead root _ -> Just root
    OverItem over _ _ _ -> Just over.root
    ErroredItem root _ _ _ -> Just root
    QuietItem root _ _ _ _ _ -> Just root
    PullItem row _ _ -> Just row.root
    SlowCheck row _ _ -> Just row.root
    RoadmapItem {} -> Nothing
    MainRed _ _ -> Nothing
    PrNotFound _ -> Nothing
    ApproverMissing _ -> Nothing
    SessionsUnread _ _ -> Nothing
    GitHubUnread _ _ -> Nothing

-- | The PR an item is about, if it is about one.
prIn :: Item -> Maybe Url
prIn = \case
    PullItem row _ _ -> Just row.url
    SlowCheck row _ _ -> Just row.url
    PrNotFound url -> Just url
    QuestionItem _ _ -> Nothing
    AgentItem {} -> Nothing
    UnmovedItem _ -> Nothing
    LostLead {} -> Nothing
    QuietLead _ _ -> Nothing
    OverItem {} -> Nothing
    ErroredItem {} -> Nothing
    QuietItem {} -> Nothing
    RoadmapItem _ pr _ -> pr
    MainRed _ _ -> Nothing
    ApproverMissing _ -> Nothing
    SessionsUnread _ _ -> Nothing
    GitHubUnread _ _ -> Nothing

-- | The wake of a roadmap item, if it is one.
wakeIn :: Item -> Maybe Wake
wakeIn = \case
    RoadmapItem due _ _ -> Just due
    QuestionItem _ _ -> Nothing
    AgentItem {} -> Nothing
    UnmovedItem _ -> Nothing
    LostLead {} -> Nothing
    QuietLead _ _ -> Nothing
    OverItem {} -> Nothing
    ErroredItem {} -> Nothing
    QuietItem {} -> Nothing
    PullItem {} -> Nothing
    SlowCheck {} -> Nothing
    MainRed _ _ -> Nothing
    PrNotFound _ -> Nothing
    ApproverMissing _ -> Nothing
    SessionsUnread _ _ -> Nothing
    GitHubUnread _ _ -> Nothing

rowOf :: PullRead -> Sha -> PullState -> PullRow
rowOf pull head' state =
    PullRow
        { state
        , root = rootOf pull.owner
        , session = (.session) <$> leadOf pull.owner.logged
        , ending = endingOf pull.owner.state
        , url = pull.url
        , head = head'
        , going = heldSince (isActive . (.state)) pull.owner
        }

lostAfter, untoldAfter, unmovedAfter, blindAfter :: NominalDiffTime
lostAfter = 5 * 60
untoldAfter = 5 * 60
unmovedAfter = 15 * 60
blindAfter = 30 * 60

-- | How long an agent rests before it is quiet: once its own wake did not help, else at all.
wokenAfter, quietAfter :: NominalDiffTime
wokenAfter = 5 * 60
quietAfter = 45 * 60

slowAfter, stoppedFor :: NominalDiffTime
slowAfter = 60 * 60
stoppedFor = 24 * 60 * 60

-- | What these sessions show, or this when there is none.
presenceOf :: Presence -> [LiveSession] -> Presence
presenceOf whenGone = maybe whenGone among . NonEmpty.nonEmpty
  where
    among found
        | any (isBusy . (.activity)) found = AtWork
        | otherwise = Idle (maximum (NonEmpty.map (.since) found))

-- | Whether it works, or is at a dialog.
isBusy :: Activity -> Bool
isBusy = \case
    Resting -> False
    Asking _ -> False
    AtDialog _ -> True
    Working _ -> True

-- | Whether none of its sessions is, or may be, at work.
isRested :: Presence -> Bool
isRested = \case
    NotSeen -> True
    Unsure -> False
    AtWork -> False
    Idle _ -> True

isThere :: Presence -> Bool
isThere = \case
    NotSeen -> False
    Unsure -> False
    AtWork -> True
    Idle _ -> True

data Phase
    = MergedPhase UTCTime
    | ClosedPhase
    | -- | Open, and a required check has no result yet.
      ChecksOpen
    | StillOpen
    deriving stock (Eq)

phaseOf :: PullState -> Phase
phaseOf = \case
    Merged at -> MergedPhase at
    Closed -> ClosedPhase
    ChecksRunning -> ChecksOpen
    CheckMissing _ -> ChecksOpen
    OtherBase _ -> StillOpen
    Draft -> StillOpen
    Conflicting -> StillOpen
    Red _ -> StillOpen
    ChangesRequested _ -> StillOpen
    Commented _ -> StillOpen
    Ready -> StillOpen
    Blocked _ -> StillOpen
    Held _ -> StillOpen
    Approved _ _ -> StillOpen

closedByChief :: Lineage -> Bool
closedByChief root =
    any (endClosedIn root.logged . (.session)) (leadOf root.logged)
        || case State.standingOf root.state of
            RunStopped stop -> stop.reason == ClosedByChief
            RunActive -> False
            RunFinished -> False

-- | What a lost lead is keyed by: another lead, or a run that went on again, is another cause.
lostSince :: Lineage -> Maybe Natural
lostSince root = max (heldSince (isActive . (.state)) root) <$> leadBegan root

{- | What a run over is keyed by. A finished one is there for its open session, so
another start is another cause, but not for one there for the questions it left:
those are its cause.
-}
settlesSince :: OverRun -> Lineage -> Natural
settlesSince over root = case (over.ending, over.asks) of
    (EndFinished, []) -> maybe id max (leadBegan root) ended
    (EndFinished, _ : _) -> ended
    (EndStopped _, _) -> ended
  where
    ended = heldSince (endedAlike . (.state)) root
    endedAlike state =
        endingOf state == Just over.ending && case over.ending of
            EndFinished -> map (.qid) (leftAsked state) == map (.qid) over.asks
            EndStopped _ -> True

{- | The newest failure since the run did anything that is no retry: a turn the
run's own wake started after a failure, and that failed too, is one.

Known gaps: a later turn that went well but logged nothing does not show, so the
failure stays until chief acts on it. After a wake it hides the next failure too.
-}
errored :: Lineage -> [Item]
errored root = toList . fst . foldl' next (Nothing, False) $ since
  where
    since = NonEmpty.filter ((> lastActivity root.logged) . (.ts)) root.logged
    -- The failure that counts so far, and whether a wake came after the last one.
    next (failure, woken) line = case line.event of
        Observed (WakeChecked (Woke _) _) -> (failure, True)
        Observed (WakeChecked (Slept _) _) -> (failure, woken)
        Observed (AgentErrored Main kind detail) ->
            let new = Just (ErroredItem (rootOf root) line.seq kind detail)
             in (if woken then failure <|> new else new, False)
        _ -> (failure, woken)

-- * What to do about it

data Kind
    = Question
    | AskedInText
    | -- | The same, by an agent chief may tell to log it.
      AskedUnlogged
    | Dialog
    | AnswerUnused
    | LostLaunched
    | LostOther
    | LostQuiet
    | RunStoppedEarly
    | TurnFailed
    | QuietUnasked
    | QuietAgent
    | QuietSixHours
    | RunDone
    | PrRed
    | PrConflict
    | PrCheckSlow
    | PrWords
    | PrReviewless
    | PrBlocked
    | PrBehind
    | PrMissing
    | PrApproved
    | PrMergedUntold
    | MainBroken
    | NoApproverSet
    | SessionsBlind
    | GitHubBlind
    | RoadmapWaits
    | AgentAtWork
    | PrWaiting
    deriving stock (Bounded, Enum, Eq, Ord, Show)

kindOf :: Item -> Kind
kindOf = \case
    QuestionItem _ _ -> Question
    AgentItem _ agent mayLog -> case agent.activity of
        Asking _ -> if mayLog then AskedUnlogged else AskedInText
        AtDialog _ -> Dialog
        Resting -> AgentAtWork
        Working _ -> AgentAtWork
    UnmovedItem _ -> AnswerUnused
    LostLead _ _ may -> case may of
        OnChiefsWord -> LostLaunched
        OnUsersWord -> LostOther
        -- A chief launches nothing that no lead resumes.
        NoRevive -> LostOther
    QuietLead _ _ -> LostQuiet
    OverItem over _ _ _ -> case over.ending of
        EndFinished -> RunDone
        EndStopped _ -> RunStoppedEarly
    ErroredItem {} -> TurnFailed
    QuietItem _ _ silence _ _ _ -> case silence of
        NoPlanQuestion -> QuietUnasked
        Still -> QuietAgent
        StillSixHours _ -> QuietSixHours
    PullItem row _ _ -> case row.state of
        Merged _ -> PrMergedUntold
        Closed -> PrWaiting
        OtherBase _ -> PrWaiting
        Draft -> PrWaiting
        ChecksRunning -> PrWaiting
        CheckMissing _ -> PrWaiting
        Held _ -> PrWaiting
        Conflicting -> PrConflict
        Red _ -> PrRed
        ChangesRequested _ -> PrWords
        Commented _ -> PrWords
        Ready -> PrReviewless
        Blocked BehindMain -> PrBehind
        Blocked ByRule -> PrBlocked
        Approved _ _ -> PrApproved
    SlowCheck {} -> PrCheckSlow
    MainRed _ _ -> MainBroken
    PrNotFound _ -> PrMissing
    ApproverMissing _ -> NoApproverSet
    SessionsUnread _ _ -> SessionsBlind
    GitHubUnread _ _ -> GitHubBlind
    RoadmapItem {} -> RoadmapWaits

-- | What it is, in chief's words.
kindText :: Kind -> Text
kindText = fst . described

data Todo
    = AnswerOrShow
    | -- | However often it was printed: in the autonomous mode no question is the user's.
      AnswerInMode
    | ShowUser
    | TellAgain
    | Revive
    | ArchiveDead
    | SolveAndTell
    | Archive
    | TellAgent
    | TellToAsk
    | FindCause
    | MayStop
    | StartFix
    | Merge
    | -- | Never becomes 'ShowUser'.
      NextStep
    | -- | Never wakes chief.
      LeaveAlone
    deriving stock (Bounded, Enum, Eq, Ord, Show)

-- | What chief does about an item of this kind, until it was printed 'printsForChief' times for nothing.
actOf :: Kind -> Todo
actOf = snd . described

described :: Kind -> (Text, Todo)
described = \case
    Question -> ("an agent asks a question", AnswerOrShow)
    AskedInText -> ("an agent asks in its last text", ShowUser)
    AskedUnlogged -> ("an agent you started asks only in its last text", TellToAsk)
    Dialog -> ("an agent waits at a dialog", ShowUser)
    AnswerUnused -> ("an agent did not use its answer", TellAgain)
    LostLaunched -> ("the session of an agent you started is gone", Revive)
    LostOther -> ("the session of an agent you did not start is gone", ShowUser)
    LostQuiet -> ("agents gone and quiet for " <> graceText, ArchiveDead)
    RunStoppedEarly -> ("an agent stopped before it was done", Archive)
    TurnFailed -> ("an agent's last turn failed", SolveAndTell)
    QuietUnasked -> ("an agent rests at its plan's confirm and asked nothing", TellToAsk)
    QuietAgent -> ("an agent went quiet", FindCause)
    QuietSixHours -> ("an agent is quiet for " <> spanText hungAfter, MayStop)
    RunDone -> ("an agent is done", Archive)
    PrRed -> ("a check of a PR failed", TellAgent)
    PrConflict -> ("a PR has a conflict", TellAgent)
    PrCheckSlow -> ("a check of a PR has no result after " <> spanText slowAfter, TellAgent)
    PrWords -> ("the user wrote on a PR", TellAgent)
    PrReviewless -> ("a PR is ready for review", ShowUser)
    PrBlocked -> ("GitHub blocks the merge of an approved PR", ShowUser)
    PrBehind -> ("an approved PR is behind main", TellAgent)
    PrMissing -> ("GitHub does not show a PR", ShowUser)
    PrApproved -> ("a PR is approved", Merge)
    PrMergedUntold -> ("a PR is merged and its agent does not know", TellAgent)
    MainBroken -> ("the main branch is red", StartFix)
    NoApproverSet -> ("nobody is set to approve PRs", ShowUser)
    SessionsBlind -> ("the sessions cannot all be read", ShowUser)
    GitHubBlind -> ("GitHub gives no answer", ShowUser)
    RoadmapWaits -> ("a roadmap item waits for you", NextStep)
    AgentAtWork -> ("an agent works or rests", LeaveAlone)
    PrWaiting -> ("a PR is closed, a draft, held or has checks running", LeaveAlone)

todoText :: Todo -> Text
todoText = \case
    AnswerOrShow ->
        "answer it " <> mayAnswer <> ", else show the user"
    AnswerInMode -> "answer it"
    ShowUser -> "show the user, then `chief seen <handle>`"
    TellAgain -> "tell the agent again"
    Revive -> "revive it"
    ArchiveDead -> "chief archive --dead"
    SolveAndTell -> "solve it and tell the agent, or show the user"
    Archive -> "archive it"
    TellAgent ->
        "tell the agent, or if it is gone or done, revive it or start a round as the item says"
    TellToAsk -> "tell it to ask the user with `state ask`"
    FindCause -> "find the cause, then send one message on how to go on"
    MayStop -> "find the cause and tell the agent, or stop and archive it as the item says"
    StartFix -> "tell the agent that broke it, or start a fix"
    Merge -> "merge it"
    NextStep -> "do the next step the item names, or park it"
    LeaveAlone -> "nothing"

-- | When chief may answer a question itself, for one it can also answer on proof.
mayAnswer :: Text
mayAnswer = "if a permission covers it, or it is small and you have proof"

-- * What is open

-- | What makes it the same item, hashed.
keyOf :: Item -> ItemKey
keyOf = ItemKey . digestOf . textsOf

-- | The item as chief's log keeps it once a watch printed it.
shownAs :: Item -> Shown
shownAs item =
    Shown
        { item = keyOf item
        , about = textsOf item
        , run = (.run) <$> rootIn item
        , pr = prIn item
        }

{- | What makes it the same item, its kind first. Stored for good, by their
digest too: a change to one opens every item of its kind again. A cause that
ended and began again gives other texts, so no act on the old item hides it.

Known gap: what comes back on the same head of a PR or a main branch, as a check
that fails again, a conflict or a wait for a review, and an approver unset again
are the same item: GitHub and the setting tell no time of it.
-}
textsOf :: Item -> [Text]
textsOf item = case item of
    QuestionItem open _ -> questionTexts open.root.run open.question.qid open.line
    AgentItem root agent _ -> case agent.activity of
        Asking line -> "asked_in_text" : ofAgent root agent line
        AtDialog dialog -> "dialog" : ofAgent root agent dialog
        Resting -> "agent_at_work" : ofAgent root agent ""
        Working _ -> "agent_at_work" : ofAgent root agent ""
    UnmovedItem answer ->
        [ "answer_unused"
        , ofRun answer.root
        , tshow answer.line
        , tshow answer.unusedSince
        ]
    -- One item, however old it gets.
    LostLead root line _ -> lostLead root line
    QuietLead root line -> lostLead root line
    OverItem over line _ _ -> case over.ending of
        EndFinished -> ["done", ofRun over.root, tshow line]
        EndStopped _ -> ["stopped", ofRun over.root, tshow line]
    ErroredItem root line _ _ -> ["turn_failed", ofRun root, tshow line]
    QuietItem root _ silence progress _ _ ->
        "quiet" : ofRun root : case silence of
            NoPlanQuestion -> [timeText progress]
            -- Known gap: a later rest is the same item if no turn between logged
            -- anything. Keyed on when it began, it would open again at every own wake.
            Still -> [timeText progress]
            StillSixHours since -> [timeText since, "6h"]
    PullItem row _ _ -> case row.state of
        Merged _ -> ["pr_merged", ofPr row.url, tshow row.going]
        Closed -> "pr_waiting" : atHead row
        OtherBase _ -> "pr_waiting" : atHead row
        Draft -> "pr_waiting" : atHead row
        ChecksRunning -> "pr_waiting" : atHead row
        CheckMissing _ -> "pr_waiting" : atHead row
        Held _ -> "pr_waiting" : atHead row
        Conflicting -> "pr_conflict" : atHead row
        Red _ -> "pr_red" : atHead row
        ChangesRequested at -> "pr_words" : atHead row <> ["changes", timeText at]
        Commented at -> "pr_words" : atHead row <> ["comment", timeText at]
        Ready -> "pr_ready" : atHead row
        Blocked BehindMain -> "pr_blocked" : atHead row <> ["behind"]
        Blocked ByRule -> "pr_blocked" : atHead row <> ["rule"]
        Approved approval said ->
            "pr_approved"
                : atHead row <> [timeText (foldr (max . lastTouched) approval.at said)]
    SlowCheck row _ _ -> "pr_check_slow" : atHead row
    MainRed repo head' -> ["main_red", Text.toCaseFold (repoText repo), shaText head']
    PrNotFound url -> ["pr_missing", ofPr url]
    ApproverMissing why -> case why of
        NotNamed -> ["no_approver", "not_named"]
        NotOneLogin -> ["no_approver", "not_one_login"]
        IsTheAgent -> ["no_approver", "is_the_agent"]
    SessionsUnread now _ -> ["sessions_blind", tshow (utctDay now)]
    GitHubUnread now _ -> ["github_blind", tshow (utctDay now)]
    RoadmapItem due _ _ -> NonEmpty.toList (wakeKey due)
  where
    lostLead root line = ["lost", ofRun root, tshow line]
    ofRun root = runIdText root.run
    -- One PR or repository, whatever the case it is written in.
    ofPr url = Text.toCaseFold (urlText url)
    atHead row = [ofPr row.url, shaText row.head]
    -- With no time recorded, the words tell one wait from the next.
    ofAgent root agent words' = [ofRun root, sessionText agent.session, maybe words' timeText agent.since]

questionTexts :: RunId -> QId -> Natural -> [Text]
questionTexts run qid line = ["question", runIdText run, qidText qid, tshow line]

-- | The items of an answer just logged in this root run: its question, and the answer its agent did not use yet.
answerKeys :: QId -> Lineage -> ([ItemKey], [ItemKey])
answerKeys qid root =
    ( [ItemKey (digestOf (questionTexts root.state.run qid (openedAt root qid)))]
    , [ keyOf (UnmovedItem answer) | answer <- unmoved root, answer.question.qid == qid
      ]
    )

-- | The item of a PR as read.
pullKeys :: PullRead -> [ItemKey]
pullKeys pull =
    [ keyOf (PullItem (rowOf pull head' state) NotSeen NoRevive)
    | Found head' state <- [pull.found]
    ]

-- | The items a root run may have by its log alone: how it got over, else its lost session and its failed turn.
runKeys :: Lineage -> [ItemKey]
runKeys root = map keyOf $ case overRun (const False) root of
    Just over -> [OverItem over (settlesSince over root) NotSeen False]
    Nothing -> lostIn root <> errored root

{- | The item of the lost session this new one was started for. The new one may
have claimed the run by now, which makes another cause: the run is read as it was
before the new one's first line.
-}
revivedKeys :: SessionId -> Lineage -> [ItemKey]
revivedKeys session root =
    map keyOf . foldMap (lostIn . asPast) . find isBefore . history $ root
  where
    isBefore = all ((/= Just session) . (.session)) . (.logged)
    asPast before =
        Lineage {logged = before.logged, state = before.state, children = root.children}

lostIn :: Lineage -> [Item]
lostIn root = [LostLead (rootOf root) line NoRevive | Just line <- [lostSince root]]

-- | Why a handle names no one item: the items it may mean.
data Unresolved
    = -- | None it starts: those shown that the newest act did not settle for good.
      Unknown [ItemKey]
    | Ambiguous (NonEmpty ItemKey)
    deriving stock (Eq, Show)

{- | The item a handle names, the start of its key being enough, among those
chief's run was shown.
-}
resolved :: [Envelope] -> Handle -> Either Unresolved ItemKey
resolved logged (Handle handle) = case filter starts (Set.toList shownKeys) of
    [key] -> Right key
    [] -> Left (Unknown (Set.toList (shownKeys `Set.difference` settled)))
    key : others -> Left (Ambiguous (key NonEmpty.:| others))
  where
    starts (ItemKey (Digest key)) = nonBlankText handle `Text.isPrefixOf` key
    shownKeys = Map.keysSet (printsOf logged)
    settled = Map.keysSet . Map.filter ((== ForGood) . fst) $ newestActs logged

-- | The lines that say a watch printed each item, the oldest first.
printsOf :: [Envelope] -> Map ItemKey (NonEmpty Envelope)
printsOf logged =
    Map.fromListWith
        (flip (<>))
        [ (key, pure line)
        | line <- logged
        , Chief (ItemsShown items) <- [line.event]
        , Shown key _ _ _ <- NonEmpty.toList items
        ]

-- | The root run a watch printed the item for: none for one about no agent.
runShownFor :: [Envelope] -> ItemKey -> Maybe RunId
runShownFor logged key =
    listToMaybe
        [ run
        | line <- reverse logged
        , Chief (ItemsShown items) <- [line.event]
        , Shown one _ (Just run) _ <- NonEmpty.toList items
        , one == key
        ]

-- | Whether a watch printed the item for this PR.
shownForPr :: [Envelope] -> Url -> ItemKey -> Bool
shownForPr logged url key =
    or
        [ prKey about == prKey url
        | line <- logged
        , Chief (ItemsShown items) <- [line.event]
        , Shown one _ _ (Just about) <- NonEmpty.toList items
        , one == key
        ]

{- | How long the newest act on each item hides it, and that act's line. It alone
decides: a lost lead revived after it was seen shows again if no session binds.
-}
newestActs :: [Envelope] -> Map ItemKey (Settling, Envelope)
newestActs logged =
    Map.fromList
        [ (key, (settles act, line))
        | line <- logged
        , Chief (Acted act) <- [line.event]
        , key <- actItems act
        ]

-- | Items chief handles with one act: one item, but for the dead runs one command closes.
data Showing = Showing {todo :: Todo, items :: NonEmpty (ItemKey, Item)}
    deriving stock (Eq, Show)

{- | What to print now, for the chief of this session with this log, in the
order of the items. One printed 'printsForChief' times before goes to the user:
chief alone does not get it done. Not so a question while the mode is on, nor a
roadmap item.
-}
openAt :: UTCTime -> SessionId -> [Envelope] -> [Item] -> [Showing]
openAt now session logged items =
    map alone others <> map together (NonEmpty.groupAllWith fst lostQuiet)
  where
    alone (todo, one) = Showing todo (pure one)
    together group = Showing (fst (NonEmpty.head group)) (snd <$> group)
    (lostQuiet, others) = partition (\(_, (_, item)) -> kindOf item == LostQuiet) (filter isDue open)
    isDue (_, (_, item)) = not (hasTimeLeft now logged item)
    open =
        [ (todoNow key item, (key, item))
        | item <- items
        , let kind = kindOf item
        , actOf kind /= LeaveAlone
        , let key = keyOf item
        , not (isHidden key item)
        ]
    isHidden key item = case wakeIn item of
        Just due -> any (isFresh due item . NonEmpty.last) (Map.lookup key prints)
        Nothing -> any (hides item) (Map.lookup key acts)
    -- A print claims a roadmap item as a take does, until the item changes.
    isFresh due item line =
        hides item (ClaimsFor claimFor, line)
            && all ((< line.seq) . (.seq)) (lastRoadmapEvent due.item logged)
    -- A roadmap item stays chief's: to park it is what gives it to the user.
    todoNow key = \case
        QuestionItem _ (ChiefInMode _ _) -> AnswerInMode
        item
            | printed key >= printsForChief && kindOf item /= RoadmapWaits -> ShowUser
            | otherwise -> actOf (kindOf item)
    printed key = maybe 0 length (Map.lookup key prints)
    prints = printsOf logged
    acts = newestActs logged
    hides item (settling, line) = case settling of
        ForGood -> True
        HidesFor wait -> within wait || (agentWorks item && within hungAfter)
        ClaimsFor wait -> line.session == Just session && within wait
      where
        within wait = stillWithin now wait line

-- | The newest line of chief's log about this item of its roadmap: the item stands as it does since then.
lastRoadmapEvent :: ItemId -> [Envelope] -> Maybe Envelope
lastRoadmapEvent item logged =
    listToMaybe
        [ line
        | line <- reverse logged
        , Roadmap event <- [line.event]
        , aboutItem event == item
        ]

-- | The plans chief may confirm among these: whoever prints them reads each file.
plansIn :: [Showing] -> [AbsPath]
plansIn showings =
    [ path
    | showing <- showings
    , (_, QuestionItem _ answerer) <- NonEmpty.toList showing.items
    , Just path <- [planOf answerer]
    ]
  where
    planOf = \case
        ChiefOnPlan path -> Just path
        ChiefInMode _ plan -> plan
        ChiefOnProof -> Nothing
        ChiefOnPermission -> Nothing
        UserAlone -> Nothing

-- | How many times a watch prints an item for chief to act on, before it is for the user.
printsForChief :: Int
printsForChief = 2

{- | Whether an agent quiet for 'hungAfter' still has some of the time chief's
message gave it, so chief may not stop it yet. The first message since its last
progress counts: a later one, such as news of a merge, would hide a hung agent
for longer. One chief may archive now waits for nothing.
-}
hasTimeLeft :: UTCTime -> [Envelope] -> Item -> Bool
hasTimeLeft now logged item =
    or
        [ stillWithin now hungAfter told
        | QuietItem root _ (StillSixHours _) progress _ False <- [item]
        , Just told <- [find (isToldSince root.run progress) logged]
        ]
  where
    isToldSince run progress line =
        line.ts >= progress
            && or [toldLeadOf event == Just run | Chief event <- [line.event]]

-- | The run whose lead the event says chief sent a message to.
toldLeadOf :: ChiefEvent -> Maybe RunId
toldLeadOf = \case
    ItemsShown _ -> Nothing
    Acted act -> case act of
        Chief.Marked _ _ -> Nothing
        Chief.Did deed _ -> case deed of
            Chief.Told receiver _ -> case receiver of
                Chief.LeadOf run _ -> Just run
                Chief.SentTo _ -> Nothing
            Chief.Answered _ -> Nothing
            Chief.Merged {} -> Nothing
            Chief.Archived _ _ -> Nothing
            Chief.Revived _ _ -> Nothing
            Chief.IssueClosed _ -> Nothing

-- | Whether the agent to act on it works now, or may: one told is left alone until it rests, or hangs.
agentWorks :: Item -> Bool
agentWorks = \case
    PullItem _ seen _ -> mayWork seen
    SlowCheck _ seen _ -> mayWork seen
    OverItem _ _ seen _ -> mayWork seen
    QuietItem _ _ _ _ seen _ -> mayWork seen
    QuestionItem _ _ -> False
    AgentItem {} -> False
    UnmovedItem _ -> False
    LostLead {} -> False
    QuietLead _ _ -> False
    ErroredItem {} -> False
    RoadmapItem {} -> False
    MainRed _ _ -> False
    PrNotFound _ -> False
    ApproverMissing _ -> False
    SessionsUnread _ _ -> False
    GitHubUnread _ _ -> False
  where
    mayWork = \case
        AtWork -> True
        Unsure -> True
        NotSeen -> False
        Idle _ -> False
