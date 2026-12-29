{- | The start of an agent's session for chief (@state chief start@), decided
from plain facts: whether it may start and where, the prompt it starts with,
and the one JSON object the launcher acts on. The shell reads the facts and
places the worktree; the launcher starts the session.
-}
module Processes.Chief.Logic.ChiefStart (
    Starting (..),
    Case (..),
    Building (..),
    buildingEvent,
    buildingOf,
    startingJson,
    Ask (..),
    NewAgent (..),
    Round (..),
    ItemStart (..),
    Role (..),
    roleName,
    Lead,
    leadOf,
    chiefWorktree,
    BranchFound (..),
    Launched (..),
    Placing (..),
    NewRefusal (..),
    placeNew,
    leftoverAt,
    maybeLive,
    launchedTo,
    PullRequest (..),
    PrState (..),
    prQuery,
    parsePullRequest,
    RoundRefusal (..),
    ofRepository,
    RoundBranches (..),
    takesRound,
    notHeld,
    AtPath (..),
    RoundPlacing (..),
    placeRound,
    Revive (..),
    Revival (..),
    RevivedFrom (..),
    ReviveRefusal (..),
    revivable,
    revivedFlow,
    unchangedSince,
    reviveRepo,
    dropsHolder,
    Prompt,
    promptText,
    PromptTooLong (..),
    maxPromptBytes,
    bounded,
    usersWords,
    newPrompt,
    itemPrompt,
    roundPrompt,
    revivePrompt,
) where

import Control.Applicative ((<|>))
import Data.Aeson (Value, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList, traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (listToMaybe, maybeToList)
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Engine.Run.Stored.Child (Stop (..), StopCause (..), StopReason)
import Engine.Run.Stored.Event (AgentLaunch (..), Start (..))
import Engine.Run.Stored.Principal (Parent (..), Principal (..))
import Facts.Review.Api (repoNamed)
import Facts.Roadmap.Api (RoadmapEvent (ItemBuilding))
import Facts.Workgraph.Api (OpenEpic (..))
import Facts.Workgraph.Logic.Epic qualified as Epic (Epic (..))
import Processes.Chief.Data.Stored.Event (Handle, ItemKey (..))
import Processes.Chief.Logic.Lineage (
    HeldPr (..),
    Lineage (..),
    everyRun,
    heldAcross,
    leaderOf,
 )
import Processes.Chief.Logic.Lineage qualified as Lineage (unread)
import Processes.Chief.Logic.Waiting (repoOf)
import Processes.Handover.Data.Stored.SelfResume qualified as SelfResume
import Processes.Handover.Logic.Relay (Title, engineerDir, titleText)
import Processes.Hooks.Logic.Hook (flowSkill, leadSkillName, resumePrompt)
import Run.Caller (OwnRun (..))
import Run.Claim (Claim (..), latestClaim)
import Run.Event (Envelope (..), Event (Roadmap, SelfResumed), placeOf)
import Run.Fold qualified as Fold
import Run.Lifecycle (Standing (..))
import Run.Place (claudeWorktreeIn)
import Run.State (RunState (..), standingOf)
import Run.State qualified as State
import Shared.Github.GraphQl (GraphQl (..), Variable (..), repoVariables)
import Shared.Stored.Artifact (AbsPath, absPathText)
import Shared.Stored.FlowName (LedFlow (..), fixedFuel, ledFlow)
import Shared.Stored.Fuel (Fuel, fuelName)
import Shared.Stored.Id (
    Digest (..),
    EventRef,
    RunId,
    SessionId (..),
    eventRefText,
    runIdText,
    sessionText,
 )
import Shared.Stored.ItemId (ItemId, itemIdText)
import Shared.Stored.StepArtifact (
    Branch (..),
    NonBlank,
    PrAddress (..),
    Repo,
    RunFlow (..),
    Sha,
    Url,
    branchSlug,
    branchText,
    named,
    nonBlankText,
    prAddress,
    repoText,
    sameRepo,
    shellWord,
    urlText,
 )
import Shared.Stored.Text (Verbatim, knownVerbatim, verbatimText)

-- | A session the launcher may start, its worktree placed and locked.
data Starting = Starting
    { session :: SessionId
    -- ^ The id the session gets.
    , title :: Title
    , worktree :: AbsPath
    , prompt :: Prompt
    , dead :: [SessionId]
    -- ^ The sessions that may still hold the work: the launcher starts nothing unless each is over.
    , item :: Maybe ItemKey
    -- ^ The item of chief's inbox it is for, logged as acted on once the session runs.
    , kind :: Case
    }
    deriving stock (Eq, Show)

-- | What the launcher does for the start beside starting it.
data Case
    = -- | A new session on this branch of the repository, which the launcher records as launched.
      Launch Repo Branch (Maybe Building)
    | {- | A new session that takes this run over. The run logs it itself, and
      the launcher waits until each of these tmux sessions, the run's
      successors that never took it over, is gone.
      -}
      TakesOver RunId [NonBlank]
    deriving stock (Eq, Show)

-- | The roadmap item a new session builds, and the items whose branches it builds on.
data Building = Building {item :: ItemId, bases :: Set ItemId}
    deriving stock (Eq, Show)

buildingEvent :: SessionId -> Building -> Event
buildingEvent session building = Roadmap (ItemBuilding building.item session building.bases)

-- | What these events say the session was launched to build, if it is an item.
buildingOf :: SessionId -> [Event] -> Maybe Building
buildingOf session logged =
    listToMaybe
        [ Building item bases
        | Roadmap (ItemBuilding item by bases) <- logged
        , by == session
        ]

-- | The start as the launcher reads it (@backends/claude-code/chief/chief.sh@), every key always there.
startingJson :: Starting -> Value
startingJson start =
    object
        [ "session" .= sessionText start.session
        , "title" .= nonBlankText (titleText start.title)
        , "worktree" .= absPathText start.worktree
        , "prompt" .= promptText start.prompt
        , "dead" .= map sessionText start.dead
        , "tmux_gone" .= tmuxGone
        , "item" .= ((\(ItemKey (Digest key)) -> key) <$> start.item)
        , "case" .= caseJson
        ]
  where
    (tmuxGone, caseJson) = case start.kind of
        Launch repo branch building ->
            ( []
            , object
                [ "kind" .= ("launch" :: Text)
                , "repo" .= repoText repo
                , "branch" .= branchText branch
                , "roadmap" .= (buildingJson <$> building)
                ]
            )
        TakesOver run successors ->
            ( map nonBlankText successors
            , object ["kind" .= ("revive" :: Text), "run" .= runIdText run]
            )
    buildingJson building =
        object
            [ "item" .= itemIdText building.item
            , "bases" .= map itemIdText (toList building.bases)
            ]

-- | What chief says of every agent it starts for work.
data Ask = Ask
    { dir :: AbsPath
    -- ^ A directory of the repository it works in.
    , title :: Title
    , brief :: EventRef
    , goal :: Verbatim
    }
    deriving stock (Eq, Show)

-- | A new agent, as typed and parsed, its branch names not yet checked by git.
data NewAgent = NewAgent {ask :: Ask, base :: Text, branch :: Text, lead :: Lead}
    deriving stock (Eq, Show)

-- | An engineer's round on a PR, and the Fuel its run is given, if any. No other lead takes a round.
data Round = Round
    { ask :: Ask
    , pr :: PrAddress
    , fuel :: Maybe Fuel
    , item :: Maybe Handle
    -- ^ The item it is for.
    }
    deriving stock (Eq, Show)

-- | A start on an item of the roadmap, by its name as typed: its brief, role and PR are the item's own.
data ItemStart = ItemStart {item :: Text, dir :: AbsPath, fuel :: Fuel}
    deriving stock (Eq, Show)

-- | A lead chief starts for the user.
data Role = EngineerRole | TenXRole | ArchitectRole
    deriving stock (Eq, Show, Enum, Bounded)

roleFlow :: Role -> LedFlow
roleFlow = \case
    EngineerRole -> Engineer
    TenXRole -> TenX
    ArchitectRole -> Architect

-- | The role by its lead skill's name.
roleName :: Role -> Text
roleName = leadSkillName . flowSkill . roleFlow

-- | A role and the Fuel its run is given, if any. Built by 'leadOf' alone.
data Lead = Lead Role (Maybe Fuel)
    deriving stock (Eq, Show)

-- | The role at this Fuel; or the Fuel its flow is fixed at, which takes no other.
leadOf :: Role -> Maybe Fuel -> Either Fuel Lead
leadOf role fuel = case (fuel, roleFuel role) of
    (Just _, Just fixed) -> Left fixed
    _ -> Right (Lead role fuel)

-- | The Fuel the role's flow is fixed at, if it is.
roleFuel :: Role -> Maybe Fuel
roleFuel = fixedFuel . ledFlow . roleFlow

-- | Where a branch's worktree goes, under the repository's main checkout.
chiefWorktree :: FilePath -> Branch -> FilePath
chiefWorktree mainCheckout branch =
    claudeWorktreeIn mainCheckout . Text.unpack $ "chief-" <> branchSlug branch

-- | Where git finds a branch.
data BranchFound
    = InMainCheckout AbsPath
    | -- | Checked out in the worktree at this path, whose directory is there.
      StandingAt AbsPath
    | -- | The same, but the directory is gone and only git's record is left.
      GoneAt AbsPath
    | -- | Here or on origin, in no worktree.
      InNoWorktree
    | -- | Neither here nor on origin.
      NoBranch
    deriving stock (Eq, Show)

-- | An agent chief launched before, and the run it started for itself.
data Launched = Launched {launch :: AgentLaunch, own :: OwnRun}
    deriving stock (Eq, Show)

-- | How a new agent's worktree comes to be.
data Placing
    = CutsBranch
    | -- | An earlier start left it and no run started there, so a retry goes on with it.
      ReusesLeftover
    deriving stock (Eq, Show)

data NewRefusal
    = -- | The branch exists, here or on origin, in no worktree.
      BranchTaken
    | -- | The branch is checked out in the worktree at this path.
      BranchHeld AbsPath
    | -- | Something is at the path, or git records a worktree there.
      PathTaken
    | -- | The worktree is an earlier start's, and this run started there.
      RunStartedThere RunId
    | -- | The same, but the run of this session does not read, so one may have started.
      MaybeStartedThere SessionId
    | -- | The worktree is an earlier start's, but not at the tip of this base.
      NotAtBase Branch
    deriving stock (Eq, Show)

{- | How a new agent's branch gets its worktree at this path, by where the
branch is, what is at the path, the run last placed there and the earlier
launches on the branch. An architect's or a 10x's run may be
placed elsewhere, so only its launch tells of it.
-}
placeNew ::
    AbsPath ->
    BranchFound ->
    AtPath ->
    Maybe RunId ->
    [Launched] ->
    Either NewRefusal Placing
placeNew path found there placed earlier = case found of
    NoBranch -> case there of
        Free -> Right CutsBranch
        -- git refuses it only after it made the branch, which would refuse every retry.
        Recorded -> Left PathTaken
        Occupied -> Left PathTaken
    InNoWorktree -> Left BranchTaken
    StandingAt at
        | at == path -> leftover
        | otherwise -> Left (BranchHeld at)
    GoneAt at -> Left (BranchHeld at)
    InMainCheckout at -> Left (BranchHeld at)
  where
    leftover = case (maybeToList placed <> started, unread) of
        (run : _, _) -> Left (RunStartedThere run)
        ([], session : _) -> Left (MaybeStartedThere session)
        ([], []) -> Right ReusesLeftover
    started = [run | Launched {own = OwnRun run} <- earlier]
    unread = [launch.session | Launched {launch, own = OwnRunUnread} <- earlier]

{- | Whether a leftover whose HEAD is at this commit is what a new start would
cut from the base, whose tip on origin comes first. One that is not may be
from another base, or hold work.
-}
leftoverAt :: Branch -> Sha -> Maybe Sha -> Either NewRefusal ()
leftoverAt base tip at
    | at == Just tip = Right ()
    | otherwise = Left (NotAtBase base)

{- | The sessions that may still go on with the work they were launched for:
each that shows no run of its own yet, or whose runs do not read.
-}
maybeLive :: [Launched] -> [SessionId]
maybeLive earlier = [launch.session | Launched {launch, own} <- earlier, open own]
  where
    open = \case
        OwnRun _ -> False
        NoOwnRun -> True
        OwnRunUnread -> True

-- | Whether the agent was launched on this branch of this repository.
launchedTo :: Repo -> Branch -> AgentLaunch -> Bool
launchedTo repo branch launch = sameRepo repo launch.repo && launch.branch == branch

-- | What a round needs to know of its PR, as GitHub tells it.
data PullRequest = PullRequest
    { state :: PrState
    , head :: Branch
    , base :: Branch
    , headRepo :: Maybe Repo
    -- ^ None once the fork it came from is deleted.
    }
    deriving stock (Eq, Show)

data PrState = OpenPr | ClosedPr | MergedPr
    deriving stock (Eq, Show)

-- | 'PullRequest' of this PR. @gh pr view@ names no head repository on a PR of its own.
prQuery :: PrAddress -> GraphQl
prQuery pr =
    GraphQl
        { document =
            Text.unlines
                [ "query RoundPr($owner: String!, $name: String!, $number: Int!) {"
                , "  repository(owner: $owner, name: $name) {"
                , "    pullRequest(number: $number) {"
                , "      state headRefName baseRefName headRepository { nameWithOwner }"
                , "    }"
                , "  }"
                , "}"
                ]
        , variables = repoVariables pr.repo <> [("number", IntVariable pr.number)]
        }

{- | 'prQuery''s reply: 'Nothing' for a PR, or a repository, GitHub does not
show, which it says by a null beside its errors. Another shape is 'Left'.
-}
parsePullRequest :: Value -> Either String (Maybe PullRequest)
parsePullRequest = parseEither . withObject "reply" $ \reply -> do
    repository <- reply .: "data" >>= (.:? "repository")
    shown <- maybe (pure Nothing) (.:? "pullRequest") repository
    traverse pullRequest shown
  where
    pullRequest :: Value -> Parser PullRequest
    pullRequest = withObject "pull request" $ \pr ->
        PullRequest
            <$> (pr .: "state" >>= named "pull request state" prState)
            <*> (Branch <$> pr .: "headRefName")
            <*> (Branch <$> pr .: "baseRefName")
            <*> ( pr .:? "headRepository"
                    >>= traverse (withObject "repository" repoNamed)
                )
    prState = \case
        "OPEN" -> Just OpenPr
        "CLOSED" -> Just ClosedPr
        "MERGED" -> Just MergedPr
        _ -> Nothing

data RoundRefusal
    = -- | The PR is of another repository than this one.
      PrElsewhere Repo
    | NoSuchPr
    | PrIsClosed
    | PrIsMerged
    | -- | Its head is in this other repository, or in one that is gone.
      HeadElsewhere (Maybe Repo)
    | {- | This root run is not over and has the PR, itself or by a child run:
      it logged it, has its head open as an epic, or works in its head's worktree.
      -}
      HeldByRun RunId
    | -- | This root run is not over, and this child run of it does not read, so it may have the PR.
      MaybeHeldBy RunId RunId
    | -- | The head is checked out in the main checkout, at this path.
      InMain AbsPath
    | -- | Neither this clone nor its origin has the head.
      HeadMissing
    | PlaceTaken
    deriving stock (Eq, Show)

-- | Whether the PR is of this repository, which its URL alone tells.
ofRepository :: Repo -> PrAddress -> Either RoundRefusal ()
ofRepository repo pr
    | sameRepo repo pr.repo = Right ()
    | otherwise = Left (PrElsewhere repo)

-- | The PR's head, which the round works on, and the base it merges into.
data RoundBranches = RoundBranches {head :: Branch, base :: Branch}
    deriving stock (Eq, Show)

-- | The branches of a PR that takes a round: open, its head in this repository.
takesRound :: Repo -> Maybe PullRequest -> Either RoundRefusal RoundBranches
takesRound repo = \case
    Nothing -> Left NoSuchPr
    Just pr -> case (pr.state, pr.headRepo) of
        (ClosedPr, _) -> Left PrIsClosed
        (MergedPr, _) -> Left PrIsMerged
        (OpenPr, Just at) | sameRepo repo at -> Right (RoundBranches pr.head pr.base)
        (OpenPr, at) -> Left (HeadElsewhere at)

{- | Whether none of these root runs still has the PR of this head. One that holds it is
named before one that only may: an unreadable child could be on any PR of its
root's repository, or on any at all where that is unknown. A fleet run is
passed over: chief registers PRs and works on none, and the agents it launched
are roots of their own.

An open epic's draft PR is in no log ('Processes.Chief.Logic.Lineage.heldPrs'), so its branch tells.
-}
notHeld :: PrAddress -> Branch -> [Lineage] -> Either RoundRefusal ()
notHeld pr head' roots = traverse_ Left (holding <> building <> mayHold)
  where
    holding =
        [ HeldByRun root.state.run
        | (root, held) <- heldAcross atWork
        , Just at <- [prAddress held.url]
        , sameRepo pr.repo at.repo
        , pr.number == at.number
        ]
    building =
        [ HeldByRun root.state.run
        | root <- atWork
        , run <- everyRun root
        , Epic.Open epic <- toList run.state.epics
        , sameRepo pr.repo epic.repo
        , epic.branch == head'
        ]
    mayHold =
        [ MaybeHeldBy root.state.run child
        | root <- atWork
        , all (sameRepo pr.repo) (repoOf root)
        , child <- Lineage.unread root
        ]
    atWork =
        [ root
        | root <- roots
        , not (State.over root.state)
        , root.state.start.flow /= Leads Fleet
        ]

-- | What is at the path a new worktree would go to.
data AtPath
    = Free
    | -- | Nothing, but git still records a worktree there.
      Recorded
    | Occupied
    deriving stock (Eq, Show)

-- | How a round gets the worktree of its PR's head.
data RoundPlacing
    = Reuses AbsPath
    | -- | A new one at the path.
      Places
    | -- | A new one at the path, once the record of the gone one here is dropped.
      Replaces AbsPath
    deriving stock (Eq, Show)

{- | The placing, by the path a new worktree would go to, what is there, where
the head is, and the root of the active run placed in the head's standing
worktree, if one is.
-}
placeRound ::
    AbsPath ->
    AtPath ->
    BranchFound ->
    Maybe RunId ->
    Either RoundRefusal RoundPlacing
placeRound path there found working = case found of
    InMainCheckout at -> Left (InMain at)
    StandingAt at -> maybe (Right (Reuses at)) (Left . HeldByRun) working
    NoBranch -> Left HeadMissing
    InNoWorktree -> case there of
        Free -> Right Places
        Recorded -> Left PlaceTaken
        Occupied -> Left PlaceTaken
    GoneAt at -> case there of
        Free -> Right (Replaces at)
        Recorded | at == path -> Right (Replaces at)
        Recorded -> Left PlaceTaken
        Occupied -> Left PlaceTaken

-- | A revive as typed and parsed: the run, a directory of its repository, which only a gone worktree needs, and the handle of the item it is for.
data Revive = Revive {run :: RunId, dir :: Maybe AbsPath, item :: Maybe Handle}
    deriving stock (Eq, Show)

-- | What a run that may be revived says of its next session.
data Revival = Revival
    { flow :: LedFlow
    , leader :: SessionId
    -- ^ The session that leads it, which must be over first.
    , successors :: [NonBlank]
    -- ^ The tmux sessions of the successors launched since that one bound it: one may be about to.
    , from :: RevivedFrom
    , place :: (AbsPath, Maybe Repo)
    -- ^ The worktree the run is placed at, and its repo if the log names one.
    }
    deriving stock (Eq, Show)

-- | Whether the run goes on already, or chief closed it, so it must be reopened first.
data RevivedFrom = FromActive | FromClosed
    deriving stock (Eq, Show)

data ReviveRefusal
    = -- | It is the caller's own run.
      IsCallers
    | -- | This run started it, so its root is the one to revive.
      IsChildOf RunId
    | -- | It stopped for a reason given, so not by chief's close, which chief may undo.
      HasStopped (Stop StopReason)
    | HasFinished
    | -- | It is not as it was read before git did its part, so its session may live.
      ChangedMeanwhile
    | -- | It is a review, which no lead skill resumes.
      HasNoLead
    | -- | Its log names no session, so none can be checked to be over.
      LedByNone
    | -- | Its worktree is gone, and no directory of its repository was named.
      NeedsRepo
    | -- | Its worktree is gone, and neither its log nor its launch names its repository, so none can be told to be it.
      RepoUnknown
    | -- | It is of this repository, not the named directory's.
      RunElsewhere Repo
    | -- | Something that is no worktree is at its worktree's path.
      NoWorktreeThere
    | -- | This branch of it is neither here nor on origin: starting elsewhere could hide lost work.
      BranchLost Branch
    | -- | This branch of it is checked out in the worktree at this path.
      BranchHeldAt Branch AbsPath
    deriving stock (Eq, Show)

-- | Whether chief, leading the first run, may revive the run of this state and log, whatever its worktree is.
revivable ::
    RunId -> RunState -> NonEmpty Envelope -> Either ReviveRefusal Revival
revivable own state logged = case (state.start.principal, standingOf state, state.start.flow) of
    _ | state.run == own -> Left IsCallers
    (ByRole parent _ _, _, _) -> Left (IsChildOf parent.run)
    (_, RunFinished, _) -> Left HasFinished
    (_, RunActive, flow) -> led FromActive flow
    (_, RunStopped stop, flow) -> case stop.reason of
        ClosedByChief -> led FromClosed flow
        Gave reason -> Left (HasStopped (reason <$ stop))
  where
    led from ran = do
        flow <- revivedFlow ran
        leader <- maybe (Left LedByNone) Right (leaderOf logged)
        Right Revival {flow, leader, successors, from, place}
    place = placeOf state.start . fst . Fold.unvoided . toList $ logged
    claim = latestClaim logged
    successors =
        [ launch.successor.tmux
        | line <- toList logged
        , all ((line.seq >) . (.seq)) claim
        , SelfResumed (SelfResume.SuccessorLaunched launch) <- [line.event]
        ]

-- | The flow a new session leads on in a run of this one, if a lead resumes it.
revivedFlow :: RunFlow -> Either ReviveRefusal LedFlow
revivedFlow = \case
    Reviews _ _ -> Left HasNoLead
    Leads flow -> Right flow

{- | Whether the run, by its state and log read again, may still be revived as
this says: another leader or place means a session took it over since.
-}
unchangedSince ::
    RunId -> Revival -> RunState -> NonEmpty Envelope -> Either ReviveRefusal ()
unchangedSince own before state logged = do
    again <- revivable own state logged
    if again == before then Right () else Left ChangedMeanwhile

-- | Whether the named directory is of the run's repository, as its log or its launch tells it.
reviveRepo :: Maybe Repo -> Repo -> Either ReviveRefusal ()
reviveRepo known named' = case known of
    Nothing -> Left RepoUnknown
    Just repo
        | sameRepo repo named' -> Right ()
        | otherwise -> Left (RunElsewhere repo)

{- | The gone worktree whose record must go before the run's branch can be
checked out again, by where git finds the branch.
-}
dropsHolder :: Branch -> BranchFound -> Either ReviveRefusal (Maybe AbsPath)
dropsHolder branch = \case
    InMainCheckout at -> Left (BranchHeldAt branch at)
    StandingAt at -> Left (BranchHeldAt branch at)
    GoneAt at -> Right (Just at)
    InNoWorktree -> Right Nothing
    NoBranch -> Left (BranchLost branch)

-- | The first message of a started session, of at most 'maxPromptBytes'.
newtype Prompt = Prompt Text
    deriving stock (Eq, Show)

promptText :: Prompt -> Text
promptText (Prompt text) = text

-- | A prompt over 'maxPromptBytes', and its size in bytes.
newtype PromptTooLong = PromptTooLong Int
    deriving stock (Eq, Show)

-- | tmux refuses a command of about 16 KB, and the rest of it needs room too.
maxPromptBytes :: Int
maxPromptBytes = 12000

{- | A new agent's prompt. An engineer takes its @state init@ line from its
brief, so it gets the whole one: a notes dir no other run has, as it ends in
the session's first characters, and the user's words as the goal. The other
leads' skills fix that line and read the goal from the typed words. Chief's
lines come before the user's there: a first word @resume@ would take a run over.
-}
newPrompt ::
    SessionId ->
    Repo ->
    Branch ->
    Branch ->
    Lead ->
    EventRef ->
    Verbatim ->
    Either PromptTooLong Prompt
newPrompt session repo base branch (Lead role fuel) brief goal = case role of
    EngineerRole -> engineerPrompt Nothing session repo base branch fuel brief goal
    TenXRole -> typed
    ArchitectRole -> typed
  where
    typed =
        bounded $
            commandLine role base
                :| fuelLine fuel
                <> [briefLine brief]
                <> usersWords "" goal

{- | The prompt of an agent that builds a roadmap item. The given lines, what a
start says of the item's branch and PR, come right after the command line. Its
goal is a sentence of ours, so it is never called the user's words, and the
Fuel is named even where the flow fixes it.
-}
itemPrompt ::
    SessionId ->
    Repo ->
    Branch ->
    Branch ->
    Lead ->
    EventRef ->
    ItemId ->
    [Url] ->
    [Text] ->
    Either PromptTooLong Prompt
itemPrompt session repo base branch (Lead role fuel) brief item issues startLines =
    bounded $
        commandLine role base
            :| startLines
            <> fuelLine (fuel <|> roleFuel role)
            <> ["Repository: " <> repoText repo, goalLine, briefLine brief]
  where
    goal = itemGoal item issues
    goalLine = case role of
        EngineerRole -> initLine Nothing session repo branch goal
        TenXRole -> typed
        ArchitectRole -> typed
    typed = "Goal: " <> verbatimText goal

itemGoal :: ItemId -> [Url] -> Verbatim
itemGoal item issues =
    knownVerbatim $ "Build the roadmap item " <> itemIdText item <> designedIn
  where
    designedIn = case issues of
        [] -> ""
        _ -> ": " <> Text.unwords (map urlText issues)

-- | An engineer's prompt for a round on this PR, with the branches it is on.
roundPrompt ::
    SessionId ->
    Repo ->
    RoundBranches ->
    Url ->
    Maybe Fuel ->
    EventRef ->
    Verbatim ->
    Either PromptTooLong Prompt
roundPrompt session repo branches pr =
    engineerPrompt (Just pr) session repo branches.base branches.head

{- | The prompt that has a new session take the run over, as a relay's
successor gets it. A run's id is short, so it is never too long.
-}
revivePrompt :: LedFlow -> RunId -> Prompt
revivePrompt flow run = Prompt (resumePrompt flow run)

engineerPrompt ::
    Maybe Url ->
    SessionId ->
    Repo ->
    Branch ->
    Branch ->
    Maybe Fuel ->
    EventRef ->
    Verbatim ->
    Either PromptTooLong Prompt
engineerPrompt pr session repo base branch fuel brief goal =
    bounded $
        commandLine EngineerRole base
            :| fuelLine fuel
            <> ["Round on PR: " <> urlText url | url <- toList pr]
            <> [initLine pr session repo branch goal]
            <> [ "The branch here may be behind origin: pull it before you work."
               | Just _ <- [pr]
               ]
            <> [briefLine brief]

-- | An engineer's whole @state init@ line, with the PR of its round, if it is one.
initLine :: Maybe Url -> SessionId -> Repo -> Branch -> Verbatim -> Text
initLine pr (SessionId session) repo branch goal =
    Text.unwords $
        ["state init --notes", engineerDir ("-" <> Text.take 8 session) branch repo]
            <> concat [["--pr", shellWord (urlText url)] | url <- toList pr]
            <> ["--goal", shellWord (verbatimText goal)]

{- | The skill's command and the base, joined by a space: Claude Code may end a
command's name at a space only, not at a line break.
-}
commandLine :: Role -> Branch -> Text
commandLine role base = "/" <> roleName role <> " Base: " <> branchText base

fuelLine :: Maybe Fuel -> [Text]
fuelLine fuel = ["Fuel: " <> fuelName level | level <- maybeToList fuel]

briefLine :: EventRef -> Text
briefLine brief =
    "Your brief, to read before you plan: state artifact show "
        <> eventRefText brief

-- | The user's words between two lines of ours, the first saying which words they are.
usersWords :: Text -> Verbatim -> [Text]
usersWords which words' =
    [ "The user's words" <> which <> ":"
    , verbatimText words'
    , "End of the user's words."
    ]

{- | The prompt of these lines. The last is never the user's words: tmux drops
a last @;@.
-}
bounded :: NonEmpty Text -> Either PromptTooLong Prompt
bounded body
    | size > maxPromptBytes = Left (PromptTooLong size)
    | otherwise = Right (Prompt text)
  where
    size = ByteString.length (encodeUtf8 text)
    text = Text.intercalate "\n" (NonEmpty.toList body)
