{- | Where a run works, and whether it may work at a worktree. The log
places a run: its start's worktree, then its last move ('Run.Event.placeOf'). A
worktree holds at most one live run, so a start, a take-over or a move into
a worktree another live run holds is refused. The shell decides each under
the store's write lock, over the live runs it read there in the same
transaction.

A child run started where a live run holds the worktree works in a worktree
of its own ('place'), at a path its id alone derives ('childWorktree'):
creating, removing and resuming it compute the path, never store it. It
goes once nothing more runs there ('ownWorktreeGoes').

A relayed successor starts in the repo the run's lead was launched in, at the
launch folder or the top above it, or in the run's worktree of that repo
('successorDir'): never in a bridge worktree Claude Code's remote control
removes, so a run in a repo of its own gets a worktree of the launch's repo at
a path its id derives ('relayWorktree').
-}
module Run.Place (
    Held (..),
    Relocation (..),
    Refusal (..),
    relocate,
    ended,
    heldBy,
    Placement (..),
    place,
    StateHome (..),
    childWorktree,
    Lead (..),
    ownWorktreeGoes,
    relayWorktreeGoes,
    Launch (..),
    launchSplit,
    launchJoined,
    Origin (..),
    originAt,
    originRepo,
    CommonDir (..),
    Repo (..),
    RunWorktree (..),
    leavesBridge,
    isMainCheckout,
    SuccessorDir (..),
    successorDir,
    relayWorktree,
    launchRelayWorktree,
    claudeWorktreeIn,
) where

import Data.List (isPrefixOf)
import Engine.Run.Stored.Child (Stop, StopCause)
import Engine.Run.Stored.Principal (Parent (..), Principal (..))
import Run.Lifecycle (Standing (..))
import Shared.Stored.Artifact (AbsPath, absPath, absPathText, pathComponent)
import Shared.Stored.Id (RunId, runIdText)
import System.FilePath (joinPath, splitDirectories, (</>))

-- | A live run at a worktree, and its notes dir, which a refusal names.
data Held = Held {run :: RunId, notes :: FilePath}
    deriving stock (Eq, Show)

-- | What placing a run at a worktree does: nothing, as it is there; a move there; or nothing, refused.
data Relocation = Stays | Moves | Refused Refusal
    deriving stock (Eq, Show)

-- | Why a run may not work at a worktree.
data Refusal
    = -- | The run stopped, and why: it works nowhere until reopened.
      Stopped RunId (Stop StopCause)
    | -- | The run left its flow: it works nowhere, ever.
      Finished
    | -- | Another live run is at the worktree.
      HeldBy Held
    deriving stock (Eq, Show)

{- | The run, by its standing and the worktree its log places it at, placed
at this worktree, given the live runs there: a take-over or a move.
-}
relocate :: RunId -> Standing -> AbsPath -> AbsPath -> [Held] -> Relocation
relocate run standing at top live = case (ended run standing, heldBy run live) of
    (Just refusal, _) -> Refused refusal
    (Nothing, Just other) -> Refused (HeldBy other)
    (Nothing, Nothing) -> if at == top then Stays else Moves

-- | Why the run, by its standing, works in no worktree; none while it is live.
ended :: RunId -> Standing -> Maybe Refusal
ended run = \case
    RunActive -> Nothing
    RunStopped stop -> Just (Stopped run stop)
    RunFinished -> Just Finished

{- | A live run at a worktree other than this run, if any: a run may start,
or come, only where none is.
-}
heldBy :: RunId -> [Held] -> Maybe Held
heldBy run live = case filter ((/= run) . (.run)) live of
    other : _ -> Just other
    [] -> Nothing

{- | Where a new run starts: at this worktree; in a worktree of its own, as
a child where a live run holds this one; or nowhere, as another live run
holds it.
-}
data Placement = Here | Own | Refuse Held
    deriving stock (Eq, Show)

{- | Where a run its principal starts goes, given the live run at this
worktree ('heldBy'). A parent's child, or a caller's (@--child@, whose
caller's run may hold it), gets its own worktree; a child of a parent
other than the holder, or the user's run, is refused.
-}
place :: Principal -> Maybe Held -> Placement
place principal = \case
    Nothing -> Here
    Just held -> case principal of
        ByRole parent _ _ -> if parent.run == held.run then Own else Refuse held
        ByCaller _ -> Own
        ByUser _ -> Refuse held

{- | The kernel's directory, its symlinks resolved, as git names a worktree
top by its resolved path (@rev-parse --show-toplevel@): a path under it
compares equal to the top git reports there.
-}
newtype StateHome = StateHome AbsPath
    deriving stock (Eq, Show)

{- | The worktree of a child run its own: @<stateHome>/worktrees/<run>@, out
of the repo, so no tidy-up of the repo's worktrees takes it. 'Nothing' for
an id that is no single path component (a minted id always is).
-}
childWorktree :: StateHome -> RunId -> Maybe AbsPath
childWorktree (StateHome home) run =
    absPath . ((absPathText home </> "worktrees") </>)
        =<< pathComponent (runIdText run)

-- | What a command tells of the agent that leads a run: it works on, it handed the run back, or it ended.
data Lead = LeadWorks | LeadHandsBack | LeadEnded
    deriving stock (Bounded, Enum, Eq, Show)

{- | Whether a run's own worktree goes after a command, by where the run
stands after it and what its lead did: once the run is over and its lead
runs nothing more there. A run over at its flow's end that has not handed
back keeps it, as its lead's @state next@ hands back from there. A run
whose lead ended while it is live keeps it too: it resumes there. Decided
on the state alone, never on its change, so a removal that failed is
retried by the next command that decides it.
-}
ownWorktreeGoes :: Lead -> Standing -> Bool
ownWorktreeGoes lead standing = case standing of
    RunActive -> False
    RunStopped _ -> leftBy lead
    RunFinished -> leftBy lead
  where
    leftBy = \case
        LeadWorks -> False
        LeadHandsBack -> True
        LeadEnded -> True

{- | Whether a run's relay worktree ('relayWorktree') goes after a command:
once the run is over, whatever its lead did. Unlike the run's own, no lead
hands back from it: a user run's lead, as a 10x run's, never hands back,
and its successor's session is the only one there. Decided on the state
alone, as 'ownWorktreeGoes' is, so a removal that failed is retried.
-}
relayWorktreeGoes :: Standing -> Bool
relayWorktreeGoes = \case
    RunActive -> False
    RunStopped _ -> True
    RunFinished -> True

{- | The folder a run's lead was first launched in
('Processes.Handover.Logic.Relay.origin'): as it was typed, and settled,
its links followed as 'launchSplit' says, so git's names compare with it.
-}
data Launch = Launch {typed :: AbsPath, settled :: AbsPath}
    deriving stock (Eq, Show)

-- | A run's launch folder, by what git finds there now: where a relayed successor may start.
data Origin
    = -- | No session of the run's logged where it was launched.
      NoOrigin
    | -- | A worktree's top, no bridge: a successor starts there as its lead did.
      Standing AbsPath
    | {- | Below this worktree's top, or a link to it or below it. The launch is
      in no bridge, and the top is not @$HOME@.
      -}
      Inside AbsPath
    | {- | No successor starts at this settled folder or above it: its worktree
      is removed, it never was in one, only @$HOME@ is one, or it is in a
      worktree Claude Code's remote control made for one session,
      @<repo>/.claude/worktrees/bridge-*@, which its server removes once
      that session ends.
      -}
      Moved AbsPath
    deriving stock (Eq, Show)

{- | The origin at a launch folder, by @$HOME@ with its links followed, if
known, and the worktree top git finds at the folder, if any. A top in another
of Claude Code's worktrees than the launch, or in none, means the launch's own
is removed: git then finds the repo around it.

@$HOME@ as a repo, of dotfiles say, is no project: only a launch at it starts there.
-}
originAt :: Maybe AbsPath -> Launch -> Maybe AbsPath -> Origin
originAt home launch = \case
    Just top
        | top == launch.typed && not (isBridge top) -> Standing top
        | Just top /= home && claudeWorktree top == nearest && not inBridge ->
            Inside top
    _ -> Moved launch.settled
  where
    nearest = claudeWorktree launch.settled
    inBridge = any (isBridgeName . snd) nearest

{- An exception to the kernel's vendor-free rule (.claude/rules/agents-kernel.md):
the functions from here to 'claudeWorktreePath', and 'claudeWorktreeIn', know
Claude Code's worktree layout, @<repo>/.claude/worktrees/<name>@, and its
remote control's @bridge-*@ names. A relayed successor ('relayWorktree') and an
agent chief starts ('Processes.Chief.Logic.ChiefStart.chiefWorktree') must start
in a worktree Claude Code loads the repo's rules and skills from, and the
remote-control server owns and removes the @bridge-*@ directories, so no
successor may start in one. These are the one place to change if that layout
changes.
-}

{- | A launch folder in two: the part to follow links in, and the rest, to put
back as typed ('launchJoined'). The rest starts at the nearest
@.claude/worktrees/<name>@: a link there, such as a @.claude@ kept elsewhere,
would lose the repo and the name. It is empty where the folder names none.
-}
launchSplit :: AbsPath -> (AbsPath, FilePath)
launchSplit dir = case claudeWorktreePath dir of
    Nothing -> (dir, "")
    Just (repo, name, below) -> (repo, claudeWorktreeIn "" name </> joinPath below)

-- | The two parts of a launch folder ('launchSplit') as one path again.
launchJoined :: AbsPath -> FilePath -> FilePath
launchJoined followed rest = absPathText followed </> rest

-- | Whether the directory is itself a worktree Claude Code's remote control made for a session, not one below it.
isBridge :: AbsPath -> Bool
isBridge dir = case claudeWorktreePath dir of
    Just (_, name, []) -> isBridgeName name
    _ -> False

isBridgeName :: FilePath -> Bool
isBridgeName = ("bridge-" `isPrefixOf`)

{- | The repo that decides where an origin's successor starts: the top an
'Inside' launch is in, or @<repo>@ of the nearest
@<repo>/.claude/worktrees/<name>@ a moved one's path names, where Claude Code
puts a worktree. None for an origin a successor starts at or by no repo.
-}
originRepo :: Origin -> Maybe AbsPath
originRepo = \case
    NoOrigin -> Nothing
    Standing _ -> Nothing
    Inside top -> Just top
    Moved dir -> fst <$> claudeWorktree dir

-- | The nearest worktree Claude Code put in a repo, at or above the path: the repo's top and the name.
claudeWorktree :: AbsPath -> Maybe (AbsPath, FilePath)
claudeWorktree dir = (\(repo, name, _) -> (repo, name)) <$> claudeWorktreePath dir

-- | The path by its nearest @<repo>/.claude/worktrees/<name>@: the repo's top, the name and the folders below.
claudeWorktreePath :: AbsPath -> Maybe (AbsPath, FilePath, [FilePath])
claudeWorktreePath = nearest [] . reverse . splitDirectories . absPathText
  where
    nearest below = \case
        name : "worktrees" : ".claude" : above ->
            (,name,below) <$> absPath (joinPath (reverse above))
        folder : above -> nearest (folder : below) above
        [] -> Nothing

{- | The directory git keeps a repo's objects and refs in, as @git rev-parse
--git-common-dir@ names it absolute: every worktree of one repo names the
same one.
-}
newtype CommonDir = CommonDir FilePath
    deriving stock (Eq, Show)

-- | The repo 'originRepo' names, as git found it: a worktree's top, and its common dir.
data Repo = Repo {root :: AbsPath, common :: CommonDir}
    deriving stock (Eq, Show)

-- | The worktree the log places the run at, and its common dir: none where git finds no worktree there.
data RunWorktree = RunWorktree {at :: AbsPath, common :: Maybe CommonDir}
    deriving stock (Eq, Show)

{- | Whether a takeover from the second worktree moves a run out of the first: a
bridge of the same repo, which its server removes once its session ends. One
already gone names no common dir, and the run leaves it all the same.
-}
leavesBridge :: RunWorktree -> RunWorktree -> Bool
leavesBridge from to =
    isBridge from.at
        && from.at /= to.at
        && maybe True ((== to.common) . Just) from.common

-- | Whether a worktree is its repo's main checkout: that one holds the common dir.
isMainCheckout :: RunWorktree -> Bool
isMainCheckout worktree =
    worktree.common == Just (CommonDir (absPathText worktree.at </> ".git"))

{- | Where a relayed successor starts: where the run's lead was launched, or
the worktree top above that; the run's worktree; or a worktree the relay
makes for the run in the launch's repo ('relayWorktree'), which only this
case adds, so it names the repo's top to add it from, then the worktree.
-}
data SuccessorDir
    = AtOrigin AbsPath
    | AtRunWorktree AbsPath
    | AtRelay AbsPath AbsPath
    deriving stock (Eq, Show)

{- | Where a run's relayed successor starts, so it loads the repo's own
instructions and never a bridge worktree its server removes: the origin where
a worktree's top stands there. Else the run's worktree while it is a worktree
of the origin's repo and no bridge, as an engineer run's is. Else, as for a 10x
run, whose worktree is a repo of its own, the top the origin is inside, or for
a moved one the relay's own worktree in that repo. With no repo to name, the
run's worktree: the one case that may start it in a bridge.
-}
successorDir :: RunId -> RunWorktree -> Origin -> Maybe Repo -> SuccessorDir
successorDir run worktree origin repo = case origin of
    NoOrigin -> atRunWorktree
    Standing dir -> AtOrigin dir
    Inside top -> if any holdsRun repo then atRunWorktree else AtOrigin top
    Moved _ -> maybe atRunWorktree moved repo
  where
    atRunWorktree = AtRunWorktree worktree.at
    holdsRun found = worktree.common == Just found.common && not (isBridge worktree.at)
    moved found =
        if holdsRun found
            then atRunWorktree
            else maybe atRunWorktree (AtRelay found.root) (relayWorktree found.root run)

{- | The worktree a relay makes for a run in a repo,
@<repo>/.claude/worktrees/relay-<run>@, where Claude Code puts its own:
its id alone derives it, so every restart of the run finds the same one.
'Nothing' for an id that is no single path component.
-}
relayWorktree :: AbsPath -> RunId -> Maybe AbsPath
relayWorktree repo run =
    absPath . claudeWorktreeIn (absPathText repo) . ("relay-" <>)
        =<< pathComponent (runIdText run)

-- | Where a worktree of this name goes in a repo, as 'claudeWorktree' reads it back.
claudeWorktreeIn :: FilePath -> FilePath -> FilePath
claudeWorktreeIn repo name = repo </> ".claude" </> "worktrees" </> name

{- | The relay worktree a run launched at this settled folder ('Launch') may
have ('successorDir'), by the path alone: the launch dir may be gone by the
time the run ends, and the worktree with it. Whether one stands there is
git's to say.
-}
launchRelayWorktree :: AbsPath -> RunId -> Maybe AbsPath
launchRelayWorktree settled run = (`relayWorktree` run) . fst =<< claudeWorktree settled
