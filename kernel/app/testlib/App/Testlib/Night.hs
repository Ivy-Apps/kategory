{- | A night of roadmap mode, played once, step after step, over the doubles:
GitHub is one state every reader sees, and git holds the commits GitHub has.
-}
module App.Testlib.Night (
    -- * The play
    Night,
    played,
    worldAfter,

    -- * What chief sees
    readyItems,
    sessionOf,

    -- * The steps' commands
    itemDrafted,
    itemStarted,
    itemFinished,
    chiefMerges,
    pullUrl,
    watchedUntil,

    -- * The world outside
    pullStands,
    gained,
    tookIn,
    sessionIs,
) where

import App.Testlib.ChiefWorld (approverSet, change, shownPr, watchedAWhile)
import App.Testlib.ItemDrafts (
    drafting,
    pushed,
    runOpened,
    startWorld,
    starting,
 )
import App.Testlib.Starts (printed)
import App.Testlib.World hiding (OpenPr)
import Control.Exception (
    SomeAsyncException,
    SomeException,
    displayException,
    fromException,
    tryJust,
 )
import Control.Monad (when)
import Data.Aeson ((.:))
import Data.Aeson.Types (parseMaybe)
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (find, partition)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Traversable (mapAccumM)
import Facts.Roadmap.Api (ItemId, RoadmapEvent (ItemBuilding))
import Numeric.Natural (Natural)
import Processes.Chief.Api (
    Activity (Resting, Working),
    PullFacts (..),
    RepoFacts (..),
    Stage (..),
 )
import Processes.Chief.Api qualified as Pull (OpenFacts (..))
import Processes.Chief.Effects.Sessions (SessionState (..))
import Processes.Chief.Testlib.GithubPulls (GitHub (..))
import Processes.Chief.Testlib.GithubPulls qualified as GitHub (GitHub (..))
import Processes.Chief.Testlib.LineageGen qualified as LineageGen
import Processes.RoadmapStart.Testlib.DraftReads (acme)
import Run.Event (Envelope (..), Event (Roadmap))
import Shared.Effects.Git (DiffShape (..), Reapply (..))
import Shared.Github.PullRequest (PrState (..))
import Shared.Stored.Id (SessionId (..))
import Shared.Stored.MergedTree (Merged (Clean), TreeId (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    PrAddress (..),
    Sha,
    repoText,
    shaText,
    urlText,
 )
import Shared.Stored.StepArtifact qualified as Artifact (prUrl)
import Shared.Testlib.Doubles.Git (Trees (..))
import Shared.Testlib.Doubles.Github (
    Entry (..),
    Tracker (..),
    isWithin,
 )
import Shared.Testlib.Doubles.Github qualified as Github (
    Commit (..),
    Pull (..),
    Tracker (commits),
 )

-- | The world each step left, or why there is none: the first step that failed.
type Night step = [(step, Either String World)]

{- | Each step played on the world the step before it left, the first on chief's
new run. None is played after one that failed.
-}
played ::
    (Show step) => (step -> IORef World -> IO ()) -> [step] -> IO (Night step)
played play steps = do
    start <- readIORef =<< nightWorld
    snd <$> mapAccumM next (Right start) steps
  where
    next before' step = do
        left <- either (pure . Left) (tried step) before'
        pure (left, (step, left))
    tried step start = do
        world <- newIORef start
        outcome <- tryJust failureOf (play step world)
        either (pure . Left . failedAt step) (const (Right <$> readIORef world)) outcome
    failedAt step why = "the night's step " <> show step <> " failed: " <> displayException why
    -- Another thread's, such as a time limit, is no failure of the step.
    failureOf :: SomeException -> Maybe SomeException
    failureOf why = case fromException why of
        Just (_ :: SomeAsyncException) -> Nothing
        Nothing -> Just why

-- | A copy of the world as this step left it.
worldAfter :: (Eq step) => step -> Night step -> IO (IORef World)
worldAfter step =
    maybe (fail "the night has no such step") (either fail newIORef) . lookup step

-- | Chief leads its run here, session @s1@, on a GitHub with one repository and no item.
nightWorld :: IO (IORef World)
nightWorld = do
    world <- startWorld
    approverSet world
    change world (\hub -> hub {GitHub.repo = acme})
    _ <- chiefOf world
    sessionIs world "s1" Idle
    world <$ synced world

-- | The items @state next@ calls ready, each with what it says the start builds on.
readyItems :: IORef World -> IO [(Text, Text)]
readyItems world = do
    lines' <- called world ["next"]
    pure
        [ (item, Text.strip base)
        | (line, base) <- zip lines' (drop 1 lines')
        , Just item <- [Text.stripPrefix "  ready: " line]
        ]

-- | The session chief logged last as the one that builds this item.
sessionOf :: IORef World -> ItemId -> IO Text
sessionOf world item = do
    log' <- logged world
    case [ session
         | Envelope {event = Roadmap (ItemBuilding of' (SessionId session) _)} <- log'
         , of' == item
         ] of
        [] -> fail ("no session builds " <> show item)
        sessions -> pure (last sessions)

-- | Chief opens the draft PR of this item.
itemDrafted :: IORef World -> Text -> IO ()
itemDrafted world item = succeeds world (drafting item) *> synced world

{- | Chief starts this item and logs the launch as the @chief@ wrapper does, from
the JSON the start printed. The agent opens its run with these options, and works.
-}
itemStarted :: IORef World -> [Text] -> Text -> IO ()
itemStarted world options item = do
    ran <- state world (starting item)
    shouldSucceedCleanly ran
    synced world
    (session, top, launch) <-
        maybe (fail "the start printed no launch") pure (launchIn ran)
    succeeds world launch
    sessionIs world session (AtWork "busy")
    _ <-
        bySession
            world
            (Text.unpack session)
            (Text.unpack top)
            (runOpened world session options)
    pure ()

{- | The agent of this item, in this worktree, brings its run to the last step, and
ends it there: its session is idle.
-}
itemFinished :: IORef World -> ItemId -> FilePath -> IO () -> IO ()
itemFinished world item top toLastStep = do
    session <- sessionOf world item
    bySession world (Text.unpack session) top $ do
        toLastStep
        succeeds world ["record", "gaps.done"]
    sessionIs world session Idle

-- | Chief's merge of this PR, with any more arguments: one that lands is this commit on @main@.
chiefMerges :: IORef World -> Natural -> [Text] -> Sha -> IO Ran
chiefMerges world number more landed = do
    ran <- state world (["chief", "merge", pullUrl number] <> more)
    ran <$ when (ran.code == 0) (gained world (Branch "main") landed)

pullUrl :: Natural -> Text
pullUrl = urlText . Artifact.prUrl . PrAddress acme

-- | The session of a printed start, its worktree, and the command that logs its launch.
launchIn :: Ran -> Maybe (Text, Text, [Text])
launchIn ran = do
    session <- printed "session" ran
    title <- printed "title" ran
    top <- printed "worktree" ran
    launch <- printed "case" ran
    (repo, branch, item, bases) <- flip parseMaybe launch $ \fields -> do
        roadmap <- fields .: "roadmap"
        (,,,)
            <$> fields .: "repo"
            <*> fields .: "branch"
            <*> roadmap .: "item"
            <*> roadmap .: "bases"
    pure
        ( session
        , top
        , ["chief", "launched", "--repo", repo, "--worktree", top, "--branch", branch]
            <> ["--title", title, "--session", session, "--roadmap-item=" <> item]
            <> map ("--base=" <>) bases
        )

{- | Chief watches again until its log holds this sighting: a watch ends at its
first print, which can come before it asks GitHub. Chief shows the user what a
watch says to, so the next one goes past it.
-}
watchedUntil :: IORef World -> (RoadmapEvent -> Bool) -> IO ()
watchedUntil world wanted = go (5 :: Int) []
  where
    go left said = do
        log' <- logged world
        case (or [wanted seen | Envelope {event = Roadmap seen} <- log'], left) of
            (True, _) -> pure ()
            (False, 0) -> fail ("no watch logged the sighting: " <> show said)
            (False, _) -> do
                ran <- watchedAWhile world
                let toShow =
                        [ shown
                        | (upTo, shown) <- map (Text.breakOnEnd "then chief seen ") ran.out
                        , not (Text.null upTo)
                        ]
                for_ toShow $ \shown -> succeeds world ["chief", "seen", shown]
                go (left - 1) ran.out

-- | The PR of this number is at this stage now, to every reader of GitHub.
pullStands :: IORef World -> Natural -> Stage -> IO ()
pullStands world number stage = do
    change world $ \hub -> hub {pulls = Map.adjust (\pr -> pr {stage}) number hub.pulls}
    synced world

-- | This branch has this new commit on top, for every reader.
gained :: IORef World -> Branch -> Sha -> IO ()
gained world branch new = tracking world (pushed branch new) *> synced world

-- | 'gained', the new commit being the merge of this other one.
tookIn :: IORef World -> Branch -> Sha -> Sha -> IO ()
tookIn world branch other new =
    tracking world (merging . pushed branch new) *> synced world
  where
    merging :: Tracker -> Tracker
    merging tracker@Tracker {commits} = tracker {Github.commits = map withParent commits}
    withParent (sha, commit)
        | sha == new = (sha, commit {Github.parents = commit.parents <> [other]})
        | otherwise = (sha, commit)

{- | Every reader of GitHub and git sees one state. The tracker holds the
branches, the commits and which PRs there are, a new one a draft; 'pulls' holds
each PR's stage. The rest is computed. Run it after a command that writes to
GitHub and after a push. A merge moves no @main@ here: push its commit too.
-}
synced :: IORef World -> IO ()
synced world = modifyIORef' world $ \w ->
    let tracker = w.tracker
        pulls = Map.mapMaybeWithKey (pullOf w.github tracker) tracker.entries
        entries = Map.mapWithKey (standing pulls) tracker.entries
     in w
            { tracker = tracker {entries}
            , github = w.github {pulls, facts = factsOf tracker w.github.facts}
            , graphql =
                [ shownPr (PrAddress acme number) pull.head (stateText pull.state) (repoText acme)
                | (number, APullRequest pull) <- Map.toList entries
                ]
            , originShas = map fst tracker.commits
            , originBranches =
                uncurry (<>) (partition (== tracker.defaultBranch) (map fst tracker.refs))
            , originTips = tracker.refs
            , mergeBases = mergeBasesOf tracker
            , trees = treesOf tracker
            }
  where
    pullOf hub tracker number = \case
        AnIssue _ -> Nothing
        APullRequest pull -> do
            tip <- lookup pull.head tracker.refs
            let stage = maybe InDraft (.stage) (Map.lookup number hub.pulls)
            pure (PullFacts tip (onBranch pull.head stage))
    onBranch branch = \case
        UpForMerge open -> UpForMerge open {Pull.branch}
        MergedAt at -> MergedAt at
        ClosedUnmerged -> ClosedUnmerged
        BasedOn base elsewhere -> BasedOn base elsewhere
        InDraft -> InDraft
    standing pulls number = \case
        AnIssue issue -> AnIssue issue
        APullRequest pull ->
            APullRequest . maybe pull (staged pull . (.stage)) $ Map.lookup number pulls
    staged pull stage = pull {Github.state = stateOf stage, Github.draft = isDraft stage}
    factsOf tracker facts =
        maybe
            facts
            (\mainHead -> facts {mainHead})
            (lookup tracker.defaultBranch tracker.refs)
    isDraft = \case
        InDraft -> True
        MergedAt _ -> False
        ClosedUnmerged -> False
        BasedOn _ _ -> False
        UpForMerge _ -> False
    stateOf = \case
        MergedAt _ -> MergedPr
        ClosedUnmerged -> ClosedPr
        BasedOn _ _ -> OpenPr
        InDraft -> OpenPr
        UpForMerge _ -> OpenPr
    stateText = \case
        OpenPr -> "OPEN"
        ClosedPr -> "CLOSED"
        MergedPr -> "MERGED"

{- | What git makes of each commit, were it the approved one, with @main@ taken
in. It is never the tree of a later head: each of the night has work of its own since.
-}
treesOf :: Tracker -> Trees
treesOf tracker =
    Trees
        { merged = [(reapply, Clean (withMain reapply)) | reapply <- grown]
        , ofCommits = [(sha, commit.tree) | (sha, commit) <- tracker.commits]
        , diffs =
            [ ((shape, withMain reapply, reapply.head), text)
            | reapply <- grown
            , (shape, text) <- [(Patch, "+more\n"), (Stat, " more | 1 +\n")]
            ]
        }
  where
    grown =
        [ Reapply {approved, head = later', main}
        | Just main <- [lookup tracker.defaultBranch tracker.refs]
        , (approved, _) <- tracker.commits
        , (later', _) <- tracker.commits
        , approved /= later'
        , isWithin approved later' tracker
        ]
    withMain reapply = TreeId ("main in " <> shaText reapply.approved)

{- | The merge base of each commit with each other and with each branch, a commit
named by its sha: the newest commit both hold, as each comes after its parents.
-}
mergeBasesOf :: Tracker -> [((Sha, Branch), Sha)]
mergeBasesOf tracker =
    [ ((sha, name), base)
    | sha <- shas
    , (name, at) <- tracker.refs <> [(Branch (shaText other), other) | other <- shas]
    , Just base <-
        [find (\commit -> all (\tip -> isWithin commit tip tracker) [sha, at]) shas]
    ]
  where
    shas = map fst tracker.commits

-- | This session is in this state now, to a merge, a start and a watch.
sessionIs :: IORef World -> Text -> SessionState -> IO ()
sessionIs world session now = do
    others <-
        filter ((/= SessionId session) . fst) . (.sessions) <$> readIORef world
    let sessions = (SessionId session, now) : others
    modifyIORef' world $ \w -> w {sessions}
    onlyRunning
        world
        [ LineageGen.live name activity
        | (SessionId name, its) <- sessions
        , Just activity <- [activityOf its]
        ]
  where
    activityOf = \case
        Idle -> Just Resting
        AtWork kind -> Just (Working kind)
        Dead -> Nothing
        CannotTell _ -> Nothing
