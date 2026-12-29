-- | Chief's roadmap items, their draft PRs and their agents, on a GitHub that takes the POSTs.
module App.Testlib.ItemDrafts (
    -- * The world
    draftWorld,
    startWorld,
    unchanged,

    -- * Items
    chiefsItem,
    drafted,
    draftedOnLower,
    drafting,
    starting,
    agentAtWork,
    agentEnded,
    lowerTop,

    -- * GitHub
    firstPull,
    upperPull,
    lowerBranch,
    upperBranch,
    newMain,
    lowerHead,
    failing,
    pushed,
    mergedInto,

    -- * The log
    logsHere,
) where

import App.Testlib.ChiefWorld (gitHubShowsPr)
import App.Testlib.Starts (made)
import App.Testlib.World
import Data.Aeson (Value (Null))
import Data.Foldable (toList)
import Data.IORef (IORef)
import Data.List (unfoldr)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Api (RoadmapEvent)
import Processes.RoadmapStart.Testlib.DraftReads (acme, repository)
import Run.Event (Event (Roadmap))
import Shared.Stored.StepArtifact (
    Branch (..),
    PrAddress (..),
    Sha (..),
    repoText,
 )
import Shared.Testlib.Doubles.Github (Fault, Tracker (..))
import Shared.Testlib.Doubles.Github qualified as Github (Commit (..))
import Test.Hspec (shouldReturn)

-- | A world whose GitHub holds the repository, @main@ alone in it.
draftWorld :: IO (IORef World)
draftWorld = do
    world <- newWorld
    world <$ tracking world (const repository)

-- | 'draftWorld', its repository the one of the main checkout here.
startWorld :: IO (IORef World)
startWorld = do
    world <- draftWorld
    world <$ withOrigin world ("https://github.com/" <> repoText acme <> ".git")

-- | What this gives, the run's log, GitHub and git the same after it as before.
unchanged :: IORef World -> IO a -> IO a
unchanged world act = do
    tracker <- trackerNow world
    checkouts <- made world
    done <- loggingNothing world act
    trackerNow world `shouldReturn` tracker
    made world `shouldReturn` checkouts
    pure done

-- | Chief's run here, its roadmap this item for this role.
chiefsItem :: IORef World -> Text -> Text -> IO ()
chiefsItem world item role = do
    brief <- briefStored world "/work" notes =<< chiefOf world
    succeeds world ["roadmap", "add", item, "--brief", brief, "--role", role]

-- | Chief's roadmap has this item for this role, its draft PR open from this branch.
drafted :: IORef World -> Text -> Text -> Branch -> IO ()
drafted world item role branch = do
    chiefsItem world item role
    succeeds world (drafting item)
    gitHubShowsPr world firstPull branch "OPEN" (repoText acme)

-- | The item @upper@ too, which needs the item @lower@ there: its draft is this PR.
draftedOnLower :: IORef World -> PrAddress -> IO ()
draftedOnLower world pr = do
    brief <- briefStored world "/work" notes =<< runOf world
    succeeds world (adding "upper" brief <> ["--after", "lower"])
    succeeds world (drafting "upper")
    gitHubShowsPr world pr upperBranch "OPEN" (repoText acme)

drafting :: Text -> [Text]
drafting item = ["chief", "roadmap", "draft", item, "--repo", repoText acme]

starting :: Text -> [Text]
starting item = ["chief", "start", "item", item, "--repo", "/work", "--fuel", "max"]

{- | The item's launch on these bases is logged, and its session, this one, opened
a run in this worktree, which goes on: the run's id.
-}
agentAtWork :: IORef World -> Text -> FilePath -> Text -> [Text] -> IO Text
agentAtWork world session top item bases = do
    succeeds world $
        ["chief", "launched", "--repo", repoText acme, "--worktree", Text.pack top]
            <> ["--branch", "roadmap-" <> item, "--title", "Item " <> item]
            <> ["--session", session, "--roadmap-item", item]
            <> foldMap (\base -> ["--base", base]) bases
    bySession world (Text.unpack session) top $ do
        run <- startedIn world ["--notes", "/agent-notes-" <> session]
        run <$ takenOverBy world session Null run

-- | 'agentAtWork', and its run stopped with no finished PR.
agentEnded :: IORef World -> Text -> FilePath -> Text -> [Text] -> IO ()
agentEnded world session top item bases = do
    _ <- agentAtWork world session top item bases
    bySession world (Text.unpack session) top $
        succeeds world ["stop", "failed", "no access"]

-- | Where the start places the worktree of 'lowerBranch'.
lowerTop :: FilePath
lowerTop = "/work/.claude/worktrees/chief-roadmap-lower"

-- | The PR the first draft opens.
firstPull :: PrAddress
firstPull = PrAddress acme 1

-- | The PR of @upper@ where @lower@ has the first.
upperPull :: PrAddress
upperPull = PrAddress acme 2

lowerBranch, upperBranch :: Branch
lowerBranch = Branch "roadmap-lower"
upperBranch = Branch "roadmap-upper"

newMain, lowerHead :: Sha
newMain = Sha (Text.replicate 40 "2")
lowerHead = Sha (Text.replicate 40 "3")

-- | These meet the next POSTs, in turn.
failing :: IORef World -> [Maybe Fault] -> IO ()
failing world faults = tracking world (\t -> t {faults})

-- | This branch has this new commit on top.
pushed :: Branch -> Sha -> Tracker -> Tracker
pushed branch new tracker =
    tracker
        { refs = (branch, new) : filter ((/= branch) . fst) tracker.refs
        , commits =
            (new, Github.Commit new (toList (lookup branch tracker.refs)) "More")
                : tracker.commits
        }

-- | The heads merged into this branch, the first merged first.
mergedInto :: Branch -> Tracker -> [Sha]
mergedInto branch tracker = reverse (unfoldr merged (lookup branch tracker.refs))
  where
    merged at = do
        commit <- (`lookup` tracker.commits) =<< at
        case commit.parents of
            [before', head'] -> Just (head', Just before')
            _ -> Nothing

-- | The run here logged this, as chief's watch or a session's hook does.
logsHere :: IORef World -> RoadmapEvent -> IO ()
logsHere world = editLog world . appendEvent . Roadmap
