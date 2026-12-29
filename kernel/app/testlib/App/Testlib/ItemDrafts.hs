-- | Chief's roadmap items and their draft PRs, on a GitHub that takes the POSTs.
module App.Testlib.ItemDrafts (
    draftWorld,
    chiefsItem,
    drafting,
    firstPull,
    failing,
    tracking,
    trackerNow,
) where

import App.Testlib.World
import Data.IORef (IORef, modifyIORef', readIORef)
import Data.Text (Text)
import Processes.RoadmapStart.Testlib.DraftReads (acme, repository)
import Shared.Stored.StepArtifact (PrAddress (..), repoText)
import Shared.Testlib.Doubles.Github (Fault, Tracker (..))

-- | A world whose GitHub holds the repository, @main@ alone in it.
draftWorld :: IO (IORef World)
draftWorld = do
    world <- newWorld
    world <$ tracking world (const repository)

-- | Chief's run here, its roadmap this item for this role.
chiefsItem :: IORef World -> Text -> Text -> IO ()
chiefsItem world item role = do
    brief <- briefStored world "/work" notes =<< chiefOf world
    succeeds world ["roadmap", "add", item, "--brief", brief, "--role", role]

drafting :: Text -> [Text]
drafting item = ["chief", "roadmap", "draft", item, "--repo", repoText acme]

-- | The PR the first draft opens.
firstPull :: PrAddress
firstPull = PrAddress acme 1

-- | These meet the next POSTs, in turn.
failing :: IORef World -> [Maybe Fault] -> IO ()
failing world faults = tracking world (\t -> t {faults})

tracking :: IORef World -> (Tracker -> Tracker) -> IO ()
tracking world change = modifyIORef' world (\w -> w {tracker = change w.tracker})

trackerNow :: IORef World -> IO Tracker
trackerNow world = (.tracker) <$> readIORef world
