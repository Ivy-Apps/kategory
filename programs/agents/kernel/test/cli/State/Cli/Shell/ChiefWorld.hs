-- | A chief and the run that handed it an approved PR, over the doubles, and GitHub as it changes.
module State.Cli.Shell.ChiefWorld where

import Control.Monad (void, (<=<))
import Data.Aeson (Value (Null))
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef')
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, addUTCTime)
import Doubles.GitHubPulls (GitHub (..))
import Effects.Sessions (SessionState (..))
import State.Cli.Shell.World
import State.Protocol.Pull
import State.Protocol.PullGen (approvable, pull)
import State.Run.Event (Envelope (run), RunId, SessionId (..), runIdText)
import State.Step.Artifact (Sha)

-- | A fleet run session @s1@ leads, and a finished run of session @s2@, idle, that handed over an approved PR.
handedOver :: IORef World -> IO Text
handedOver world = handedOverThen world [["gaps.done"]]

-- | 'handedOver', the run of @s2@ ending with these events after its PR was ready.
handedOverThen :: IORef World -> [[Text]] -> IO Text
handedOverThen world events = do
    sessionExported world
    chief <- startedIn world ["--flow", "fleet"]
    takenOverBy world "s1" Null chief
    inOtherRun world $ do
        readied world
        takenOverBy world "s2" Null . runIdText =<< otherRun world
        for_ events $ \event -> succeeded =<< state world ("record" : event)
    exported world "STATE_APPROVER_FILE" approverFile
    putFile world approverFile "ana\n"
    modifyIORef' world $ \w ->
        w
            { sessions = [(SessionId "s2", Idle)]
            , github = w.github {pulls = Map.singleton 1 (pull (UpForMerge approvable))}
            }
    pure chief

-- | The run of this worktree hands 'prUrl' over and finishes.
handsOver :: IORef World -> IO ()
handsOver world = do
    readied world
    void (succeeded =<< state world ["record", "gaps.done"])

-- | The run of this worktree has 'prUrl' ready.
readied :: IORef World -> IO ()
readied world =
    for_
        [ ["record", "fuel.set", "max"]
        , ["override", "ready", "to", "hand", "over"]
        , ["record", "ready.done", prUrl]
        ]
        (succeeded <=< state world)

-- | The run of session @s2@.
otherRun :: IORef World -> IO RunId
otherRun world =
    maybe (fail "no other run") (pure . (.run)) . listToMaybe
        =<< loggedIn world otherNotes

approverFile :: FilePath
approverFile = "/etc/approver"

-- | Each line's kind, but for the row that says the run of @s2@ is over.
kinds :: [Text] -> [Text]
kinds = filter (/= "finished") . map (Text.takeWhile (/= '\t'))

-- | The digest of what a watch prints now.
digestNow :: IORef World -> IO Text
digestNow world = do
    out <- succeeded =<< state world ["chief", "watch"]
    pure (Text.takeWhileEnd (/= '\t') (Text.concat (take 1 (reverse out))))

-- | GitHub changes so, now.
change :: IORef World -> (GitHub -> GitHub) -> IO ()
change world f = modifyIORef' world $ \w -> w {github = f w.github}

-- | GitHub changes so, this long from now.
plan :: IORef World -> [(NominalDiffTime, GitHub -> GitHub)] -> IO ()
plan world changes = modifyIORef' world $ \w ->
    w
        { github =
            w.github
                { planned = [(addUTCTime after w.clock, f) | (after, f) <- changes]
                }
        }

-- | The one PR at another stage.
onPull :: Stage -> GitHub -> GitHub
onPull stage hub = hub {pulls = Map.map (\pr -> pr {stage}) hub.pulls}

-- | The one PR with these facts changed, while it is open.
onOpen :: (OpenFacts -> OpenFacts) -> GitHub -> GitHub
onOpen f hub = hub {pulls = Map.map (\pr -> pr {stage = opened pr.stage}) hub.pulls}
  where
    opened = \case
        UpForMerge facts -> UpForMerge (f facts)
        other -> other

-- | The one PR at another head.
onHead :: Sha -> GitHub -> GitHub
onHead sha hub = hub {pulls = Map.map (\pr -> PullFacts sha pr.stage) hub.pulls}
