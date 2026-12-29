-- | What a @chief start@ over the doubles prints and places, and the PR it reads on GitHub.
module App.Testlib.Starts (made, printed, showsPr) where

import App.Testlib.World (Ran (..), World (..))
import Data.Aeson (
    FromJSON,
    Key,
    decodeStrict,
    object,
    withObject,
    (.:),
    (.=),
 )
import Data.Aeson.Types (parseMaybe)
import Data.IORef (IORef, modifyIORef', readIORef)
import Data.Text (Text)
import Processes.Chief.Logic.ChiefStart (prQuery)
import Shared.Stored.StepArtifact (Branch (..), PrAddress, branchText)
import Shared.Testlib.Doubles.Git (Checkouts)

-- | The worktrees git has, and what they are on, locked by, and the branches.
made :: IORef World -> IO ([FilePath], Checkouts)
made world = (\w -> (w.others, w.checkouts)) <$> readIORef world

-- | One key of the JSON a start printed.
printed :: (FromJSON a) => Key -> Ran -> Maybe a
printed key ran = decodeStrict ran.stdout >>= parseMaybe (withObject "start" (.: key))

-- | GitHub shows this PR to @main@ in this state, its head this branch of this repository, and origin has that branch.
showsPr :: IORef World -> PrAddress -> Branch -> Text -> Text -> IO ()
showsPr world pr head' standing from = modifyIORef' world $ \w ->
    w
        { graphql = (prQuery pr, reply) : w.graphql
        , originBranches = w.originBranches <> [head']
        }
  where
    reply =
        object ["data" .= object ["repository" .= object ["pullRequest" .= shown]]]
    shown =
        object
            [ "state" .= standing
            , "headRefName" .= branchText head'
            , "baseRefName" .= ("main" :: Text)
            , "headRepository" .= object ["nameWithOwner" .= from]
            ]
