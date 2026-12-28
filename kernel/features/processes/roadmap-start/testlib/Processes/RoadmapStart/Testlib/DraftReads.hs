{- | The read of an item's branch, played from the tracker that takes the POSTs:
a run again sees what the run before it made.
-}
module Processes.RoadmapStart.Testlib.DraftReads (
    runDraftReads,
    replyFrom,
    repository,
    acme,
) where

import Control.Monad (guard)
import Data.Aeson (Value (Null), object, (.=))
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpose, passthrough)
import Effectful.State.Static.Local (State, gets)
import Facts.Roadmap.Testlib.Fixtures (sha)
import Processes.RoadmapStart.Api (shownQuery)
import Shared.Effects.Github (Gh (..))
import Shared.Github.GraphQl (GraphQl (..), Variable (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    Repo (..),
    Sha (..),
    branchText,
    repoText,
    shaText,
 )
import Shared.Testlib.Doubles.Github (Tracker (..), noTracker)
import Shared.Testlib.Doubles.Github qualified as Double

-- | 'shownQuery' of the tracker's repository; any other call goes to the GitHub below.
runDraftReads :: (Gh :> es, State Tracker :> es) => Eff es a -> Eff es a
runDraftReads = interpose $ \env -> \case
    other@(GraphQlQuery query) -> gets (asked query) >>= maybe (passthrough env other) pure
    other -> passthrough env other
  where
    asked query tracker = do
        StringVariable name <- lookup "branch" query.variables
        let branch = Branch name
        guard (query == shownQuery tracker.repo branch)
        pure (replyFrom branch tracker)

-- | What GitHub replies to 'shownQuery' for this branch.
replyFrom :: Branch -> Tracker -> Value
replyFrom branch tracker =
    object
        [ "data"
            .= object
                [ "repository"
                    .= object
                        [ "nameWithOwner" .= repoText tracker.repo
                        , "defaultBranchRef"
                            .= object
                                [ "name" .= branchText tracker.defaultBranch
                                , "target" .= tipAt tracker.defaultBranch
                                ]
                        , "ref"
                            .= maybe
                                Null
                                (const (object ["target" .= tipAt branch]))
                                (Double.tipOf branch tracker)
                        , "pullRequests"
                            .= object ["nodes" .= map pullJson (Double.pullsOf branch tracker)]
                        ]
                ]
        ]
  where
    tipAt name = maybe Null tipJson (Double.tipOf name tracker)
    tipJson tip =
        object
            [ "oid" .= shaText tip.sha
            , "message" .= tip.commit.message
            , "tree" .= treeJson tip.commit.tree
            , "parents"
                .= object
                    [ "nodes"
                        .= [ object ["tree" .= treeJson parent.tree]
                           | Just parent <- map (`lookup` tracker.commits) tip.commit.parents
                           ]
                    ]
            ]
    treeJson tree = object ["oid" .= shaText tree]
    pullJson (number, pull) =
        object
            [ "number" .= number
            , "state" .= stateText pull.state
            , "baseRefName" .= branchText pull.base
            , "isCrossRepository" .= False
            ]
    stateText :: Double.PullState -> Text
    stateText = Text.toUpper . Text.drop (Text.length "Pull") . Text.pack . show

-- | @main@ alone, at one commit.
repository :: Tracker
repository =
    noTracker
        { repo = acme
        , refs = [(Branch "main", root)]
        , commits = [(root, Double.Commit sha [] "Root")]
        }
  where
    root = Sha "1111111111111111111111111111111111111111"

acme :: Repo
acme = Repo "acme" "widgets"
