{- | The read of an item's branch, played from the tracker that takes the POSTs:
a run again sees what the run before it made.
-}
module Processes.RoadmapStart.Testlib.DraftReads (
    draftReply,
    replyFrom,
    repository,
    acme,
) where

import Control.Monad (guard)
import Data.Aeson (Value (Null), object, (.=))
import Data.Text (Text)
import Facts.Roadmap.Testlib.Fixtures (sha)
import Processes.RoadmapStart.Api (shownQuery)
import Shared.Github.GraphQl (GraphQl (..), Variable (..))
import Shared.Github.PullRequest (PrState (..))
import Shared.Stored.MergedTree (TreeId (..))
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
import Shared.Testlib.GraphQlSelection (selectedBy)

-- | The reply to 'shownQuery' of the tracker's repository; none to any other query.
draftReply :: Tracker -> GraphQl -> Maybe Value
draftReply tracker query = do
    StringVariable name <- lookup "branch" query.variables
    let branch = Branch name
    guard (query == shownQuery tracker.repo branch)
    pure (replyFrom branch tracker)

-- | What GitHub replies to 'shownQuery' for this branch: only the fields the query asks for.
replyFrom :: Branch -> Tracker -> Value
replyFrom branch tracker =
    object
        [ "data"
            .= selectedBy
                (shownQuery tracker.repo branch).document
                (object ["repository" .= repositoryJson])
        ]
  where
    repositoryJson =
        object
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
    treeJson (TreeId tree) = object ["oid" .= tree]
    pullJson (number, pull) =
        object
            [ "number" .= number
            , "state" .= stateText pull.state
            , "baseRefName" .= branchText pull.base
            , "isCrossRepository" .= False
            ]
    stateText :: PrState -> Text
    stateText = \case
        OpenPr -> "OPEN"
        ClosedPr -> "CLOSED"
        MergedPr -> "MERGED"

-- | @main@ alone, at one commit.
repository :: Tracker
repository =
    noTracker
        { repo = acme
        , refs = [(Branch "main", root)]
        , commits = [(root, Double.Commit (TreeId (shaText sha)) [] "Root")]
        }
  where
    root = Sha "1111111111111111111111111111111111111111"

acme :: Repo
acme = Repo "acme" "widgets"
