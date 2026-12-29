-- | Items of chief's inbox, for the specs of it and of what a watch prints.
module Processes.Chief.Testlib.InboxGen (samples, mergeFirst, r1, agent, row) where

import Data.Maybe (fromMaybe)
import Data.Time (UTCTime)
import Engine.Graph.Stored.StateName (StateName (..))
import Facts.Roadmap.Api (Standing (MergeFirst, NoDraftPr))
import Facts.Roadmap.Testlib.Fixtures (lower)
import Processes.Chief.Data.Derived.LiveSessions (Activity (..))
import Processes.Chief.Logic.Inbox (
    Answerer (..),
    Item (..),
    MayRevive (..),
    Presence (Idle, NotSeen),
    Silence (..),
 )
import Processes.Chief.Logic.Open (Agent (Agent), AgentRun (..), Step (..))
import Processes.Chief.Logic.Pull (
    Approval (..),
    Block (..),
    PullState (..),
    WhyNoApprover (..),
 )
import Processes.Chief.Logic.Snapshot (PullRow (..))
import Processes.Chief.Logic.Waiting (
    Ending (..),
    OpenQuestion (..),
    OverRun (..),
    Relayed (..),
    Root (..),
 )
import Processes.Chief.Testlib.LineageGen
import Processes.Chief.Testlib.PullGen (headSha)
import Processes.Hooks.Data.Stored.Observation (ErrorKind (RateLimited))
import Processes.RoadmapWatch.Api (Wake, wakeOf)
import Shared.Stored.FlowName (FlowName (EngineerFlow))
import Shared.Stored.QId (QId (..))
import Shared.Stored.StepArtifact (Repo (..))
import Shared.Testlib.Spelled (run, runId)

-- | One item of each kind that wakes chief.
samples :: [Item]
samples =
    [ QuestionItem asked ChiefOnProof
    , AgentItem r1 (since3 (Asking "Ok?")) True
    , AgentItem r1 (since3 (Asking "Ok?")) False
    , AgentItem r1 (since3 (AtDialog "permission")) False
    , UnmovedItem (Relayed r1 Nothing asked.question 4 (at 4) 4)
    , LostLead r1 3 OnChiefsWord
    , LostLead r1 3 OnUsersWord
    , QuietLead r1 3
    , OverItem (OverRun r1 Nothing EndFinished []) 3 NotSeen True
    , OverItem (OverRun r1 Nothing stoppedShort []) 3 NotSeen True
    , OverItem (OverRun r1 Nothing stoppedShort []) 3 NotSeen False
    , ErroredItem r1 3 RateLimited "limit"
    , QuietItem r1 leadSession NoPlanQuestion (at 3) (Idle Nothing) False
    , QuietItem r1 leadSession Still (at 4) (Idle Nothing) False
    , QuietItem r1 leadSession (StillSixHours (at 4)) (at 4) (Idle Nothing) False
    ]
        <> map
            (\state -> PullItem (row state) (Idle Nothing) OnChiefsWord)
            [ Merged (at 3)
            , Conflicting
            , Red (pure "ci")
            , Commented (at 3)
            , Ready
            , Blocked ByRule
            , Blocked BehindMain
            , Approved (Approval headSha (at 3)) []
            ]
        <> [ SlowCheck (row ChecksRunning) (Idle Nothing) OnChiefsWord
           , MainRed (Repo "acme" "api") headSha
           , PrNotFound one
           , mergeFirst
           , RoadmapItem (waiting NoDraftPr) Nothing "open its draft PR"
           , ApproverMissing NotNamed
           , SessionsUnread (at 3) "why"
           , GitHubUnread (at 3) "why"
           ]
  where
    asked = openQuestion (QId run 3) Nothing
    since3 activity = agent activity (Just (at 3))

-- | The lower item of the roadmap's fixtures, its PR the next to merge.
mergeFirst :: Item
mergeFirst = RoadmapItem (waiting MergeFirst) (Just one) "chief merge it"

-- | The wake of the lower item when it stands so.
waiting :: Standing -> Wake
waiting standing =
    fromMaybe
        (error ("no wake for " <> show standing))
        (wakeOf (at 3) (at 3) mempty lower standing)

r1 :: Root
r1 = Root (runId "r1") EngineerFlow Nothing

agent :: Activity -> Maybe UTCTime -> Agent
agent activity = Agent (InRun r1 (AtStep (StateName "context"))) activity leadSession Nothing

row :: PullState -> PullRow
row state =
    PullRow
        { state
        , root = r1
        , session = Just leadSession
        , ending = Nothing
        , url = one
        , head = headSha
        , going = 0
        }
