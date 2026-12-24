-- | Items of chief's inbox, for the specs of it and of what a watch prints.
module State.Protocol.InboxGen (samples, r1, agent, row) where

import Data.Time (UTCTime)
import State.FlowName (FlowName (EngineerFlow))
import State.Protocol.Inbox (Item (..), Presence (Idle, NotSeen), Silence (..))
import State.Protocol.LineageGen
import State.Protocol.LiveSessions (Activity (..))
import State.Protocol.Open (Agent (Agent), AgentRun (..), Step (..))
import State.Protocol.Pull (
    Approval (..),
    Block (..),
    PullState (..),
    WhyNoApprover (..),
 )
import State.Protocol.PullGen (headSha)
import State.Protocol.Snapshot (PullRow (..))
import State.Protocol.Waiting (
    Ending (..),
    OpenQuestion (..),
    OverRun (..),
    Relayed (..),
    Root (..),
 )
import State.Run.Ask (QId (..))
import State.Run.Event (StateName (..))
import State.Run.EventGen (run, runId)
import State.Run.Observation (ErrorKind (RateLimited))
import State.Step.Artifact (Repo (..))

-- | One item of each kind that wakes chief.
samples :: [Item]
samples =
    [ QuestionItem (openQuestion (QId run 3) Nothing)
    , AgentItem r1 (agent (Asking "Ok?") (Just (at 3)))
    , AgentItem r1 (agent (AtDialog "permission") (Just (at 3)))
    , UnmovedItem
        (Relayed r1 Nothing (openQuestion (QId run 3) Nothing).question 4 (at 4) 4)
    , LostLead r1 3 True
    , LostLead r1 3 False
    , QuietLead r1 3
    , OverItem (OverRun r1 Nothing EndFinished) 3 NotSeen
    , OverItem (OverRun r1 Nothing EndStopped) 3 NotSeen
    , ErroredItem r1 3 RateLimited "limit"
    , QuietItem r1 NoPlanQuestion (at 3) (Idle Nothing)
    , QuietItem r1 Still (at 4) (Idle Nothing)
    , QuietItem r1 StillSixHours (at 4) (Idle Nothing)
    ]
        <> [ PullItem (row state) (Idle Nothing)
           | state <-
                [ Merged (at 3)
                , Conflicting
                , Red (pure "ci")
                , Commented (at 3)
                , Ready
                , Blocked ByRule
                , Approved (Approval headSha (at 3)) []
                ]
           ]
        <> [ SlowCheck (row ChecksRunning) (Idle Nothing)
           , MainRed (Repo "acme" "api") headSha
           , PrNotFound one
           , ApproverMissing NotNamed
           , SessionsUnread (at 3) "why"
           , GitHubUnread (at 3) "why"
           ]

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
