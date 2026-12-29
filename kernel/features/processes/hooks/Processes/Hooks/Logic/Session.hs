{- | A session on its run: how the run keeps it, whether it must take the run
over, the agents a restart lost, and when the hooks stay silent.
-}
module Processes.Hooks.Logic.Session (
    sessionOf,
    initSession,
    awaitsTakeOver,
    atWork,
    silent,
    restartOf,
    restartAtBind,
    drainOf,
) where

import Control.Monad (guard)
import Data.List.NonEmpty (NonEmpty, nonEmpty, toList)
import Data.Maybe (isJust, listToMaybe)
import Engine.Graph.Step (SomeOutcome (..))
import Engine.Run.Stored.Event (EngineEvent (Restarted), Session (..))
import Engine.Run.Stored.Span (Model)
import Facts.Delivery.Api (Readiness (..))
import Facts.Workgraph.Api (Outcome (DraftDone))
import Processes.Handover.Api (
    AtWork (..),
    Drain (..),
    Takeover (..),
    childLeadTasks,
    lastTaker,
    takeoverOf,
 )
import Processes.Hooks.Data.Derived.Call (Agent (..), Call (..), Opened (..))
import Processes.Hooks.Logic.Role (tracked)
import Run.Catalog (AnyOutcome (..), Layer (..))
import Run.Claim (Claim (..), latestClaim, linesAfter)
import Run.Event (Envelope (..), Event (HandedOver, OfEngine, Took))
import Run.Fold (unvoided)
import Run.State (RunState (..), Worker (..), over)
import Run.Table (Steps)
import Shared.Stored.Id (SessionId)
import Shared.Stored.StepArtifact (Branch, DraftPr (..))
import Shared.Stored.Trigger (StartSource (..), Trigger (..))

-- | The session as its run keeps it ('SessionStarted').
sessionOf :: Call -> Opened -> Session
sessionOf call opened =
    Session
        { harness = call.harness
        , transcript = call.transcript
        , launchDir = call.launchDir
        , trigger = ByHarness opened.source
        , model = opened.model
        }

{- | The session a bind by @state init@ starts on its run: the caller's, by
its own facts and the model its session started with, unless the caller
names no session or the run's latest bind is the caller's already
('latestClaim'). A bind after another session's takes the run over from it,
so it is logged again. So does another agent's of the same session, once the
run was handed over since. A subagent's bind names it: it leads a child run.

Known gap: a fresh subagent that runs @state init --resume@ on a child run its
session already bound, with no handover since, logs nothing, and its tokens
stay with its span's run.
-}
initSession ::
    (Foldable t) => Call -> Maybe Model -> t Envelope -> Maybe Session
initSession call model logged = do
    session <- call.session
    guard (all (yieldsTo session) (latestClaim logged))
    pure
        Session
            { harness = call.harness
            , transcript = call.transcript
            , launchDir = call.launchDir
            , trigger = ByInit agent
            , model
            }
  where
    agent = call.agent >>= (.agentId)
    yieldsTo session claim =
        session /= claim.session
            || (agent /= claim.agent && handedOverSince claim logged)

{- | Whether the caller must take the run over before it drives it: another
session led it, by a bind or a @taken_over@, and it was handed over since
('NotTaken'), so the run waits for a successor's own @state init --resume@,
which logs the restart that tells the advice its agents are gone. Its
predecessor and a caller of no known session are never held: a missed hook or
env never blocks.
-}
awaitsTakeOver :: Maybe SessionId -> [Envelope] -> Bool
awaitsTakeOver caller logged = case takeoverOf logged of
    NotTaken leader -> or ((/=) <$> caller <*> leader)
    PagesDue _ _ -> False
    NothingDue -> False

-- | Whether the run was handed over since this bind.
handedOverSince :: (Foldable t) => Claim -> t Envelope -> Bool
handedOverSince claim logged =
    or [True | HandedOver _ <- (.event) <$> linesAfter claim logged]

{- | The run's workers of a tracked role, oldest first: those the lead hands
back and restarts after. A span of another role, an Explore agent's, holds
neither.
-}
atWork :: Steps -> RunState -> [Worker]
atWork steps state = filter (tracked steps . (.role)) state.workers

{- | The hooks stay silent on a run that is over, bound by its draft PR to
another branch than HEAD's (@Nothing@: a detached HEAD), or whose drafted PR
GitHub reports merged or closed (@Nothing@: no PR read).
-}
silent ::
    Maybe Branch -> Maybe Readiness -> NonEmpty Envelope -> RunState -> Bool
silent headBranch readiness envelopes state =
    over state
        || any
            (\bound -> Just bound /= headBranch || prOver)
            (boundBranch envelopes)
  where
    prOver = case readiness of
        Just IsMerged -> True
        Just IsClosed -> True
        Just IsDraft -> False
        Just IsReady -> False
        Nothing -> False

-- | The branch of the run's latest draft PR not voided, as GitHub reported it.
boundBranch :: NonEmpty Envelope -> Maybe Branch
boundBranch envelopes =
    listToMaybe
        [ draft.branch
        | Envelope
            { event = Took _ (AnyOutcome BuildLayer (SomeOutcome _ _ (DraftDone draft)))
            } <-
            reverse . fst . unvoided $ toList envelopes
        ]

{- | What a session start records: a fresh or resumed session lost every
agent the lead had at work, its workers too, so the advice sends them again;
a compacted or cleared one lost none, as Claude Code keeps background agents
across both. A run with no agent at work records nothing.
-}
restartOf :: Steps -> StartSource -> RunState -> Maybe Event
restartOf steps source state = case source of
    Startup -> lost
    Resumed -> lost
    Compact -> Nothing
    Clear -> Nothing
  where
    lost = case drainOf steps state of
        Drained -> Nothing
        Busy _ -> Just (OfEngine Restarted)

{- | What a bind by @state init@ ('initSession') records beside its session: a
new session lost the run's agents at work, as a fresh start does. A successor
in the session that took the run over last ('lastTaker', from its kept lines),
by a bind or with none, lost none: they live on in that session. A takeover
that names no session tells nothing, so the last one that names its session
counts.
-}
restartAtBind ::
    Steps -> Maybe SessionId -> [Envelope] -> RunState -> Maybe Event
restartAtBind steps session logged state = do
    guard (lastTaker (filter (isJust . (.session)) logged) /= session)
    restartOf steps Startup state

-- | The agents the run's lead sent that are at work: a step's workers, then the child leads of its fan-outs.
drainOf :: Steps -> RunState -> Drain
drainOf steps state =
    maybe Drained Busy . nonEmpty $
        map WorkerAtWork (atWork steps state)
            <> map ChildLeadAtWork (childLeadTasks state)
