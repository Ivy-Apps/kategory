-- | A subagent's hand-back: the run it goes to or where it waits, whether the run follows it, and its denial.
module Processes.Hooks.Logic.Handback (
    Delivery (..),
    delivery,
    wantRun,
    followedAt,
    HandbackVerdict (..),
    handbackVerdict,
    HandbackSpan (..),
    spanEnd,
    handbackAsked,
    stopTold,
) where

import Data.Maybe (isJust)
import Data.Text (Text)
import Engine.Graph.Graph (Metered (..), OpenGraph)
import Engine.Graph.Stored.AgentRole (AgentRole)
import Engine.Run.Stored.Span (SpanEnding)
import Engine.Run.Stored.Span qualified as Event (Response (..), unreported)
import Processes.Handbacks.Api (
    ReadAhead (..),
    Refusal (..),
    RefusalCase (..),
    refusalText,
 )
import Processes.Hooks.Data.Derived.Event qualified as Hook
import Processes.Hooks.Data.Derived.HookName (HookName (..))
import Processes.Hooks.Data.Derived.Job (Job (..), Want (..))
import Processes.Hooks.Data.Stored.Observation (Observation (HandbackRefused))
import Processes.Hooks.Logic.Binding (Slot, SpanLink (..))
import Processes.Hooks.Logic.Hook (wants)
import Processes.Hooks.Logic.Role (
    atStep,
    runsNoStep,
    runsStep,
    spawnedBeside,
 )
import Processes.Hooks.Logic.Source (spanEndedSource, spanReplacedSource)
import Run.Event (Event (..), Source (..))
import Run.Fold (Open (..), forks, leadsChildRuns, ledger)
import Run.Fold qualified as Fold
import Run.State (RunState (..))
import Run.State qualified as State
import Run.Table (Steps, familyOf)
import Shared.Stored.Id (Key (..), RunId, SpanId (..))
import Shared.Stored.StepArtifact (Sha)

-- | Where a want goes: to the caller's run, or into its slot's stash to wait for its binding.
data Delivery = ToRun | Stash Slot
    deriving stock (Eq, Show)

{- | A subagent's hand-back seen before its spawner's hook bound it (a step
runner's) or linked its span (any other's) waits in its stash, which that hook
replays; every other want goes to the caller's run. A subagent with no slot
(no store) has nowhere to wait: its run is none.
-}
delivery ::
    Want -> Key -> Maybe Slot -> Maybe RunId -> Maybe SpanLink -> Delivery
delivery want key slot bound linked = case want of
    HandedBack {} -> waits bound
    SpanHandback {} -> waits linked
    ResumeRun _ -> ToRun
    SpawnRole {} -> ToRun
    StartsSpan _ -> ToRun
    ContextGrew {} -> ToRun
  where
    waits :: Maybe a -> Delivery
    waits found = case (key, found) of
        (AgentKey _, Nothing) -> maybe ToRun Stash slot
        (AgentKey _, Just _) -> ToRun
        (Main, _) -> ToRun

{- | The run a want from a slot answers to: a lead's hand-back to the run
its span is in, none before its spawner's hook linked it ('delivery' stashes
it), and every other want to the bound run. A lead's own init bound its slot
to the run it leads (@led@), which its hand-back is not part of: that run's
own hand-back may have removed its worktree already.
-}
wantRun :: Want -> Maybe RunId -> Maybe RunId -> Maybe SpanLink -> Maybe RunId
wantRun want led bound linked = case want of
    HandedBack {}
        | isJust led && led == bound -> (.run) <$> linked
        | otherwise -> bound
    SpanHandback {} -> bound
    ResumeRun _ -> bound
    SpawnRole {} -> bound
    StartsSpan _ -> bound
    ContextGrew {} -> bound

{- | Whether the run records this step runner's hand-back: one also spawned
beside the advice, or leading the run's child runs, only while the run is at
a step the role runs, or while the flow forks its step and the run's 'ledger'
has a child of its role open, wherever the run is; one of no step of this flow
('runsNoStep') never. A child run records its own in its parent's run, so its
lead's own hand-back past that child's await is no step's: it ends the lead's
span alone (a review-lead's, once the run is at pick).
-}
followedAt :: Steps -> OpenGraph -> RunState -> AgentRole -> Bool
followedAt steps g state role =
    not onlyAtItsStep || atStep runsIt state.at || (childOpen && forksIt)
  where
    onlyAtItsStep =
        spawnedBeside steps role
            || leadsChildRuns g family
            || runsNoStep steps g role
    childOpen = any ((== family) . (.family)) (ledger g state)
    forksIt = any (runsIt . (.step)) (forks g state)
    family = familyOf steps role
    runsIt = runsStep steps role

-- | What a worker's refused hand-back meets at its hook: let through, or denied with what the worker fixes.
data HandbackVerdict
    = LetThrough
    | DenyOnce Text
    deriving stock (Eq, Show)

{- | A worker's hand-back whose line 1 opens with no token is denied once,
so the worker itself calls again with a token: only while the log, read
before this refusal is written, holds no refusal of this agent's. Any other
refusal, or any retry, is let through, and the lead settles it as before.
-}
handbackVerdict :: Key -> [Event] -> RefusalCase -> HandbackVerdict
handbackVerdict key logged = \case
    NoTokenCase
        | refusedBefore -> LetThrough
        | otherwise ->
            DenyOnce
                ( "The hand-back is refused: "
                    <> refusalText NoToken
                    <> ".\nHand back again, line 1 opening with one of them.\n"
                )
    NoAreaCase -> LetThrough
    NoSimplifiedCase -> LetThrough
    NotAwaitableCase -> LetThrough
    WhyCase -> LetThrough
  where
    refusedBefore = key `elem` [by | Observed (HandbackRefused by _ _ _ _) <- logged]

{- | The span's end so, with its id, when 'Fold.endSpan' takes it: logged
once ('spanEndedSource'), and once more for a real hand-back replacing the
hand-back-less end it had ('spanReplacedSource').
-}
spanEnd ::
    RunState ->
    SpanId ->
    SpanEnding ->
    Event.Response ->
    Maybe Sha ->
    Maybe (Source, Event)
spanEnd state span' spanEnding usage head' =
    (endSource,) <$> Fold.endSpan state span' spanEnding usage head'
  where
    endSource
        | State.spanOpen state span' = spanEndedSource state.run span'
        | otherwise = spanReplacedSource state.run span'

-- | What a stashed hand-back asks of a run: none for an event that is no hand-back.
handbackAsked :: Steps -> Hook.HookEvent -> Maybe Want
handbackAsked steps event =
    either (const Nothing) (>>= asked) (wants steps HandbackHook event)
  where
    asked = \case
        Asks want -> Just want
        Binds _ -> Nothing
        Routes _ -> Nothing
        Begins _ -> Nothing
        Ends _ -> Nothing
        Sends _ -> Nothing
        Records _ -> Nothing
        Saves _ -> Nothing

-- | A stashed stop's closing message and usage: none for an event that is no stop.
stopTold :: Hook.HookEvent -> Maybe (Maybe Text, Event.Response)
stopTold = \case
    Hook.AgentStop _ _ usage message _ _ _ -> Just (message, usage)
    -- A failed agent's stashed error ends its span as a stop with no message.
    Hook.AgentError {} -> Just (Nothing, Event.unreported)
    Hook.SessionStart _ _ -> Nothing
    Hook.BeforeTool {} -> Nothing
    Hook.AfterTool {} -> Nothing
    Hook.AgentStart _ -> Nothing
    Hook.PromptExpansion {} -> Nothing
    Hook.SessionEnd {} -> Nothing
    Hook.ToolDenied {} -> Nothing

-- | What is read of a hand-back's span before its run is locked.
data HandbackSpan = HandbackSpan
    { link :: SpanLink
    , head :: Maybe Sha
    , ahead :: ReadAhead
    }
