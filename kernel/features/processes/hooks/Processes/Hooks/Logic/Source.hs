-- | The ids of what the hooks log, so a hook fired twice logs once, and what a log holds under them.
module Processes.Hooks.Logic.Source (
    hookSources,
    handbackRefusedSource,
    lineSource,
    factSource,
    unheldLines,
    spanStartedSource,
    spanEndedSource,
    spanReplacedSource,
    selfResumeSource,
    observedSource,
    chiefSentSource,
    sliceSentSource,
    sliceStoppedSource,
    observedInputSources,
    archivedInput,
    agentEndedSource,
    agentReturnedSource,
    spanBoundSource,
    goneSource,
    handedUpSources,
    ParentChild (..),
    answeredDownSource,
    parkedDownSource,
    childSpawnedSource,
    childReopenedSource,
    spanOfCall,
    spanContinuedSource,
    loggedAlready,
    plannedSource,
    messageSource,
) where

import Control.Applicative ((<|>))
import Data.Foldable (toList)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Engine.Graph.Stored.AgentRole (AgentRole (..), roleText)
import Engine.Run.Stored.Decision (Decision (Decision))
import Engine.Run.Stored.Decision qualified as Decision (DecidedBy (Worker))
import Engine.Run.Stored.Event (EngineEvent (..))
import Engine.Run.Stored.Weight (Weight (..))
import Facts.Gaps.Api (
    Gap (..),
    GapEvent (Gapped),
    GapLine (WellFormed),
    gapLineText,
 )
import Facts.Notes.Api (MessageId (..))
import Facts.Notes.Api qualified as Notes
import Numeric.Natural (Natural)
import Processes.Handbacks.Api (LoggedLine (..), lineEvent)
import Processes.Handover.Api (SelfResume, selfResumeType)
import Processes.Hooks.Data.Derived.Call (Agent (..))
import Processes.Hooks.Data.Stored.Denial (ToolCallId (..))
import Processes.Hooks.Data.Stored.Observation (
    Observation (DecisionMade),
    observationLine,
    observationType,
 )
import Processes.Hooks.Logic.Binding (SpanLink (..))
import Run.Event (Envelope (..), Event (..), Source (..), eventType)
import Shared.Id (digestOf)
import Shared.Stored.Id (
    AgentId (..),
    RunId,
    SessionId,
    SpanId (..),
    runIdText,
    sessionText,
 )
import Shared.Stored.QId (QId, qidText)
import Shared.Stored.StepArtifact (nonBlankText)
import Shared.Stored.Text (OneLine, oneLineText, verbatimText)
import Shared.Stored.Words (tshow)

{- | The ids of a hook's records, one per event it appends, in order: a hash
of the run, the agent and its message, so the same hand-back seen twice
appends once (#360 call 18).
-}
hookSources :: RunId -> Agent -> AgentRole -> Text -> [Source]
hookSources run agent (AgentRole role) message =
    [ hookId
        [ runIdText run
        , maybe "" (.agentIdText) agent.agentId
        , role
        , message
        , tshow n
        ]
    | n <- [0 :: Int ..]
    ]

{- | The id of a hand-back's refusal ('Processes.Hooks.Data.Stored.Observation.HandbackRefused'):
logged once per message, apart from 'hookSources', so a later replay of the
same message is never read as logged already ('loggedAlready').
-}
handbackRefusedSource :: RunId -> Maybe AgentId -> AgentRole -> Text -> Source
handbackRefusedSource run agent (AgentRole role) message =
    hookId
        [ runIdText run
        , maybe "" (.agentIdText) agent
        , role
        , message
        , "handback_refused"
        ]

{- | The id of the event a hand-back's line logs, apart from 'hookSources':
keyed on the line, not the message, so a retry in other words logs it once.
-}
lineSource :: RunId -> Maybe AgentId -> LoggedLine -> Source
lineSource run agent line =
    hookId ([runIdText run, maybe "" (.agentIdText) agent] <> lineKey line)

-- | The id of a fact: its text alone, so a run keeps the same words once, whoever brings them.
factSource :: RunId -> Notes.Fact -> Source
factSource run fact = hookId [runIdText run, verbatimText fact.text, "fact"]

{- | The lines the log does not hold yet from another caller. A lead pipes a
hand-back in with no agent id, so there a role's line equals the same line
from any agent of that role. A line this caller logged itself needs no rule:
its 'lineSource' is logged, so the log skips it.
-}
unheldLines ::
    RunId -> Maybe AgentId -> NonEmpty Envelope -> [LoggedLine] -> [LoggedLine]
unheldLines run agent envelopes = filter (not . held)
  where
    held line = case agent of
        Just _ -> lineSource run Nothing line `elem` fmap (.source) envelopes
        Nothing -> lineKey line `elem` keys
    keys = map lineKey (mapMaybe (lineOf . (.event)) (toList envelopes))

{- | What names a line in its run: its role, its event's type and its words,
free text last. A gap's area is left out: the run may have moved on before a retry.
-}
lineKey :: LoggedLine -> [Text]
lineKey line = case line of
    LoggedGap gap ->
        [ roleText gap.reporter
        , logged
        , gapLineText (WellFormed gap.source gap.kind gap.severity gap.text)
        ]
    LoggedDecision role weight said ->
        [roleText role, logged, weightKey weight, verbatimText said]
  where
    logged = eventType (lineEvent line)
    weightKey = \case
        Routine -> "routine"
        Important -> "important"

-- | The line an event could have been logged from: a gap, or a worker's decision.
lineOf :: Event -> Maybe LoggedLine
lineOf event = gap <|> decision
  where
    gap = do
        OfGap (Gapped found) <- Just event
        Just (LoggedGap found)
    decision = do
        Observed (DecisionMade (Decision (Decision.Worker role) weight said)) <-
            Just event
        Just (LoggedDecision role weight said)

{- | The id of a span's start: a hash of the run and the call that spawned
it, so a spawn hook fired twice logs once and calls spawned in one message
log one each.
-}
spanStartedSource :: RunId -> ToolCallId -> Source
spanStartedSource run (ToolCallId toolCall) =
    hookId [runIdText run, toolCall, "span_started"]

-- | The id of a span's end, however it ended: a span ends once, whichever hook fired first.
spanEndedSource :: RunId -> SpanId -> Source
spanEndedSource run ended =
    hookId [runIdText run, tshow ended.spanSeq, "span_ended"]

{- | The id of a real hand-back's end replacing the hand-back-less end a
span had ('Run.Fold.endSpan'): logged once, as the first end is.
-}
spanReplacedSource :: RunId -> SpanId -> Source
spanReplacedSource run ended =
    hookId [runIdText run, tshow ended.spanSeq, "span_replaced"]

{- | The id of a self-resume step a tool's call logged: logged once,
however often its hook fires. A call with no id logs it as the CLI does.
-}
selfResumeSource :: RunId -> Maybe ToolCallId -> SelfResume -> Source
selfResumeSource run toolCall step = case toolCall of
    Just (ToolCallId made) -> hookId [runIdText run, made, selfResumeType step]
    Nothing -> Cli

{- | The id of an observation a tool's call logged, by what it observed:
logged once, however often its hook fires. A call with no id logs it as the
CLI does.
-}
observedSource :: RunId -> Maybe ToolCallId -> Observation -> Source
observedSource run toolCall seen = case toolCall of
    Just (ToolCallId made) ->
        hookId [runIdText run, made, observationType seen, observationLine seen]
    Nothing -> Cli

-- | The id of a message chief's call sent: logged once, however often its hook fires.
chiefSentSource :: RunId -> ToolCallId -> Source
chiefSentSource run (ToolCallId toolCall) =
    hookId [runIdText run, toolCall, "chief_acted"]

-- | The id of what the person said, in this run: logged once, whichever hook reads it first.
messageSource :: RunId -> MessageId -> Source
messageSource run (MessageId message) =
    hookId [runIdText run, nonBlankText message, "user_message"]

-- | The id of a slice's worker sent by a spawn call: logged once, however often the spawn hook fires.
sliceSentSource :: RunId -> ToolCallId -> Source
sliceSentSource run (ToolCallId toolCall) =
    hookId [runIdText run, toolCall, "slice_spawned"]

-- | The id of a slice's worker stopped with its span: logged once, as the span's end is.
sliceStoppedSource :: RunId -> SpanId -> Source
sliceStoppedSource run stopped =
    hookId [runIdText run, tshow stopped.spanSeq, "slice_stopped"]

{- | The ids of what a hook's input told, one per observation, in order: a
hash of the whole input, so a hook fired twice logs nothing new.
-}
observedInputSources :: Text -> [Source]
observedInputSources input =
    [hookId [input, tshow n, "observed"] | n <- [0 :: Int ..]]

{- | The input an archived session's end is keyed on ('observedInputSources'),
as no hook tells it. The time makes a session resumed and ended again a second end.
-}
archivedInput :: SessionId -> UTCTime -> Text
archivedInput session at =
    Text.unwords ["chief archive", sessionText session, tshow at]

-- | The id of a child run's agent ended without a hand-back, in the child's log.
agentEndedSource :: RunId -> AgentId -> Source
agentEndedSource run agent =
    hookId [runIdText run, agent.agentIdText, "agent_ended"]

-- | The id of a child run's agent ended, in its parent's log.
agentReturnedSource :: RunId -> AgentId -> Source
agentReturnedSource parent agent =
    hookId [runIdText parent, agent.agentIdText, "agent_returned"]

-- | The id of an agent's 'Engine.Run.Stored.Event.SpanBound' to a span: logged once per span and agent.
spanBoundSource :: SpanLink -> AgentId -> Source
spanBoundSource link agent =
    hookId
        [runIdText link.run, tshow link.spanId.spanSeq, agent.agentIdText, "span_bound"]

-- | The id, in the parent's log, of a child's agent gone: one per handover, by its line in the child's log.
goneSource :: RunId -> Natural -> Source
goneSource child handoverSeq =
    hookId [runIdText child, tshow handoverSeq, "gone"]

{- | The ids, in the parent's log, of a child's hand-back, one per event it
appends, in order: a hash of the child and what makes the hand-back one.
-}
handedUpSources :: RunId -> Text -> [Source]
handedUpSources child once =
    [hookId [runIdText child, once, tshow n] | n <- [0 :: Int ..]]

-- | A run and one it spawned: named, as swapped they hash to another id.
data ParentChild = ParentChild {parent :: RunId, child :: RunId}

-- | The id of an answer written down in the asking child's log: a retry appends it once.
answeredDownSource :: ParentChild -> QId -> Source
answeredDownSource link qid =
    hookId [runIdText link.parent, qidText qid, runIdText link.child]

-- | 'answeredDownSource' of a park: its reason makes a later park, or the answer, new.
parkedDownSource :: ParentChild -> QId -> OneLine -> Source
parkedDownSource link qid why =
    hookId
        [ runIdText link.parent
        , qidText qid
        , runIdText link.child
        , "parked"
        , oneLineText why
        ]

-- | The id of a child's @spawned@ in its parent's log: a retried init appends it once.
childSpawnedSource :: ParentChild -> Source
childSpawnedSource link = hookId [runIdText link.parent, runIdText link.child]

-- | The id of a child's @reopened@, by the line of the stop it undoes, if any: one per stop.
childReopenedSource :: ParentChild -> Maybe Natural -> Source
childReopenedSource link stopSeq =
    hookId
        [ runIdText link.parent
        , runIdText link.child
        , maybe "" tshow stopSeq
        , "reopened"
        ]

-- | The span this call started in these lines, if it did ('spanStartedSource').
spanOfCall :: (Foldable t) => RunId -> ToolCallId -> t Envelope -> Maybe SpanId
spanOfCall run toolCall logged =
    SpanId . (.seq)
        <$> find ((== spanStartedSource run toolCall) . (.source)) logged

{- | The id of a continuation's start: a hash of the run, the agent and the
span it continues, so a start hook fired twice logs one, and each later
continuation of the agent, of the span before it, logs its own.
-}
spanContinuedSource :: RunId -> AgentId -> SpanId -> Source
spanContinuedSource run agent continued =
    hookId
        [ runIdText run
        , agent.agentIdText
        , tshow continued.spanSeq
        , "span_continued"
        ]

{- | The id these parts hash to. The logs hold it: another part, order or
spelling logs an old record a second time.
-}
hookId :: [Text] -> Source
hookId = Hook . digestOf

{- | A hand-back the log holds already: its first record's id is logged. The
hook then records nothing, not even a refusal of the step it moved past.
-}
loggedAlready :: NonEmpty Envelope -> [Source] -> Bool
loggedAlready envelopes = \case
    source : _ -> any ((== source) . (.source)) envelopes
    [] -> False

{- | Who writes an event a command planned: the CLI, but a span's end is
keyed on its span as the hook keys it ('spanEndedSource'), so the store
logs it once, whoever ends the span first. A command ends only an open span
('Fold.returnOf'), never one a hand-back replaces. A fact is keyed on its
text ('factSource').
-}
plannedSource :: RunId -> Event -> Source
plannedSource run event =
    fromMaybe Cli . listToMaybe $
        [spanEndedSource run ended | OfEngine (SpanEnded ended _ _ _) <- [event]]
            <> [factSource run fact | OfNote (Notes.FactLogged fact) <- [event]]
