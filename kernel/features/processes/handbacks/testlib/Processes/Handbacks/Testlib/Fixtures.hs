-- | A worker's message typed against a run, as the specs of hand-backs read it.
module Processes.Handbacks.Testlib.Fixtures (
    next,
    parsed,
    typedFrom,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Processes.Handbacks.Api (
    Handback,
    Refusal,
    Typed,
    parseHandback,
    refusalText,
    typeHandback,
 )
import Run.State (RunState)
import Run.Table (Steps)
import Run.Testlib.RunGen (g)
import Shared.Stored.Id (AgentId, SliceId)
import Shared.Stored.QId (QId (..))
import Shared.Testlib.Spelled (run)
import Shared.Testlib.TaskFixtures (sha)

-- | What the run records of a message handed back by this role at this state.
typedFrom ::
    Maybe AgentId ->
    Steps ->
    Maybe SliceId ->
    RunState ->
    Text ->
    Text ->
    Either Refusal Typed
typedFrom agent roles slice at role message =
    typeHandback
        roles
        g
        at
        (Just sha)
        next
        (AgentRole role)
        agent
        slice
        message
        (parsed message)

-- | The id of the line the hand-back's first event takes.
next :: QId
next = QId run 7

parsed :: Text -> Handback
parsed = either (error . Text.unpack . refusalText) id . parseHandback
