-- | Events of the spans and children a test's lead spawns.
module Run.Testlib.SpanLines (
    childSpawned,
    leadSpawn,
    leadSpan,
    agentBegan,
) where

import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Child (Child (..))
import Engine.Run.Stored.Event (EngineEvent (..))
import Engine.Run.Stored.Principal (ChildTask (..))
import Engine.Run.Stored.Span (
    Checkout (..),
    Harness (..),
    SpanOrigin (..),
    SpanStart (..),
 )
import Facts.Workgraph.Api (WorkgraphEvent (..))
import Run.Event
import Shared.Testlib.Spelled (runId)

-- | The child engineer an architect spawns on 'Run.Testlib.RunGen.spawnPrompt'.
childSpawned :: Event
childSpawned = OfWorkgraph (Spawned (Child (runId "c1") Untasked "/wt/c1"))

-- | The lead's own spawn of this role: its span under no other.
leadSpawn :: AgentRole -> Event
leadSpawn = leadSpan Fresh

-- | A span of the lead's own, begun this way.
leadSpan :: SpanOrigin -> AgentRole -> Event
leadSpan origin role = agentBegan origin role "Work."

-- | A span of this role, begun this way with this brief, its parent and model unreported.
agentBegan :: SpanOrigin -> AgentRole -> Text -> Event
agentBegan origin role brief =
    OfEngine
        ( SpanStarted
            SpanStart
                { role
                , family = role
                , harness = Harness "claude-code"
                , brief
                , parent = Nothing
                , model = Nothing
                , step = Nothing
                , checkout = NoRepo
                , origin
                }
        )
