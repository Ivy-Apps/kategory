-- | The door of the work graph: its events and how the log holds them.
module Facts.Workgraph.Api (
    WorkgraphEvent (..),
    workgraphEventType,
    workgraphEventData,
    workgraphEventReaders,
) where

import Facts.Workgraph.Data.Stored.Codec (
    workgraphEventData,
    workgraphEventReaders,
 )
import Facts.Workgraph.Data.Stored.Event (
    WorkgraphEvent (..),
    workgraphEventType,
 )
