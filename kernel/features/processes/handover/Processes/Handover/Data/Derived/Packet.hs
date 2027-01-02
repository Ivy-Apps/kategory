-- | The items of the resume packet: what each one names, what it costs to load, and its digests.
module Processes.Handover.Data.Derived.Packet (
    Item (..),
    ItemRef (..),
    Note (..),
    Span (..),
    Cost (..),
    Digest (..),
    Freshness (..),
    itemSeq,
    costTokens,
) where

import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole)
import Facts.Notes.Api (Fact, Instruction, Reading)
import Numeric.Natural (Natural)
import Processes.Handover.Data.Stored.SelfResume (Tokens (..))
import Shared.Stored.Artifact (FileArtifact, Uri, UrlKind)
import Shared.Stored.Id (SpanId (..))
import Shared.Stored.Tier (Tier)

-- | One thing a fresh agent may load: its tier, its cost and its digests.
data Item = Item
    { ref :: ItemRef
    , tier :: Tier
    , cost :: Cost
    , digests :: [Digest]
    -- ^ The digests listed under it, newest first.
    }
    deriving stock (Eq, Show)

{- | An item, by the line that names it, with what the packet prints of it.
A file is one item per path: its newest snapshot, so a re-snapshot never
adds a second.
-}
data ItemRef
    = NoteItem Natural Note
    | FileItem Natural FileArtifact
    | UrlItem Natural UrlKind Uri
    | InstructionItem Natural Instruction
    | SpanItem Span
    | MessageItem Natural Reading
    | FactItem Natural Fact
    deriving stock (Eq, Show)

data Note = Note {topic :: Text, text :: Text}
    deriving stock (Eq, Show)

-- | A subagent's span: its role, the seq of the last line that ended it, and its brief and hand-back bytes.
data Span = Span
    {spanId :: SpanId, role :: AgentRole, ended :: Maybe Natural, bytes :: Natural}
    deriving stock (Eq, Show)

-- | What an item costs to load: a URL has no bytes the run kept.
data Cost = Sized Tokens | Unsized
    deriving stock (Eq, Show)

-- | A digest of an item: its newest snapshot, by seq, and whether its source moved on.
data Digest = Digest {seq :: Natural, file :: FileArtifact, freshness :: Freshness}
    deriving stock (Eq, Show)

-- | 'Stale': the source's path has a snapshot newer than the one the digest derives from.
data Freshness = Fresh | Stale
    deriving stock (Eq, Show)

-- | The line an item is named by: a span's start.
itemSeq :: ItemRef -> Natural
itemSeq = \case
    NoteItem n _ -> n
    FileItem n _ -> n
    UrlItem n _ _ -> n
    InstructionItem n _ -> n
    SpanItem s -> s.spanId.spanSeq
    MessageItem n _ -> n
    FactItem n _ -> n

-- | An item's tokens, none for an unsized one.
costTokens :: Cost -> Natural
costTokens = \case
    Sized tokens -> tokens.tokenCount
    Unsized -> 0
