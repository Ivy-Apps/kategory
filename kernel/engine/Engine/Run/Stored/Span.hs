-- | An agent's span: how it started, how it ended and what it used.
module Engine.Run.Stored.Span (
    HandoverReason (..),
    AgentGone (..),
    Harness (..),
    parseHarness,
    Model (..),
    namedModel,
    Provider (..),
    SpanStart (..),
    SpanOrigin (..),
    Checkout (..),
    SpanEnding (..),
    closingText,
    Told (..),
    toldWord,
    TokenWord (..),
    Usage (..),
    noTokens,
    Response (..),
    unreported,
    ModelId (..),
    parseModelId,
    isSpawn,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Run.Stored.Concern (Concern)
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Id (SpanId (..))
import Shared.Stored.StepArtifact (NonBlank, Sha (..))
import Shared.Stored.Text (OneLine)

-- | Why the agent hands over: its context is full, the user asked, or it crashed.
data HandoverReason = Context | User | Crash
    deriving stock (Eq, Show, Enum, Bounded)

{- | Why a child run's agent is gone: the child ran @state handover@ for
this reason, or the lead released it (@state record gone@), and why.
-}
data AgentGone
    = HandoverBy HandoverReason
    | Released OneLine
    deriving stock (Eq, Show)

-- | The harness's own name for itself, @claude-code@ or @opencode@: never empty.
newtype Harness = Harness Text
    deriving stock (Eq, Show)

parseHarness :: Text -> Maybe Harness
parseHarness raw = if Text.null raw then Nothing else Just (Harness raw)

{- | A model a request names, as OpenTelemetry's GenAI conventions do
(<https://github.com/open-telemetry/semantic-conventions-genai/blob/main/docs/gen-ai/client-invoke-agent.md>):
@name@ is its provider's own id of it (@gen_ai.request.model@), never
@provider/model@, and its provider (@gen_ai.provider.name@) is none when the
harness does not tell it. A provider names no model alone.
-}
data Model = Model {name :: Text, provider :: Maybe Provider}
    deriving stock (Eq, Show)

{- | The model a request names and its provider, each none when unknown.
Refused, as the provider alone, when it names a provider and no model.
-}
namedModel :: Maybe Text -> Maybe Provider -> Either Provider (Maybe Model)
namedModel name provider = case (name, provider) of
    (Just named, _) -> Right (Just (Model named provider))
    (Nothing, Nothing) -> Right Nothing
    (Nothing, Just alone) -> Left alone

{- | A provider as the harness names it, such as @anthropic@: open, as the
kernel maps no harness's ids to OpenTelemetry's well-known values.
-}
newtype Provider = Provider Text
    deriving stock (Eq, Show)

{- | A subagent as its spawn saw it: its role and that role's family, its
harness, its brief in full, the span of the agent that spawned it, the
model the spawn asked for, and the step the run was at. The family is read
at the spawn, so the fold matches the worker to its fan from the log alone.
-}
data SpanStart = SpanStart
    { role :: AgentRole
    , family :: AgentRole
    -- ^ The role whose fan it joins ("Run.Table"'s 'Run.Table.familyOf'): its own role, unless the list puts it in another's.
    , harness :: Harness
    , brief :: Text
    , parent :: Maybe SpanId
    -- ^ None when the run's lead spawned it, which has no span.
    , model :: Maybe Model
    -- ^ The model the spawn named, when it named one.
    , step :: Maybe StateName
    {- ^ The step the run was at as it spawned, inside its scopes, as
    @step_visits@ spells it. None only on a line from before steps were
    recorded.
    -}
    , checkout :: Checkout
    -- ^ The git checkout the subagent works in, as it spawned.
    , origin :: SpanOrigin
    }
    deriving stock (Eq, Show)

{- | How a span began: its agent was spawned, or an agent whose span ended
started again (a message resumed it) and continues that span's work. A
continuation keeps the role, family, brief, parent and checkout of the span
it continues, and is the same worker: it spends no budget and works no plan
node ('Run.Fold').
-}
data SpanOrigin = Fresh | Continues SpanId
    deriving stock (Eq, Show)

{- | Where a subagent works: in no git repository, or in a checkout (a
worktree's top) at a commit as it spawned (OpenTelemetry's
@vcs.ref.base.revision@). A line from before checkouts were recorded reads
as none.
-}
data Checkout = NoRepo | InRepo AbsPath Sha
    deriving stock (Eq, Show)

{- | How a span ended: its agent handed back, with the token line 1 opened
with and the hand-back in full, or it ended with none. A blocked or failed
hand-back is still one: the token says how it went, not whether it ran. An
agent that stopped with no hand-back ends with its closing message, if it
left one: no step moves on it, but a real hand-back that follows replaces it
('Run.Fold.endSpan').
-}
data SpanEnding = WithHandback Told Text | NoHandback (Maybe Text)
    deriving stock (Eq, Show)

-- | The last text a span's agent left: its hand-back in full, else its closing message.
closingText :: SpanEnding -> Maybe Text
closingText = \case
    WithHandback _ text -> Just text
    NoHandback message -> message

{- | What a hand-back's end event tells of it: the token its line 1 opened
with; that token for a reviewer's hand-back the kernel took with what of it
did not read, its concern; or the kernel's rejection of a reviewer's
hand-back it could not take (events the log refused, or once a malformed
block), with the reason. A rejection counts as @FAILED@, so a retry may
follow. 'Trimmed' is how logs before concerns kept a reviewer's finding
bullets it could not read, each as written: replay only, no code writes it.
-}
data Told
    = Told TokenWord
    | Concerned TokenWord Concern
    | Trimmed TokenWord (NonEmpty Text)
    | Rejected NonBlank
    deriving stock (Eq, Show)

-- | The token the hand-back counts as: a rejected one failed.
toldWord :: Told -> TokenWord
toldWord = \case
    Told word -> word
    Concerned word _ -> word
    Trimmed word _ -> word
    Rejected _ -> FailedWord

-- | The word a hand-back's line 1 opens with, one per hand-back token.
data TokenWord = ReadyWord | NeedsDecisionWord | AwaitWord | BlockedWord | FailedWord
    deriving stock (Eq, Show, Bounded, Enum)

{- | The tokens a span's own requests used, its children's aside. A count the
harness did not report is 'Nothing', never 0. @inputTokens@ includes the
two cache counts. @contextPeakTokens@ is the most context one request sent,
its input with both cache counts: how full the agent's context got.
-}
data Usage = Usage
    { inputTokens :: Maybe Natural
    , outputTokens :: Maybe Natural
    , cacheReadTokens :: Maybe Natural
    , cacheWriteTokens :: Maybe Natural
    , contextPeakTokens :: Maybe Natural
    }
    deriving stock (Eq, Show)

-- | No count reported.
noTokens :: Usage
noTokens = Usage Nothing Nothing Nothing Nothing Nothing

{- | What a span's own requests got back, as its harness reported it at the
span's end: the tokens they used (GenAI's @gen_ai.usage.*@) and the model
that answered them (@gen_ai.response.model@), none when not reported.
-}
data Response = Response {usage :: Usage, responseModel :: Maybe ModelId}
    deriving stock (Eq, Show)

-- | Nothing reported: what a hand-back piped in by hand knows.
unreported :: Response
unreported = Response noTokens Nothing

{- | A model's id as its provider's response names it, such as
@claude-opus-4-1-20250805@: never empty. Not a 'Model': a response names
no provider of its own.
-}
newtype ModelId = ModelId Text
    deriving stock (Eq, Show)

parseModelId :: Text -> Maybe ModelId
parseModelId raw = if Text.null raw then Nothing else Just (ModelId raw)

{- | Whether a span's agent was spawned. A continuation is no spawn (ADR
0026): the same agent works on, as an OpenTelemetry span Link ties a span
to the one it continues, so it counts as no new agent.
-}
isSpawn :: SpanStart -> Bool
isSpawn start = case start.origin of
    Fresh -> True
    Continues _ -> False
