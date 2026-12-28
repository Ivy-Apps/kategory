{- | Why a worker's hand-back records nothing. It lives below
"Processes.Handbacks.Logic.Handback", which refuses one, so the run's log can carry it
("Processes.Hooks.Data.Stored.Observation"'s 'Processes.Hooks.Data.Stored.Observation.HandbackRefused').
-}
module Processes.Handbacks.Data.Stored.Refusal (
    Refusal (..),
    RefusalCase (..),
    refusalCase,
    refusalCaseText,
) where

import Data.Text (Text)
import Shared.Stored.Id (RunId)
import Shared.Stored.StepArtifact (Sha)

{- | Why a hand-back records nothing: line 1 opens with no token, a
@Touches:@ name is no area, a Simplify's hand-back has no @Simplified:@
line below line 1 (with the worktree's head, if known, for its fix), an
@AWAIT@ names what no parent waits on (with the run its @Run:@ line names,
if any), or another reason.
-}
data Refusal
    = NoToken
    | NoArea Text
    | NoSimplified (Maybe Sha)
    | NotAwaitable Text (Maybe RunId)
    | Why Text
    deriving stock (Eq, Show)

-- | A refusal's case, its fields dropped.
data RefusalCase
    = NoTokenCase
    | NoAreaCase
    | NoSimplifiedCase
    | NotAwaitableCase
    | WhyCase
    deriving stock (Eq, Show, Enum, Bounded)

refusalCase :: Refusal -> RefusalCase
refusalCase = \case
    NoToken -> NoTokenCase
    NoArea _ -> NoAreaCase
    NoSimplified _ -> NoSimplifiedCase
    NotAwaitable _ _ -> NotAwaitableCase
    Why _ -> WhyCase

-- | As the log spells it: a stable, low-cardinality code, as OpenTelemetry's @error.type@ asks.
refusalCaseText :: RefusalCase -> Text
refusalCaseText = \case
    NoTokenCase -> "no_token"
    NoAreaCase -> "no_area"
    NoSimplifiedCase -> "no_simplified"
    NotAwaitableCase -> "not_awaitable"
    WhyCase -> "why"
