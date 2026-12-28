-- | A tool call that was blocked before it ran: which call, whose, who blocked it and why.
module Processes.Hooks.Data.Stored.Denial (
    Denial (..),
    ToolCallId (..),
    DeniedCall (..),
    ToolName (..),
    Denier (..),
    GuardName (..),
    Verdict (..),
    RuleName (..),
    denierText,
) where

import Data.Text (Text)
import Shared.Stored.Id (Key)
import Shared.Stored.Text (oneLineText, plainLine)

{- | One blocked call. Its ids are OpenTelemetry's: 'toolCall' is
@gen_ai.tool.call.id@, and the name in an 'OtherCall' is @gen_ai.tool.name@.

A shell call's command may hold a secret, and the reason may quote the
command: no reader prints either.
-}
data Denial = Denial
    { caller :: Key
    , toolCall :: Maybe ToolCallId
    , denied :: DeniedCall
    , denier :: Denier
    , reason :: Text
    -- ^ The blocker's own text.
    }
    deriving stock (Eq, Show)

{- | The harness's id of one tool call (OpenTelemetry's
@gen_ai.tool.call.id@): a spawn's before and after events share it.
-}
newtype ToolCallId = ToolCallId Text
    deriving stock (Eq, Show)

{- | The blocked call: a shell call's whole command, or any other tool's name
alone, as its input may hold a secret.
-}
data DeniedCall = ShellCall Text | OtherCall ToolName
    deriving stock (Eq, Show)

{- | A harness tool's name, as the harness gives it: the kernel names no
harness, so it prints the name it is told.
-}
newtype ToolName = ToolName Text
    deriving stock (Eq, Show)

-- | Who blocked a call: a hook before the tool, or the harness's own reviewer of its agents' calls.
data Denier = Guard GuardName | Reviewer Verdict
    deriving stock (Eq, Show)

-- | A hook as the backend's manifest names it: any project's, unlike the kernel's own @HookName@.
newtype GuardName = GuardName Text
    deriving stock (Eq, Show)

{- | What the reviewer said of the call it blocked: denied, by a rule when it
named one, no verdict, or nothing, as it could not be reached.
-}
data Verdict = Denied (Maybe RuleName) | NoVerdict | Unavailable
    deriving stock (Eq, Show)

-- | A reviewer's rule, in its own words.
newtype RuleName = RuleName Text
    deriving stock (Eq, Show)

-- | Who blocked a call, on one line: @hook wait-guard@, @reviewer, denied by rule Push To Main@.
denierText :: Denier -> Text
denierText =
    oneLineText . plainLine . \case
        Guard (GuardName hook) -> "hook " <> hook
        Reviewer verdict ->
            "reviewer, " <> case verdict of
                Denied Nothing -> "denied"
                Denied (Just (RuleName rule)) -> "denied by rule " <> rule
                NoVerdict -> "no verdict"
                Unavailable -> "unavailable"
