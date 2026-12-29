-- | A hook's act run, a disk or git error told in its place.
module Processes.Hooks.Workflows.Telling (
    telling,
    answering,
    hookError,
) where

import Data.Functor ((<&>))
import Data.Text (Text)
import Effectful (Eff)
import Effectful.Exception (IOException, try)
import Processes.Hooks.Data.Derived.HookName (HookName (..), hookName)
import Processes.Hooks.View.Reply (Answer (..), aboutKnown)
import Shared.Stored.Id (RunId)
import Shared.Stored.Words (tshow)

-- | What an act says; a disk or git error is its text too, naming the run when one is known.
telling :: HookName -> Maybe RunId -> Eff es Text -> Eff es Text
telling name run act = try act <&> either (aboutKnown run . hookError name) id

-- | 'telling' for a want, whose run may deny the call.
answering :: HookName -> Maybe RunId -> Eff es Answer -> Eff es Answer
answering name run act = try act <&> either (Says . aboutKnown run . hookError name) id

-- | A disk or git error a hook tells as context: it never fails the agent.
hookError :: HookName -> IOException -> Text
hookError name e = "state hook " <> hookName name <> ": " <> tshow e
