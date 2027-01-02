-- | What a hook prints, and its JSON.
module Processes.Hooks.View.Reply (
    Reply (..),
    replyOf,
    toldOf,
    encodeReply,
    aboutRun,
    aboutKnown,
    Answer (..),
    answerText,
    mapSaid,
) where

import Data.Aeson (encode, object, (.=))
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Hooks.Data.Derived.Job (
    Begin (..),
    End (..),
    Job (..),
    Want (..),
 )
import Shared.Stored.Id (RunId, runIdText)

-- | What a hook prints: nothing, or the result of its event.
data Reply
    = NoReply
    | -- | @beforeTool@'s context.
      Allow Text
    | -- | @beforeTool@'s refusal of the call, and why: @route@'s, and @spawn@'s in a spawner's run.
      Deny Text
    | -- | The context of every other event.
      Note Text
    deriving stock (Eq, Show)

-- | The reply carrying what the run said; an empty text is nothing to say.
replyOf :: Job -> Text -> Reply
replyOf job said
    | Text.null said = NoReply
    | otherwise = toldOf job said

-- | Context only: what a refusal or an error says, never a deny.
toldOf :: Job -> Text -> Reply
toldOf job said = case job of
    Asks (ResumeRun _) -> Note said
    Asks (SpawnRole {}) -> Allow said
    Asks (StartsSpan _) -> Allow said
    Asks (HandedBack {}) -> Allow said
    Asks (SpanHandback {}) -> Allow said
    Asks (ContextGrew {}) -> Note said
    Binds _ -> Note said
    Routes _ -> Allow said
    Begins SpawnedLead -> Note said
    Begins (SpawnedWorker _) -> Note said
    Begins (TypedSkill _ _) -> Note said
    Begins (CalledSkill _) -> Allow said
    -- Any context at an agent's stop keeps it going: a failure there is told nowhere.
    Ends (Stops {}) -> NoReply
    Ends (StopsAgent _) -> Note said
    -- The harness drops what a hook says at an error or a session's end.
    Ends (Fails {}) -> NoReply
    Ends (EndsSession {}) -> NoReply
    -- A record chief never asked for: it is best effort, and its failure is no news.
    Sends _ -> NoReply
    -- The harness drops what a hook says at a blocked call.
    Records _ -> NoReply
    -- Context at a stop would keep the agent going. Stderr tells a failure; the next hook saves again.
    Saves _ -> NoReply

-- | @agent_hook.py@'s @emit_result@: nothing when there is nothing to say.
encodeReply :: Reply -> Maybe LBS.ByteString
encodeReply = \case
    NoReply -> Nothing
    Allow context -> printed ["decision" .= ("allow" :: Text), "context" .= context]
    Deny reason -> printed ["decision" .= ("deny" :: Text), "reason" .= reason]
    Note context -> printed ["context" .= context]
  where
    printed = Just . encode . object

-- | A hook's text, naming the run it acted on; nothing said is nothing.
aboutRun :: RunId -> Text -> Text
aboutRun run said
    | Text.null said = said
    | otherwise = "run " <> runIdText run <> ": " <> said

-- | A hook's text, naming the run when one is known: none is before the hook found it.
aboutKnown :: Maybe RunId -> Text -> Text
aboutKnown = maybe id aboutRun

{- | What a run answers a want: context to tell, or a deny of the call with
the worker's why ('Processes.Hooks.Logic.Handback.handbackVerdict') and the context the lead gets once no
call is left to deny.
-}
data Answer
    = Says Text
    | Denies Text Text

{- | An answer as the lead's context, where no call is left to deny: a stashed
hand-back replayed, whose worker is already gone.
-}
answerText :: Answer -> Text
answerText = \case
    Says said -> said
    Denies _ told -> told

-- | An answer with its context changed; a deny's why stays as it is.
mapSaid :: (Text -> Text) -> Answer -> Answer
mapSaid f = \case
    Says said -> Says (f said)
    Denies why told -> Denies why (f told)
