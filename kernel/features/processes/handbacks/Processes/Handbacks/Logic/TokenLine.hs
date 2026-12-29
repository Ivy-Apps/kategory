-- | A hand-back's token written as line 1, and the span ending it stands for.
module Processes.Handbacks.Logic.TokenLine (
    asOneLine,
    tokenLine,
    stopLine,
    handoverWord,
    handbackEnding,
    handbackWord,
    tokenAsLine,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Codec (
    handoverReasonText,
    stopToken,
    stopWire,
    tokenWordText,
    waitingText,
 )
import Engine.Run.Stored.Child (
    Stop,
    StopCause (Gave),
    StopReason (Replan),
 )
import Engine.Run.Stored.Span (SpanEnding (..), TokenWord (..), Told (..))
import Facts.Questions.Api (questionLine)
import Processes.Handbacks.Data.Derived.Handback (Need (..), Token (..))
import Processes.Handbacks.Data.Stored.Refusal (Refusal (..))
import Shared.Stored.Text (OneLine, oneLineText, parseOneLine)

asOneLine :: Text -> Either Refusal OneLine
asOneLine raw = maybe (Left . Why $ raw <> " holds a line break") Right (parseOneLine raw)

-- | Line 1 of a hand-back.
tokenLine :: Token -> Text
tokenLine = \case
    Ready ref -> spaced (tokenWordText ReadyWord) (oneLineText ref)
    NeedsDecision need -> case need of
        Asks question -> needing (questionLine question)
        StuckOn why -> needing ("stuck: " <> oneLineText why)
        PlanWrong finding -> needing (planWrong (oneLineText finding))
        Untyped question -> needing (oneLineText question)
    Await waiting ref ->
        spaced (tokenWordText AwaitWord <> " " <> waitingText waiting) (oneLineText ref)
    AwaitHandover reason ->
        Text.unwords [tokenWordText AwaitWord, handoverWord, handoverReasonText reason]
    Blocked why -> spaced (tokenWordText BlockedWord) (oneLineText why)
    Failed why -> spaced (tokenWordText FailedWord) (oneLineText why)
  where
    needing = spaced (tokenWordText NeedsDecisionWord)

-- | The hand-back line a run stopped under a parent sends it.
stopLine :: Stop StopCause -> Text
stopLine = uncurry spaced . stopWire

planWrong :: Text -> Text
planWrong finding = snd (stopToken (Gave Replan)) <> finding

-- | What an @AWAIT@ of a handover names: no 'Waiting', as no parent waits on it.
handoverWord :: Text
handoverWord = "handover"

-- | The token, and its payload when it has one.
spaced :: Text -> Text -> Text
spaced word payload
    | Text.null payload = word
    | otherwise = word <> " " <> payload

{- | How a hand-back, this text in full, ends its agent's span: by its token,
and a report with none (a review-lead's table) as @READY@, the agent's
finished result.
-}
handbackEnding :: Maybe Token -> Text -> SpanEnding
handbackEnding token = WithHandback (Told (handbackWord token))

-- | A hand-back's token word: a report with none reads as @READY@ ('handbackEnding').
handbackWord :: Maybe Token -> TokenWord
handbackWord = maybe ReadyWord wordOf
  where
    wordOf = \case
        Ready _ -> ReadyWord
        NeedsDecision _ -> NeedsDecisionWord
        Await _ _ -> AwaitWord
        AwaitHandover _ -> AwaitWord
        Blocked _ -> BlockedWord
        Failed _ -> FailedWord

-- | The token as line 1 says it.
tokenAsLine :: Token -> Either Refusal OneLine
tokenAsLine = asOneLine . tokenLine
