-- | A hand-back's refusal in words, and the words line 1 and a @Touches:@ line may use.
module Processes.Handbacks.Logic.Refusal (
    refusalText,
    areaNames,
    tokenWords,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Codec (tokenWordText, waitingText)
import Engine.Run.Stored.Span (TokenWord (..))
import Processes.Handbacks.Data.Stored.Refusal (Refusal (..))
import Shared.Stored.StepArtifact (areaText)

-- | A refusal as the worker reads it.
refusalText :: Refusal -> Text
refusalText = \case
    NoToken -> "line 1 is no token: one of " <> Text.intercalate ", " tokenWords
    NoArea name -> "Touches: names " <> name <> ", not one of " <> areaNames
    NoSimplified _ -> "no Simplified: <sha> line below line 1"
    NotAwaitable what _ ->
        tokenWordText AwaitWord
            <> " "
            <> what
            <> ": only "
            <> Text.intercalate " or " (map waitingText [minBound .. maxBound])
            <> " is awaited"
    Why why -> why

-- | Every area a @Touches:@ line may name, and none.
areaNames :: Text
areaNames = Text.intercalate ", " (map areaText [minBound .. maxBound]) <> " or none"

-- | Every word line 1 may open with, in 'Token''s order.
tokenWords :: [Text]
tokenWords = map tokenWordText [minBound .. maxBound]
