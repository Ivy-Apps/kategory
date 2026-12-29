-- | How a hand-back ends its agent's span.
module Processes.Handbacks.Logic.Ending (
    endingOf,
    tokenOf,
    endedWithHandback,
) where

import Data.Text (Text)
import Engine.Run.Stored.Event (EngineEvent (..))
import Engine.Run.Stored.Span (SpanEnding (WithHandback))
import Processes.Handbacks.Data.Derived.Handback (Handback (..))
import Processes.Handbacks.Data.Derived.Handback qualified as Handback (
    Token (..),
 )
import Processes.Handbacks.Logic.Handback (parseHandback)
import Processes.Handbacks.Logic.TokenLine (handbackEnding)
import Run.Event (Envelope (..), Event (..))
import Shared.Stored.Id (SpanId (..))

-- | How a hand-back of this text ends its agent's span: by the token its line 1 opens with, if any.
endingOf :: Text -> SpanEnding
endingOf message = handbackEnding (tokenOf message) message

-- | The token a hand-back of this text opens line 1 with, if any.
tokenOf :: Text -> Maybe Handback.Token
tokenOf message = either (const Nothing) (.token) (parseHandback message)

-- | The span ended with a hand-back in this log.
endedWithHandback :: [Envelope] -> SpanId -> Bool
endedWithHandback logged span' =
    or
        [ ended == span'
        | OfEngine (SpanEnded ended (WithHandback _ _) _ _) <- map (.event) logged
        ]
