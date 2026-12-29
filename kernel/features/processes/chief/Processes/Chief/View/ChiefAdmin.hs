-- | The start of chief's one admin session as the one JSON object the launcher acts on.
module Processes.Chief.View.ChiefAdmin (startJson) where

import Data.Aeson (Value, object, (.=))
import Processes.Chief.Logic.ChiefAdmin (Start (..))
import Processes.Chief.Logic.ChiefStart (promptText)
import Shared.Stored.Id (eventRefText, sessionText)

-- | The start as the launcher reads it, every key always there.
startJson :: Start -> Value
startJson start =
    object
        [ "session" .= sessionText start.session
        , "order" .= eventRefText start.order
        , "prompt" .= promptText start.prompt
        ]
