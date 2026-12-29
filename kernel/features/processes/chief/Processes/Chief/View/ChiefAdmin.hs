{- | The start of chief's one admin session as the one JSON object the launcher
acts on, and the words a deploy of the roadmap asks for it with.
-}
module Processes.Chief.View.ChiefAdmin (startJson, deploySentence) where

import Data.Aeson (Value, object, (.=))
import Data.Text (Text)
import Processes.Chief.Logic.ChiefAdmin (Start (..), aroundItem)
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

-- | How an opening on the autonomous mode's line ends, for a reader.
deploySentence :: Text
deploySentence = beforeItem <> "<item>" <> afterItem
  where
    (beforeItem, afterItem) = aroundItem
