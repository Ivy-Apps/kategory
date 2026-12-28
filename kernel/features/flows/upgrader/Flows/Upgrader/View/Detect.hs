-- | The report of 'Flows.Upgrader.Logic.Detect.detect' as @upgrader-detect@ prints it.
module Flows.Upgrader.View.Detect (encode, render) where

import Data.Aeson (Value, object, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (toList)
import Data.Text (Text)
import Flows.Upgrader.Logic.Detect (
    Finding (..),
    Report,
    Verdict (..),
    items,
    stacks,
    ui,
    verdict,
 )
import Flows.Upgrader.Logic.Detect.Item (
    Priority (..),
    Task (..),
    itemId,
    priority,
 )
import Flows.Upgrader.Logic.Detect.Stack (reference, stackId)

{- | The report as its JSON contract: written by hand, so a P1 item has no
@"task": null@, and as a 'Value', whose object keys encode sorted.
-}
encode :: Report -> Value
encode report =
    object
        [ "items" .= map findingValue (items report)
        , "stacks" .= map stackValue (stacks report)
        , "ui" .= ui report
        , "verdict" .= verdictValue (verdict (items report))
        ]
  where
    findingValue finding =
        object $
            ["item" .= itemId finding.item, "present" .= finding.present]
                <> priorityPairs (priority finding.item)
    priorityPairs = \case
        P0 (Task task) -> ["priority" .= text "P0", "task" .= task]
        P1 -> ["priority" .= text "P1"]
        P2 -> ["priority" .= text "P2"]
    stackValue stack = object ["stack" .= stackId stack, "reference" .= reference stack]
    verdictValue = \case
        AtStandard -> object ["kind" .= text "at_standard"]
        Below missing -> object ["kind" .= text "below", "missing" .= map itemId (toList missing)]
    text :: Text -> Text
    text = id

-- | What @upgrader-detect@ prints: the JSON on one line, then a newline.
render :: Report -> Lazy.ByteString
render report = Aeson.encode (encode report) <> "\n"
