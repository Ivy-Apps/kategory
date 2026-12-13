{- | A repository's git tree against the engineering standard: which items it
has, which stacks it uses, whether it has a UI, and the verdict. Pure: the
shell ('Upgrader.Shell') builds the tree and prints 'render'.
-}
module Upgrader.Detect (
    Report (..),
    Finding (..),
    Verdict (..),
    detect,
    verdict,
    encode,
    render,
    wantsContent,
) where

import Data.Aeson (Value, object, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Text (Text)
import Upgrader.Detect.Item (
    Item (..),
    Priority (..),
    Task (..),
    itemId,
    marker,
    priority,
 )
import Upgrader.Detect.Marker (Marker, RepoPath, Tree, holds, linesRead)
import Upgrader.Detect.Stack (Stack, reference, stackId, stackMarker, uiMarker)

-- | Items and stacks in their declaration order.
data Report = Report
    { items :: [Finding]
    , stacks :: [Stack]
    , ui :: Bool
    }
    deriving stock (Eq, Show)

data Finding = Finding
    { item :: Item
    , present :: Bool
    }
    deriving stock (Eq, Show)

-- | Below names every missing P0 item, in the report's order.
data Verdict = AtStandard | Below (NonEmpty Item)
    deriving stock (Eq, Show)

detect :: Tree -> Report
detect tree =
    Report
        { items =
            [ Finding {item, present = holds tree (marker item)}
            | item <- [minBound ..]
            , item /= SnapshotTests || ui
            ]
        , stacks = filter (holds tree . stackMarker) [minBound ..]
        , ui
        }
  where
    ui = holds tree uiMarker

verdict :: [Finding] -> Verdict
verdict findings =
    maybe AtStandard Below . nonEmpty $
        [ finding.item
        | finding <- findings
        , not finding.present
        , isP0 (priority finding.item)
        ]
  where
    isP0 = \case
        P0 _ -> True
        P1 -> False
        P2 -> False

{- | The report as its JSON contract: written by hand, so a P1 item has no
@"task": null@, and as a 'Value', whose object keys encode sorted.
-}
encode :: Report -> Value
encode report =
    object
        [ "items" .= map findingValue report.items
        , "stacks" .= map stackValue report.stacks
        , "ui" .= report.ui
        , "verdict" .= verdictValue (verdict report.items)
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

-- | Whether the shell reads the file: some marker looks into its lines.
wantsContent :: RepoPath -> Bool
wantsContent path = any ($ path) (linesRead markers)

-- | Every marker of the standard.
markers :: [Marker]
markers =
    map marker [minBound ..] <> map stackMarker [minBound ..] <> [uiMarker]
