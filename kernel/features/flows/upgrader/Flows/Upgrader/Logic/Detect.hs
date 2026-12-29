{- | A repository's git tree against the engineering standard: which items it
has, which stacks it uses, whether it has a UI, and the verdict. Pure: the
shell ('App.Upgrader.Shell') builds the tree and prints the report with
'Flows.Upgrader.View.Detect.render'.
-}
module Flows.Upgrader.Logic.Detect (
    Report,
    items,
    stacks,
    ui,
    Finding (..),
    Verdict (..),
    detect,
    verdict,
    wantsContent,
) where

import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Flows.Upgrader.Logic.Detect.Item (
    Item (..),
    Priority (..),
    marker,
    priority,
 )
import Flows.Upgrader.Logic.Detect.Marker (
    Marker,
    RepoPath,
    Tree,
    holds,
    linesRead,
 )
import Flows.Upgrader.Logic.Detect.Stack (
    Stack,
    stackMarker,
    uiMarker,
 )

{- | Items and stacks in their declaration order. Abstract: only 'detect'
builds one, so the snapshot-tests item is listed exactly when there is a UI.
No exported record fields, since a record update would break that.
-}
data Report = Report [Finding] [Stack] Bool
    deriving stock (Eq, Show)

items :: Report -> [Finding]
items (Report findings _ _) = findings

stacks :: Report -> [Stack]
stacks (Report _ found _) = found

ui :: Report -> Bool
ui (Report _ _ hasUi) = hasUi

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
        [ Finding {item, present = holds tree (marker item)}
        | item <- [minBound ..]
        , item /= SnapshotTests || hasUi
        ]
        (filter (holds tree . stackMarker) [minBound ..])
        hasUi
  where
    hasUi = holds tree uiMarker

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

-- | Whether the shell reads the file: some marker looks into its lines.
wantsContent :: RepoPath -> Bool
wantsContent path = any ($ path) (linesRead markers)

-- | Every marker of the standard.
markers :: [Marker]
markers =
    map marker [minBound ..] <> map stackMarker [minBound ..] <> [uiMarker]
