-- | A problem of a repository's ADRs as @adr-check@ prints it.
module Flows.Upgrader.View.Adr (renderProblem) where

import Data.Foldable (toList)
import Data.Text (Text)
import Data.Text qualified as Text
import Flows.Upgrader.Logic.Adr (
    AdrProblem (..),
    LineNo (..),
    Ref (..),
    Stale (..),
    adrNumberText,
 )
import Flows.Upgrader.Logic.Detect.Marker (toFilePath)
import Shared.Stored.Words (tshow)

-- | @path:line: problem@, or @path: problem@ for an ADR the index lacks.
renderProblem :: AdrProblem -> Text
renderProblem = \case
    DanglingRef path line ref ->
        located path line <> "no such ADR: " <> case ref of
            RefPath target -> pathText target
            RefNumber n -> "ADR " <> adrNumberText n
    StaleLine path line stale ->
        located path line
            <> case stale of
                StatusLine -> "a Status line"
                HistoryHeading -> "a History heading"
                Supersedes -> "a supersede"
            <> ": an ADR states only its current decision"
    IndexMissing path ->
        pathText path <> ": not in its directory's index, ADR 0000"
    DuplicateNumber path others ->
        pathText path
            <> ": its number is also on "
            <> Text.intercalate ", " (map pathText (toList others))
    NextNumberMissing path ->
        pathText path <> ": no \"Next number: NNNN\" line"
    NextNumberTaken path line highest ->
        located path line
            <> "the next number is not above the highest ADR, "
            <> adrNumberText highest
  where
    pathText = Text.pack . toFilePath
    located path (LineNo line) = pathText path <> ":" <> tshow line <> ": "
