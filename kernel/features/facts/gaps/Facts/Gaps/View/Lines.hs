-- | A run's gaps as it prints them: each in full, and those still open.
module Facts.Gaps.View.Lines (
    gapShown,
    gapHeadline,
    openGaps,
) where

import Data.Containers.ListUtils (nubOrdOn)
import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (roleText)
import Facts.Gaps.Data.Derived.State (GapStatus (..), Tracked (..))
import Facts.Gaps.Data.Stored.Gap (
    Closure (..),
    Evidence (..),
    Gap (..),
    Severity (Blocker),
    gapAreaText,
    gapKindText,
    gapSourceText,
    gapTextText,
    severityText,
 )
import Facts.Gaps.Logic.Status (isOpen)
import Numeric.Natural (Natural)
import Shared.Layout (section)
import Shared.Stored.Artifact (uriText)
import Shared.Stored.Id (RunId, eventRefText, numberedText)
import Shared.Stored.Text (oneLineText)
import Shared.Stored.Words (tshow)

{- | A gap by its seq, typed, with where it was met, who saw it, its
evidence and where its fix stands.
-}
gapShown :: Natural -> Tracked -> Text
gapShown n tracked =
    tshow n
        <> " "
        <> gapHeadline gap
        <> " (area "
        <> gapAreaText gap.area
        <> ", by "
        <> roleText gap.reporter
        <> foldMap (", evidence " <>) (nonEmptyWords (map evidenceText gap.evidence))
        <> "): "
        <> case tracked.status of
            Open -> "open"
            FixProposed pr -> "fix proposed " <> uriText pr
            Closed (Fixed pr) -> "fixed " <> uriText pr
            Closed (WontFix why) -> "won't fix: " <> oneLineText why
            Linked root -> "same as " <> eventRefText root
  where
    gap = tracked.gap
    nonEmptyWords = \case
        [] -> Nothing
        evidence -> Just (Text.unwords evidence)
    evidenceText = \case
        OfEvent ref -> eventRefText ref
        OfUrl uri -> uriText uri

{- | This run's gaps still open, a fix proposed counting as open: each
blocker in full, oldest first and once per text, then a count of the rest. The
header counts them all, and the blockers among them.
-}
openGaps :: RunId -> [(Natural, Tracked)] -> [Text]
openGaps run gaps =
    section
        ( "open gaps ("
            <> tshow (length open)
            <> ", "
            <> tshow (length blockers)
            <> " blocker):"
        )
        ( [ numberedText run n <> " " <> gapHeadline gap
          | (n, gap) <- nubOrdOn (gapHeadline . snd) blockers
          ]
            <> [ "... " <> tshow rest <> " more, none a blocker: state show"
               | let rest = length open - length blockers
               , rest > 0
               ]
        )
  where
    open = [(n, tracked.gap) | (n, tracked) <- gaps, isOpen tracked.status]
    blockers = sortOn fst [(n, gap) | (n, gap) <- open, gap.severity == Blocker]

-- | A gap's source, kind, severity and quoted text: how @show@ and @resume@ list it.
gapHeadline :: Gap -> Text
gapHeadline gap =
    Text.unwords
        [ gapSourceText gap.source
        , gapKindText gap.kind
        , severityText gap.severity
        , "\"" <> gapTextText gap.text <> "\""
        ]
