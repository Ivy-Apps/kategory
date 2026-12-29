-- | A run's gaps as it prints them: each in full, and those still open.
module Facts.Gaps.View.Lines (
    gapShown,
    openGaps,
    similarLines,
) where

import Data.Containers.ListUtils (nubOrdOn)
import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (roleText)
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
import Facts.Gaps.Data.Stored.Gap qualified as Gap
import Facts.Gaps.Logic.Similar (OpenRoot (..), Scored (..))
import Facts.Gaps.Logic.Status (isOpen)
import Facts.Gaps.View.Refusal (gapSameLine)
import Numeric.Natural (Natural)
import Shared.Layout (Section, titled)
import Shared.Stored.Artifact (uriText)
import Shared.Stored.Id (EventRef (..), RunId, eventRefText, numberedText)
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
openGaps :: RunId -> [(Natural, Tracked)] -> [Section]
openGaps run gaps =
    titled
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

{- | An open gap the new one may repeat, @similar: <run:seq> <score> <text>@,
and the link that makes it the new gap's root.
-}
similarLines :: EventRef -> Scored -> Text
similarLines new scored =
    "similar: "
        <> eventRefText scored.root.ref
        <> " "
        <> scoreText scored.score
        <> " "
        <> Gap.gapTextText scored.root.text
        <> "\nfix: "
        <> gapSameLine new scored.root.ref
        <> "\n"

-- | A score in [0, 1] with two decimals, rounded half to even, as @0.25@.
scoreText :: Rational -> Text
scoreText score = tshow whole <> "." <> Text.justifyRight 2 '0' (tshow hundredths)
  where
    (whole, hundredths) = (round (score * 100) :: Integer) `divMod` 100
