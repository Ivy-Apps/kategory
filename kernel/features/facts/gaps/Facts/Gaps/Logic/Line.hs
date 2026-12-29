-- | A gap's one line in a hand-back, and the gap a draft logs.
module Facts.Gaps.Logic.Line (
    draft,
    filed,
    parseGapLine,
    gapLineText,
    gapLineRule,
    lineGap,
) where

import Control.Applicative ((<|>))
import Control.Monad ((<=<))
import Data.Char (isSpace)
import Data.Foldable (asum)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole)
import Facts.Gaps.Data.Derived.Draft (GapDraft (..), GapLine (..))
import Facts.Gaps.Data.Stored.Gap (
    Gap (..),
    GapArea,
    GapKind (Other),
    GapSource,
    GapText,
    Severity (Slowdown),
    gapKindText,
    gapSourceText,
    gapTextText,
    parseGapText,
    severityText,
 )
import Shared.Stored.Fuel (choices, parseByName)

{- | A bare gap's defaults (#552's Appendix B): kind other, severity slowdown,
no evidence. Its source has none: the reporter names who owns the fix.
-}
draft :: GapSource -> GapText -> GapDraft
draft source text = GapDraft source Other Slowdown Nothing text []

-- | The gap a draft logs, met here by this role.
filed :: GapArea -> AgentRole -> GapDraft -> Gap
filed here reporter d =
    Gap
        { source = d.source
        , kind = d.kind
        , severity = d.severity
        , area = fromMaybe here d.area
        , text = d.text
        , reporter
        , evidence = d.evidence
        }

{- | A hand-back line that starts @Gap:@, indented or as a @- @ or @* @ list
item as agents write it; a blank value is no gap, nor is any other line.
-}
parseGapLine :: Text -> Maybe GapLine
parseGapLine = parseGapValue <=< Text.stripPrefix "Gap:" . unlisted . Text.stripStart
  where
    unlisted text =
        maybe
            text
            Text.stripStart
            (asum [Text.stripPrefix marker text | marker <- ["- ", "* "]])

{- | The value after @Gap:@: source, kind, severity and text, else
malformed. A line with no source word is malformed: no default names who
owns the fix.
-}
parseGapValue :: Text -> Maybe GapLine
parseGapValue raw = sourced <|> (Malformed <$> parseGapText value)
  where
    value = Text.strip raw
    sourced = do
        let (sourceWord, afterSource) = word value
            (kindWord, afterKind) = word afterSource
            (severityWord, rest) = word afterKind
        WellFormed
            <$> parseByName gapSourceText sourceWord
            <*> parseByName gapKindText kindWord
            <*> parseByName severityText severityWord
            <*> parseGapText (Text.strip rest)
    word = Text.break isSpace . Text.stripStart

-- | The value a @Gap:@ line holds, as 'parseGapLine' reads it back after @Gap: @.
gapLineText :: GapLine -> Text
gapLineText = \case
    WellFormed source kind severity text ->
        Text.unwords
            [ gapSourceText source
            , gapKindText kind
            , severityText severity
            , gapTextText text
            ]
    Malformed text -> gapTextText text

-- | The words a @Gap:@ line takes, as a malformed one is told.
gapLineRule :: Text
gapLineRule =
    "Gap: <source> <kind> <severity> <text>, source "
        <> choices gapSourceText
        <> ", kind "
        <> choices gapKindText
        <> ", severity "
        <> choices severityText

{- | The gap a hand-back's line logs, met at the step it closes by the worker
that sent it: none for a malformed line.
-}
lineGap :: GapArea -> AgentRole -> GapLine -> Maybe Gap
lineGap here reporter = \case
    WellFormed source kind severity text ->
        Just (filed here reporter (GapDraft source kind severity Nothing text []))
    Malformed _ -> Nothing
