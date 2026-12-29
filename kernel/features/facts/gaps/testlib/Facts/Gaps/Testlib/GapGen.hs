-- | Generators of gaps, their lines and moves, and gaps a test spells.
module Facts.Gaps.Testlib.GapGen (
    genGap,
    genGapLine,
    genEvidence,
    bareGap,
    genGapMove,
    gapText,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Facts.Gaps.Data.Derived.Draft (GapLine (..))
import Facts.Gaps.Data.Stored.Gap (
    Closure (..),
    Evidence (..),
    Gap (Gap),
    GapArea (..),
    GapMove (..),
    GapText,
    gapTextText,
    parseGapText,
 )
import Facts.Gaps.Data.Stored.Gap qualified as Gap
import Facts.Gaps.Logic.Line (draft, filed)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Testlib.IdGen (genEventRef)
import Shared.Testlib.PathGen (genUri)
import Shared.Testlib.Spelled (oneLine, spelled)
import Shared.Testlib.TextGen (genOneLine, genText)

-- | Any gap: its evidence of both kinds, none to a few.
genGap :: Gen Gap
genGap =
    Gap
        <$> Gen.enumBounded
        <*> Gen.enumBounded
        <*> Gen.enumBounded
        <*> (GapArea <$> genOneLine)
        <*> Gen.mapMaybe parseGapText genText
        <*> (AgentRole <$> genText)
        <*> Gen.list (Range.linear 0 3) genEvidence

{- | A @Gap:@ line of either form: a malformed one's first word is no gap
source; a well-formed one's text holds no blank word, as a line reads it
back.
-}
genGapLine :: Gen GapLine
genGapLine =
    Gen.choice
        [ WellFormed
            <$> Gen.enumBounded
            <*> Gen.enumBounded
            <*> Gen.enumBounded
            <*> words'
        , Malformed . gapText . ("about " <>) . gapTextText <$> words'
        ]
  where
    words' =
        gapText . Text.unwords
            <$> Gen.list (Range.linear 1 4) (Gen.text (Range.linear 1 8) Gen.alphaNum)

genEvidence :: Gen Evidence
genEvidence =
    Gen.choice
        [OfEvent <$> genEventRef, OfUrl <$> genUri]

-- | A harness gap with this text and the defaults, met at plan by the engineer.
bareGap :: Text -> Gap
bareGap =
    filed (GapArea (oneLine "plan")) (AgentRole "engineer")
        . draft Gap.Harness
        . gapText

-- | Any status event's move: a fix proposed, fixed or not to be fixed.
genGapMove :: Gen GapMove
genGapMove =
    Gen.choice
        [ Propose <$> genUri
        , Close . Fixed <$> genUri
        , Close . WontFix <$> genOneLine
        ]

-- | A gap's text the test spells, which must be one line and not blank.
gapText :: Text -> GapText
gapText = spelled "no gap text" parseGapText
