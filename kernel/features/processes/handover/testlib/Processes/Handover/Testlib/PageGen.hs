-- | Sections of a packet, cursors into its pages, and lines printed under a page.
module Processes.Handover.Testlib.PageGen (
    roomyUnder,
    genSections,
    genCursor,
    genNearCursor,
    genLogPoint,
    genZeros,
) where

import Data.Foldable (fold)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Handover.Api (
    Cursor (..),
    LogPoint (..),
    PageNo (..),
 )
import Shared.Layout (Section (..))
import Shared.Stored.Words (tshow)

{- | Last lines that leave a page room for its widest page line (22 bytes), the
longest repeated title (484), a character of 4 bytes and a newline: mostly
little more, so a short text already takes several pages.
-}
roomyUnder :: Gen [Text]
roomyUnder =
    Gen.frequency
        [ (1, pure [])
        ,
            ( 9
            , pure . (`Text.replicate` "u")
                <$> Gen.int (Range.linearFrom 24_488 23_000 24_488)
            )
        ]

genSections :: Gen (NonEmpty Section)
genSections = Gen.nonEmpty (Range.linear 1 6) (Section <$> Gen.maybe genTitle <*> genBody)
  where
    genTitle = Gen.choice [genLine 12, genLine 200]
    genBody = Gen.list (Range.linear 0 8) genElement
    -- An element may hold line breaks: a next step does.
    genElement =
        Gen.frequency
            [ (4, genLine 60)
            , (2, Text.intercalate "\n" <$> Gen.list (Range.linear 0 4) (genLine 40))
            , (2, genLine 1500)
            ]

-- | A line of one kind of character: of one byte, or of up to four.
genLine :: Int -> Gen Text
genLine longest =
    Gen.choice
        [ Gen.text (Range.linear 0 longest) Gen.alphaNum
        , Gen.text
            (Range.linear 0 longest)
            (Gen.element ['a', ' ', '\xE9', '\x20AC', '\x1F600'])
        ]

-- | Two numbers around a point, or something close to that.
genNearCursor :: Gen Text
genNearCursor = fold <$> sequenceA [part, Gen.element ["@", "@", "@@", " @", ""], part]
  where
    part =
        Gen.choice
            [ tshow <$> genPositive
            , Gen.element ["", "0", "02", "-1", "+3", " 4", "a", "\x0663"]
            ]

genCursor :: Gen Cursor
genCursor = Cursor . PageNo <$> genPositive <*> genLogPoint

genLogPoint :: Gen LogPoint
genLogPoint = LogPoint <$> genPositive

genZeros :: Gen Text
genZeros = Gen.text (Range.linear 0 3) (pure '0')

genPositive :: Gen Natural
genPositive = Gen.integral (Range.linear 1 (2 ^ (65 :: Int)))
