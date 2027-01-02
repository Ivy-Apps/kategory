{- | What the run keeps of a report: each numbered line whole, and every other
line in one fact beside them.
-}
module Facts.Notes.Logic.ReportSpec (spec) where

import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Notes.Data.Stored.Fact (Fact (..), Origin (..), Piece (..))
import Facts.Notes.Logic.Report (reportFacts)
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Id (SpanId (..))
import Shared.Stored.StepArtifact (nonBlankText)
import Shared.Stored.Text (verbatimText)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "a report's facts" $ do
    it "hold every line with words, each piece's in the report's order" . hedgehog $ do
        report <-
            forAll . fmap Text.concat . Gen.list (Range.linear 0 25) $ Gen.element shards
        let numbered = texts NumberedLine report
            others = texts Remainder report
            kept = wordy (Text.unlines (numbered <> others))
        cover 20 "numbered lines and others" (not (null numbered) && not (null others))
        -- The two pieces, merged back, are the report: neither loses, adds or reorders a line.
        interleaves
            (wordy (Text.unlines numbered))
            (wordy (Text.unlines others))
            (wordy report)
            === True
        length kept === length (wordy report)

    it
        "keep a numbered line with the lines that continue it, past a blank line when indented"
        $ pieces
            "READY done\n1. Pages are 25 KB\n   - see it\nand more\n\n   still it\n\n2) Next\nUnknown: why\n"
            `shouldBe` [ (NumberedLine, "1. Pages are 25 KB\n   - see it\nand more\n   still it")
                       , (NumberedLine, "2) Next")
                       , (Remainder, "READY done\nUnknown: why")
                       ]

    it "number a bold line and a list item, and no year or deep indent" $
        map fst (pieces "**1.** a\n\n- 2. b\n\n2026. c\n\n    3. d\n")
            `shouldBe` [NumberedLine, NumberedLine, Remainder]

    it "are the whole report, as it is, when it numbers no line" $
        pieces "Nothing found.\n\nI looked.\n"
            `shouldBe` [(Remainder, "Nothing found.\n\nI looked.\n")]

    it "are none of a blank report" $ pieces " \n\n" `shouldBe` []

    for_
        [
            ( "a file's lines"
            , "1. Cut at `app/Page.hs:150-152,160`, sure"
            , Just "app/Page.hs:150-152,160"
            )
        , ("a file with no line", "1. In (README.md).", Just "README.md")
        , ("a URL", "1. Per https://a.dev/x?y=1. Yes", Just "https://a.dev/x?y=1")
        , ("an issue", "1. Fixed in acme/app#430", Just "acme/app#430")
        , ("a paper", "1. By 2401.12345, e.g. once", Just "2401.12345")
        , ("none", "1. It is 3.5 times as slow, e.g. today", Nothing)
        ]
        $ \(what, line, source) ->
            it ("name where a line was found: " <> what) $
                map (fmap nonBlankText . (.source)) (facts line) `shouldBe` [source]

shards :: [Text]
shards =
    [ "1. "
    , "2) "
    , "- "
    , "\n"
    , "\n\n"
    , "```"
    , "**"
    , "Unknown:"
    , "a b"
    , "  "
    , "#"
    , "`x.hs:1`"
    , "\r\n"
    ]

facts :: Text -> [Fact]
facts = reportFacts (FromReport (SpanId 7))

pieces :: Text -> [(Piece, Text)]
pieces report =
    [ (piece, verbatimText fact.text)
    | fact <- facts report
    , FromReport _ piece <- [fact.origin]
    ]

texts :: Piece -> Text -> [Text]
texts wanted report = [text | (piece, text) <- pieces report, piece == wanted]

wordy :: Text -> [Text]
wordy = filter (not . Text.null . Text.strip) . Text.lines

-- | Whether the third list is the first two merged, each in its order.
interleaves :: (Eq a) => [a] -> [a] -> [a] -> Bool
interleaves as bs = \case
    [] -> null as && null bs
    c : cs -> case (as, bs) of
        (a : as', _) | a == c, interleaves as' bs cs -> True
        (_, b : bs') | b == c -> interleaves as bs' cs
        _ -> False
