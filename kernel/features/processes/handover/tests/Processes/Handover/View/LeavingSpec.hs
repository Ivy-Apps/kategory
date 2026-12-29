module Processes.Handover.View.LeavingSpec (spec) where

import Data.Char (isDigit)
import Data.List (isSuffixOf)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, annotateShow, assert, cover, diff, forAllWith, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Handover.Api (
    LastCommand (..),
    Leaving (..),
    LeavingRow (..),
    Tokens (..),
    leavingList,
    newestOnes,
 )
import Shared.Show (utf8Bytes)
import Shared.Stored.Text (flattened, oneLineText)
import Shared.Stored.Tier (Tier (..))
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled qualified as Spelled
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)
import Text.Read (readMaybe)

spec :: Spec
spec = describe "Processes.Handover.View.Leaving" $ do
    describe "leavingList" $ do
        it "prints what can move, how to move it and the command that hands over" $ do
            let rows =
                    [ row 12 Core "permission \"merge when gr...\"" "~120" []
                    , row 31 Useful "note \"ci\"" "~850" []
                    , row 40 Useful "plan.md" "~9.1k" [41]
                    , row 42 Core "log.txt" "~22k" [43, 44]
                    ]

            leavingList (leaving rows)
                `shouldBe` [ "not handed over yet: nothing was logged. Move a line with `state retier <seq> --tier core|useful|archive`, then run the last line."
                           , "core: ~14k tok, 2 pages"
                           , "  12  core    permission \"merge when gr...\"  ~120"
                           , "  31  useful  note \"ci\"                      ~850"
                           , "  40  useful  plan.md                        ~9.1k  (digest 41)"
                           , "  42  core    log.txt                        ~22k   (digests 43, 44)"
                           , "archive: 168 items"
                           , "state record title \"<words>\""
                           , "state handover --reason context --summary \"half done\" --reviewed"
                           ]

        it "prints no row and no count when nothing can move" $
            leavingList (leaving [])
                `shouldBe` [ "not handed over yet: nothing was logged. Move a line with `state retier <seq> --tier core|useful|archive`, then run the last line."
                           , "core: ~14k tok, 2 pages"
                           , "archive: 168 items"
                           , "state record title \"<words>\""
                           , "state handover --reason context --summary \"half done\" --reviewed"
                           ]

        it "prints 140 short rows whole" $ do
            let list = leavingList (leaving (map plain [1 .. 140]))

            shownSeqs list `shouldBe` [1 .. 140]
            earlierCount list `shouldBe` 0

        it "counts the oldest row past 140 with its digests" $ do
            let list =
                    leavingList
                        (leaving (row 1 Core "note \"a\"" "~1" [2, 3] : map plain [4 .. 143]))

            shownSeqs list `shouldBe` [4 .. 143]
            filter ("..." `Text.isPrefixOf`) list
                `shouldBe` ["... 3 earlier: state dump r7f2"]

        it "fills the page when the rows are too wide to all fit" $ do
            let wide n = row n Useful (Text.replicate 80 "\x1F600") "~1" []
                list = leavingList (leaving (map wide [1 .. 140]))

            earlierCount list `shouldSatisfy` (> 0)
            bytes list `shouldSatisfy` (\size -> size > 24_500 && size < 25_000)

        it "counts a row wider than the page and shows the others" $ do
            let tooWide = row 3 Useful (Text.replicate 25_000 "x") "~1" [4]
                list = leavingList (leaving [plain 1, plain 2, tooWide])

            shownSeqs list `shouldBe` [1, 2]
            earlierCount list `shouldBe` 2

        it "repeats a typed command of 2,000 characters" $ do
            let command = Text.replicate 2_000 "x"

            drop 3 (leavingList (typing command (leaving [])))
                `shouldBe` ["state record title \"<words>\"", command]

        it "asks to fill in the slots of a command over 2,000 characters" $
            drop 4 (leavingList (typing (Text.replicate 2_001 "x") (leaving [])))
                `shouldBe` slotted

        it "asks to fill in the slots of a command that spans lines" $
            drop 4 (leavingList (typing "state handover --summary \"a\nb\"" (leaving [])))
                `shouldBe` slotted

        it "stays under one page, whatever the rows and the command say" . hedgehog $ do
            given <- forAllWith summary genLeaving
            let list = leavingList given
            cover 10 "a row is left out" (earlierCount list > 0)
            cover
                5
                "bytes, not rows, cut it"
                (earlierCount list > 0 && length (rowLines list) < 140)
            cover 10 "every row fits" (earlierCount list == 0)

            diff (bytes list) (<) 25_000
            diff (length (rowLines list)) (<=) 140

        it "shows the newest rows it was given and counts all the others" . hedgehog $ do
            given <- forAllWith summary genLeaving
            let list = leavingList given
                asGiven = [(r.seq, r.digests) | r <- given.rows]
                shown = map readRow (rowLines list)
            annotateShow shown

            assert (shown `isSuffixOf` asGiven)
            numbers shown + earlierCount list === numbers asGiven

    describe "newestOnes" $ do
        it "counts the earlier items above the newest" $
            newestOnes 2 "state dump r1" ["a", "b", "c", "d"]
                `shouldBe` ["... 2 earlier: state dump r1", "c", "d"]

        it "gives back items that all fit" $
            newestOnes 2 "state dump r1" ["a", "b"] `shouldBe` ["a", "b"]

slotted :: [Text]
slotted =
    [ "your command is too long to print on one line. Fill in each <slot> of this one, then run it:"
    , "state handover --reason context --summary \"<where the work stands>\" --reviewed"
    ]

-- | The same list, its command typed so.
typing :: Text -> Leaving -> Leaving
typing typed given =
    given
        { lastCommand = LastCommand {typed, withSlots = given.lastCommand.withSlots}
        }

leaving :: [LeavingRow] -> Leaving
leaving rows =
    Leaving
        { run = Spelled.run
        , coreTokens = Tokens 14_000
        , corePages = 2
        , rows
        , archived = 168
        , titleCommand = "state record title \"<words>\""
        , lastCommand =
            LastCommand
                { typed = "state handover --reason context --summary \"half done\" --reviewed"
                , withSlots =
                    "state handover --reason context --summary \"<where the work stands>\" --reviewed"
                }
        }

plain :: Natural -> LeavingRow
plain n = row n Useful "note \"ci\"" "~850" []

row :: Natural -> Tier -> Text -> Text -> [Natural] -> LeavingRow
row seq' tier name cost digests = LeavingRow {seq = seq', tier, name = flattened name, cost, digests}

-- | Rows with rising numbers, from none to twice the cap, and a command of any text.
genLeaving :: Gen Leaving
genLeaving = do
    width <- Gen.element [2, 130]
    count <- Gen.int (Range.constant 0 280)
    gaps <- Gen.list (Range.singleton count) (Gen.integral (Range.linear 0 3))
    rows <-
        traverse (genRow width) (zip (scanl (\n gap -> n + 4 + gap) 1 gaps) gaps)
    typed <- genLong 1_000 Gen.unicode
    archived <- Gen.int (Range.linear 0 10_000)
    pure (typing typed (leaving rows)) {archived}

-- | A row and its digests, numbered right after it. Its name is quoted, as the caller hands it in.
genRow :: Int -> (Natural, Natural) -> Gen LeavingRow
genRow width (n, digestCount) = do
    tier <- Gen.element [Core, Useful]
    word <- genLong width Gen.unicode
    cost <- ("~" <>) . tshow <$> Gen.int (Range.linear 1 999)
    pure
        ( row
            n
            tier
            ("note \"" <> word <> "\"")
            cost
            (take (fromIntegral digestCount) [n + 1 ..])
        )

-- | A short text of any characters, repeated: a long one drawn whole takes the suite minutes.
genLong :: Int -> Gen Char -> Gen Text
genLong times char =
    Text.replicate
        <$> Gen.int (Range.linear 0 times)
        <*> Gen.text (Range.linear 0 3) char

-- | A failing case in one line: 280 rows of any text are no help to read.
summary :: Leaving -> String
summary given =
    show [(r.seq, r.digests, Text.length (oneLineText r.name)) | r <- given.rows]
        <> " typed "
        <> show given.lastCommand.typed

bytes :: [Text] -> Int
bytes = fromIntegral . utf8Bytes . Text.unlines

-- | The rows' lines are the ones between the core's size and the count or the archive.
rowLines :: [Text] -> [Text]
rowLines = takeWhile ("  " `Text.isPrefixOf`) . drop 2

shownSeqs :: [Text] -> [Natural]
shownSeqs = map (fst . readRow) . rowLines

-- | A row's number and its digests' numbers, which follow the last quote of its name.
readRow :: Text -> (Natural, [Natural])
readRow line =
    ( number (Text.strip line)
    , map number (drop 1 (Text.split (`elem` ['(', ',']) afterName))
    )
  where
    afterName = Text.takeWhileEnd (/= '"') line
    number = read . Text.unpack . Text.takeWhile isDigit . Text.dropWhile (not . isDigit)

earlierCount :: [Text] -> Int
earlierCount list =
    sum
        [ n
        | line <- drop 2 list
        , Just rest <- [Text.stripPrefix "... " line]
        , (count, " earlier: state dump r7f2") <- [Text.breakOn " earlier" rest]
        , Just n <- [readMaybe (Text.unpack count)]
        ]

numbers :: [(Natural, [Natural])] -> Int
numbers rows = length rows + length (foldMap snd rows)
