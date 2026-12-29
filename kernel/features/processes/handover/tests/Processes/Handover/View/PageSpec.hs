-- | The page law: a handover's pages fit, are full, and join back to its text.
module Processes.Handover.View.PageSpec (spec) where

import Data.Foldable (fold, for_, toList)
import Data.List (genericLength, unsnoc)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust)
import Data.Semigroup (stimes)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, assert, cover, diff, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Handover.View.Page
import Processes.Handover.View.Section (Section (..), sectionText)
import Shared.Show (utf8Bytes)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.Words (tshow)
import Shared.Testlib.IdGen (genRunId)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "pages" $ do
        it "gives the whole text back when their bodies are joined" . hedgehog $ do
            under <- forAll roomyUnder
            sections <- forAll genSections
            let cut = pages (bytesOf under) sections
                text = foldMap sectionText sections
            cover 20 "several pages" (length cut > 1)
            cover 10 "a line longer than a page" (any endsInside cut)
            cover
                20
                "characters of many bytes"
                (utf8Bytes text > fromIntegral (Text.length text))
            foldMap (.body) cut === text

        it "never prints a page over the limit" . hedgehog $ do
            under <- forAll roomyUnder
            sections <- forAll genSections
            let cut = pages (bytesOf under) sections
            cover 5 "a full page cut inside a line" $
                any (\page -> endsInside page && reserved under page == pageLimit.count) cut
            cover 10 "a repeated title" (any (isJust . (.heading)) cut)
            for_ cut $ \page -> diff (utf8Bytes (pageText under page)) (<=) pageLimit.count

        it "leaves no page room for what the next one starts with" . hedgehog $ do
            under <- forAll roomyUnder
            sections <- forAll genSections
            let cut = toList (pages (bytesOf under) sections)
                rests = drop 1 (scanr ((<>) . (.body)) "" cut)
            cover 20 "several pages" (length cut > 1)
            for_ (zip3 cut (drop 1 cut) rests) $ \(page, next, rest) ->
                diff (reserved under page + startOf page next rest) (>) pageLimit.count

        it
            "ends, with a character at least on each page, whatever is printed under them"
            . hedgehog
            $ do
                under <- forAll (Gen.integral (Range.linear 0 (2 ^ (65 :: Int))))
                sections <- forAll genSections
                let cut = pages (Bytes under) sections
                    text = foldMap sectionText sections
                cover 20 "no room at all" (under >= pageLimit.count)
                foldMap (.body) cut === text
                assert (Text.null text || not (any (Text.null . (.body)) cut))

        it "numbers the pages from 1 to their total" $ do
            let cut = pages (Bytes 0) (rowsUnder "rows:" 3000 :| [])
            fmap (.number) cut `shouldBe` PageNo 1 :| [PageNo 2, PageNo 3]
            toList (fmap (.total) cut) `shouldSatisfy` all (== PageNo 3)

        it "gives one empty page for sections with no lines" $
            pages (Bytes 0) (Section Nothing [] :| [])
                `shouldBe` Page (PageNo 1) (PageNo 1) Nothing "" :| []

        it "cuts a long line between characters, never inside one" $ do
            -- 22 bytes stay free for the widest page line, one for the newline.
            let cut = pages (Bytes 0) (Section Nothing [Text.replicate 10_000 "\x20AC"] :| [])
            map (Text.length . (.body)) (toList cut) `shouldBe` [8325, 1676]

        it "starts a line that fits no page on a fresh one" $ do
            let long = Text.replicate 30_000 "x"
                cut = pages (Bytes 0) (Section Nothing ["short", long] :| [])
            (NonEmpty.head cut).body `shouldBe` "short\n"

    describe "pageText" $ do
        it "prints the only page with no page line" $
            fmap (pageText []) (pages (Bytes 0) (Section (Just "notes:") ["  one"] :| []))
                `shouldBe` "notes:\n  one\n" :| []

        it
            "repeats the title of the section a page starts inside, clipped to 120 characters"
            $ do
                let title = Text.replicate 130 "t"
                    cut = pages (Bytes 0) (rowsUnder title 3000 :| [])
                map (take 2 . Text.lines . pageText []) (toList cut)
                    `shouldBe` [ ["page 1 of 3", title]
                               , ["page 2 of 3", Text.replicate 120 "t" <> "..."]
                               , ["page 3 of 3", Text.replicate 120 "t" <> "..."]
                               ]

        it "repeats no title on a page that starts with one" $ do
            let full = Section (Just "long:") [Text.replicate 24_900 "x"]
                cut = pages (Bytes 0) (full :| [Section (Just "next:") [Text.replicate 100 "y"]])
            map (take 2 . Text.lines . pageText []) (drop 1 (toList cut))
                `shouldBe` [["page 2 of 2", "next:"]]

        it "puts the caller's last lines on lines of their own, also after a cut line" $
            pageText ["next"] (Page (PageNo 1) (PageNo 2) Nothing "half a li")
                `shouldBe` "page 1 of 2\nhalf a li\nnext\n"

    describe "pageAt" $ do
        let cut = pages (Bytes 0) (rowsUnder "rows:" 3000 :| [])
        it "picks a page by its number" $
            fmap (.number) (pageAt (PageNo 2) cut) `shouldBe` Just (PageNo 2)
        it "finds no page before the first or past the last, however large its number" $
            map (`pageAt` cut) [PageNo 0, PageNo 4, PageNo (2 ^ (64 :: Int) + 1)]
                `shouldBe` [Nothing, Nothing, Nothing]

    describe "placeOf" $ do
        it
            "names the page after each one, and tells the last of several from the only one"
            $ do
                map placeOf (toList (pages (Bytes 0) (rowsUnder "rows:" 3000 :| [])))
                    `shouldBe` [Before (PageNo 2), Before (PageNo 3), Last]
                fmap placeOf (pages (Bytes 0) (rowsUnder "rows:" 1 :| [])) `shouldBe` Only :| []

    describe "pagedBy"
        $ it
            "leads from page 1 to every page by the command under each one, and only the last says it is the last"
            . hedgehog
        $ do
            run <- forAll genRunId
            at <- forAll genLogPoint
            copies <- forAll (Gen.int (Range.constant 1 40))
            sections <- stimes copies <$> forAll genSections
            let printedAt cursor = pagedBy (resumeCommand (Just run)) cursor sections
                printed = followed run printedAt Cursor {page = PageNo 1, at}
                total = genericLength printed
                linesOf = map Text.lines printed
            cover 5 "one page" (total == 1)
            cover 20 "three pages or more" (total >= 3)
            printedAt Cursor {page = PageNo (total + 1), at} === Left (PageNo total)
            foldMap (filter ("page " `Text.isPrefixOf`) . take 1) linesOf
                === ["page " <> tshow n <> " of " <> tshow total | total > 1, n <- [1 .. total]]
            [n | (n, text) <- zip [1 ..] linesOf, "this is the last page" `elem` text]
                === [total | total > 1]
            for_ printed $ \text -> diff (utf8Bytes text) (<=) 25_000

    describe "resumePages"
        $ it
            "cuts a packet's first sections alone where it cuts them with more after them"
            . hedgehog
        $ do
            run <- forAll genRunId
            at <- forAll genLogPoint
            copies <- forAll (Gen.int (Range.constant 1 40))
            first <- stimes copies <$> forAll genSections
            later <- forAll genSections
            let bodies = map (.body) . toList . resumePages run at
                alone = bodies first
                together = bodies (first <> later)
            cover 20 "several pages" (length alone > 1)
            take (length alone - 1) together === take (length alone - 1) alone
            [ (end, start)
              | (end, start) <- drop (length alone - 1) (zip alone together)
              , not (end `Text.isPrefixOf` start)
              ]
                === []

    describe "parseCursor" $ do
        it "reads back every cursor's text" . hedgehog $ do
            cursor <- forAll genCursor
            parseCursor (cursorText cursor) === Just cursor
        it "reads zeros before a number as the number alone" . hedgehog $ do
            cursor <- forAll genCursor
            pageZeros <- forAll genZeros
            atZeros <- forAll genZeros
            let padded =
                    (pageZeros <> tshow cursor.page.no)
                        <> "@"
                        <> (atZeros <> tshow cursor.at.seq)
            parseCursor padded === Just cursor
        it "reads a text only when it is a cursor's own, but for zeros before a number"
            . hedgehog
            $ do
                junk <- forAll genNearCursor
                cover 1 "a cursor" (isJust (parseCursor junk))
                let unpadded = map (Text.dropWhile (== '0')) (Text.splitOn "@" junk)
                for_ (parseCursor junk) $ \cursor ->
                    cursorText cursor === Text.intercalate "@" unpadded
        it "refuses a missing part, a zero, a sign and a second point" $
            map
                parseCursor
                ["", "2", "2@", "@9", "0@9", "2@0", "00@9", "-2@9", "2@9@9", "2 @9"]
                `shouldBe` replicate 10 Nothing

-- | What the page at this cursor prints, then what the command under each page prints.
followed :: RunId -> (Cursor -> Either PageNo Text) -> Cursor -> [Text]
followed run printedAt = foldMap onward . printedAt
  where
    onward text = text : foldMap (followed run printedAt) (nextUnder text)
    nextUnder text =
        parseCursor =<< Text.stripPrefix command . snd =<< unsnoc (Text.lines text)
    command = "state resume " <> runIdText run <> " --page "

-- | Rows of 20 bytes, their newline and indent included, under a title.
rowsUnder :: Text -> Int -> Section
rowsUnder title rows = Section (Just title) (replicate rows ("  " <> Text.replicate 17 "r"))

endsInside :: Page -> Bool
endsInside page = not (Text.null page.body || "\n" `Text.isSuffixOf` page.body)

bytesOf :: [Text] -> Bytes
bytesOf = Bytes . utf8Bytes . Text.unlines

-- | A page's bytes as the cutter must count them: under the widest page line, not its own.
reserved :: [Text] -> Page -> Natural
reserved under page = utf8Bytes (pageText under page {number = widest, total = widest})

{- | The least the text after a page could add to it: a line cut there goes on
by a character, and any other cut by the whole next line, which its own page
prints under the repeated title.
-}
startOf :: Page -> Page -> Text -> Natural
startOf page next rest
    | endsInside page = utf8Bytes (Text.take 1 rest)
    | otherwise =
        utf8Bytes (Text.unlines (toList next.heading))
            + utf8Bytes (Text.takeWhile (/= '\n') rest <> "\n")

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
