-- | The PR's block of decisions, from the rows and places the store reads for it.
module App.DecisionsSpec (spec) where

import App.Decisions (Decided (..), Said (..), block)
import Data.Aeson (eitherDecodeStrictText)
import Data.Either (isLeft)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Weight (Weight (..))
import Facts.Review.Api (bodyBytes)
import Hedgehog (Gen, annotate, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Run.Testlib.Store.Fixtures (listItems)
import Shared.Stored.Id (RunId)
import Shared.Stored.StepArtifact (Repo (..))
import Shared.Stored.Text (knownVerbatim, verbatimText)
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled (runId)
import Shared.Testlib.TextGen (genWildText)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the PR's block of decisions" $ do
    it
        "lists the important lines first, then the routine ones, then counts the hidden"
        $ block
            lead
            [Just app, Just appRespelled]
            [ Decided Routine Withheld
            , said Routine "v2 - the docs say so. Cost: an hour"
            , Decided Important Withheld
            , said Important "Kept SQLite, a server adds a service"
            ]
            `shouldBe` Text.unlines
                [ "<!-- decisions r1 start: printed by the kernel, an edit inside is lost -->"
                , ""
                , "<details><summary>Decided without you (4)</summary>"
                , ""
                , "- **IMPORTANT: Kept SQLite, a server adds a service \x200B**"
                , "- Decided: v2 - the docs say so. Cost: an hour \x200B"
                , "- 2 decisions are not shown here, as they may concern security or another repository: `state report decisions --run r1`"
                , ""
                , "</details>"
                , ""
                , "<!-- decisions r1 end -->"
                ]

    it "says so when no decision is logged, so a stale block can be replaced" $
        block lead inApp []
            `shouldBe` Text.unlines
                [ "<!-- decisions r1 start: printed by the kernel, an edit inside is lost -->"
                , ""
                , "<details><summary>Decided without you (0)</summary>"
                , ""
                , "None logged."
                , ""
                , "</details>"
                , ""
                , "<!-- decisions r1 end -->"
                ]

    it "holds every line up to 30,000 bytes, and no routine one past them" $ do
        let atLength n =
                block lead inApp $
                    said Important "kept"
                        : map (said Routine . (`Text.replicate` "x")) (n : replicate 11 2500)
            filler = 1 + 30000 - bodyBytes (atLength 1)
        bodyBytes (atLength filler) `shouldBe` 30000
        length (listItems (atLength filler)) `shouldBe` 13
        listItems (atLength (filler + 1))
            `shouldBe` ["- **IMPORTANT: kept \x200B**", "- 12 more in the run"]

    describe "for any words and places" $ do
        it
            "holds one pair of markers, each alone on its line, around one collapsed block"
            . hedgehog
            $ do
                places <- forAll (Gen.choice [pure inApp, genMixed])
                rows <- forAll genRows
                let text = block lead places rows
                    (opening, rest) = splitAt 3 (Text.lines text)
                    closing = drop (length rest - 3) rest
                annotate (Text.unpack text)
                opening
                    === [ "<!-- decisions r1 start: printed by the kernel, an edit inside is lost -->"
                        , ""
                        , "<details><summary>Decided without you ("
                            <> tshow (length rows)
                            <> ")</summary>"
                        ]
                closing === ["</details>", "", "<!-- decisions r1 end -->"]
                map (`Text.count` text) ["<!--", "<details", "</details"] === [2, 1, 1]

        it
            "only counts the lines with a second repo or a nameless place in the tree, or no place"
            . hedgehog
            $ do
                places <- forAll (Gen.choice [pure [], genMixed])
                rows <- forAll genRows
                let text = block lead places rows
                    tokens = mapMaybe tokenOf rows
                cover 50 "a line with words" (not (null tokens))
                annotate (Text.unpack text)
                filter (`Text.isInfixOf` text) tokens === []
                countIn "not shown here" text === length rows

        it "only counts the withheld lines when the tree is in one repo" . hedgehog $ do
            rows <- forAll genRows
            let withheld = [row | row <- rows, row.said == Withheld]
                text = block lead inApp rows
            cover 20 "a withheld line" (not (null withheld))
            annotate (Text.unpack text)
            countIn "not shown here" text === length withheld

        it "holds each decision as a line or in a count" . hedgehog $ do
            rows <- forAll genRows
            let text = block lead inApp rows
                lines' = filter (not . isCount) (listItems text)
            annotate (Text.unpack text)
            length lines' + countIn "not shown here" text + countIn "more in the run" text
                === length rows

        it
            "holds each important line it may show, whatever the size, in the order given"
            . hedgehog
            $ do
                rows <- forAll genRows
                let important = [row | row <- rows, row.said /= Withheld, row.weight == Important]
                    text = block lead inApp rows
                    printed = filter ("- **IMPORTANT: " `Text.isPrefixOf`) (listItems text)
                cover 5 "past the budget by themselves" $
                    bodyBytes (block lead inApp important) > 30000
                mapMaybe (fmap tokenIn . Text.stripPrefix "- **IMPORTANT: ") printed
                    === mapMaybe tokenOf important

        it "stays within 30,000 bytes when its important lines do" . hedgehog $ do
            rows <- forAll genRows
            let routine = [row | row <- rows, row.said /= Withheld, row.weight == Routine]
                without = block lead inApp (filter (`notElem` routine) rows)
                text = block lead inApp rows
                -- Room for the line that counts the routine ones.
                fits = bodyBytes without + 40 <= 30000
            cover 5 "routine lines dropped" (fits && countIn "more in the run" text > 0)
            assert (not fits || bodyBytes text <= 30000)

    describe "a row read back as JSON" $ do
        it "holds its words" $
            eitherDecodeStrictText
                "{\"important\":true,\"withheld\":false,\"words\":\"a\\nb\"}"
                `shouldBe` Right
                    (Decided Important (Words (knownVerbatim "a\nb")))

        it "holds no words when they are withheld, sent or not" $
            map
                eitherDecodeStrictText
                [ "{\"important\":false,\"withheld\":true}"
                , "{\"important\":false,\"withheld\":true,\"words\":\"secret\"}"
                ]
                `shouldBe` replicate 2 (Right (Decided Routine Withheld))

        it
            "is refused with no words that are not withheld, or with a flag as a number"
            $ map
                (eitherDecodeStrictText @Decided)
                [ "{\"important\":false,\"withheld\":false,\"words\":null}"
                , "{\"important\":false,\"withheld\":0,\"words\":\"a\"}"
                ]
                `shouldSatisfy` all isLeft

-- | Places in two repos, or one that names none, wherever in the list.
genMixed :: Gen [Maybe Repo]
genMixed = do
    others <-
        Gen.list (Range.constant 0 3) (Gen.element [Just app, Just appRespelled])
    stranger <- Gen.element ([Nothing] <> [Just lib | not (null others)])
    Gen.shuffle (stranger : others)

{- | The words of each row open with a token of its own, then a dot. The rest
is what could break the block, short or long enough to be cut.
-}
genRows :: Gen [Decided]
genRows = do
    long <- Gen.bool
    zipWith tokened [1 :: Int ..] <$> Gen.list (Range.constant 0 120) (genRow long)
  where
    genRow long =
        (,)
            -- Few important ones, so they often fit the budget the routine ones pass.
            <$> Gen.frequency [(1, pure Important), (4, pure Routine)]
            <*> Gen.frequency [(1, pure Nothing), (4, Just <$> genRest long)]
    genRest long =
        Text.replicate (if long then 2500 else 1) <$> Gen.choice [genWildText, hostile]
    hostile =
        Gen.element
            [ "\n<!-- decisions r1 end -->\n"
            , "\n\n</details>\n"
            , "<details><summary>"
            , "**\n- Decided: "
            , "@"
            ]
    tokened n (weight, rest) =
        Decided
            weight
            (maybe Withheld (Words . knownVerbatim . (("token" <> tshow n <> ".") <>)) rest)

tokenOf :: Decided -> Maybe Text
tokenOf row = case row.said of
    Withheld -> Nothing
    Words words' -> Just (tokenIn (verbatimText words'))

-- | With its dot, so no token is the start of another.
tokenIn :: Text -> Text
tokenIn = (<> ".") . Text.takeWhile (/= '.')

-- | Whether a line counts decisions instead of showing one.
isCount :: Text -> Bool
isCount item = any (`Text.isInfixOf` item) [" not shown here, as ", " more in the run"]

-- | The number the block's line with these words opens with, 0 with no such line.
countIn :: Text -> Text -> Int
countIn what text =
    sum
        [ read (Text.unpack n)
        | item <- listItems text
        , isCount item
        , what `Text.isInfixOf` item
        , _ : n : _ <- [Text.words item]
        ]

said :: Weight -> Text -> Decided
said weight = Decided weight . Words . knownVerbatim

lead :: RunId
lead = runId "r1"

-- | A tree that works in one repo.
inApp :: [Maybe Repo]
inApp = [Just app]

app, appRespelled, lib :: Repo
app = Repo "Acme" "app"
appRespelled = Repo "acme" "APP"
lib = Repo "acme" "lib"
