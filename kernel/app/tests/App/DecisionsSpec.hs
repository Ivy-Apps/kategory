-- | The PR's block of decisions, from the rows and repos the store reads for it.
module App.DecisionsSpec (spec) where

import App.Decisions (Decided (..), Said (..), block)
import Data.Aeson (eitherDecodeStrictText)
import Data.Either (isLeft)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Weight (Weight (..))
import Facts.Review.Api (bodyBytes)
import Hedgehog (Gen, annotate, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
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
            (Map.fromList [(lead, app), (child, lib)])
            [ said lead Important "Kept SQLite, a server adds a service"
            , Decided lead Important Withheld
            , said lead Routine "v2 - the docs say so. Cost: an hour"
            , said child Routine "The other repo's words"
            ]
            `shouldBe` Text.unlines
                [ "<!-- decisions r1 start: printed by the kernel, an edit inside is lost -->"
                , ""
                , "<details><summary>Decided without you (4)</summary>"
                , ""
                , "- **IMPORTANT: Kept SQLite, a server adds a service \x200B**"
                , "- Decided: v2 - the docs say so. Cost: an hour \x200B"
                , "- 2 decisions are not shown here, as they concern security or another repository: see the run"
                , ""
                , "</details>"
                , ""
                , "<!-- decisions r1 end -->"
                ]

    it "says so when no decision is logged, so a stale block can be replaced" $
        block lead (Map.singleton lead app) []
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

    it "shows the words of a lead that names no repo when its tree works in one" $
        items
            ( block
                lead
                (Map.singleton child app)
                [said lead Routine "a", said child Routine "b"]
            )
            `shouldBe` ["- Decided: a \x200B", "- Decided: b \x200B"]

    it
        "only counts the words of a lead that names no repo when its tree works in two"
        $ items
            ( block
                lead
                (Map.fromList [(child, app), (runId "r3", lib)])
                [said lead Routine "a"]
            )
            `shouldBe` [ "- 1 decision is not shown here, as it concerns security or another repository: see the run"
                       ]

    it "holds every line up to 30,000 bytes, and no routine one past them" $ do
        let atLength n =
                block lead (Map.singleton lead app) $
                    said lead Important "kept"
                        : map (said lead Routine . (`Text.replicate` "x")) (n : replicate 11 2500)
            filler = 1 + 30000 - bodyBytes (atLength 1)
        bodyBytes (atLength filler) `shouldBe` 30000
        length (items (atLength filler)) `shouldBe` 13
        items (atLength (filler + 1))
            `shouldBe` ["- **IMPORTANT: kept \x200B**", "- 12 more in the run"]

    describe "for any words, runs and repos" $ do
        it
            "holds one pair of markers, each alone on its line, around one collapsed block"
            . hedgehog
            $ do
                Tree {repos, rows} <- forAll genTree
                let text = block lead repos rows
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

        it "never prints the words of a withheld line or of another repo's" . hedgehog $ do
            tree <- forAll genTree
            let withheld = [row | row <- tree.rows, row.said == Withheld]
                foreign' = [row | row <- tree.rows, row.said /= Withheld, row `notElem` shownOf tree]
                text = block lead tree.repos tree.rows
            cover 20 "a withheld line" (not (null withheld))
            cover 20 "a line of another repo, or of none known" (not (null foreign'))
            annotate (Text.unpack text)
            filter (`Text.isInfixOf` text) (mapMaybe tokenOf foreign') === []
            -- A withheld row holds no words: it is only counted.
            countIn "not shown here" text === length withheld + length foreign'

        it "holds each decision as a line or in a count" . hedgehog $ do
            tree <- forAll genTree
            let text = block lead tree.repos tree.rows
                lines' = filter (not . isCount) (items text)
            annotate (Text.unpack text)
            length lines' + countIn "not shown here" text + countIn "more in the run" text
                === length tree.rows

        it
            "holds each important line it may show, whatever the size, in the order given"
            . hedgehog
            $ do
                tree <- forAll genTree
                let important = [row | row <- shownOf tree, row.weight == Important]
                    text = block lead tree.repos tree.rows
                    printed = filter ("- **IMPORTANT: " `Text.isPrefixOf`) (items text)
                cover 5 "past the budget by themselves" $
                    bodyBytes (block lead tree.repos important) > 30000
                mapMaybe (fmap tokenIn . Text.stripPrefix "- **IMPORTANT: ") printed
                    === mapMaybe tokenOf important

        it "stays within 30,000 bytes when its important lines do" . hedgehog $ do
            tree <- forAll genTree
            let routine = [row | row <- shownOf tree, row.weight == Routine]
                without = block lead tree.repos (filter (`notElem` routine) tree.rows)
                text = block lead tree.repos tree.rows
                -- Room for the line that counts the routine ones.
                fits = bodyBytes without + 40 <= 30000
            cover 5 "routine lines dropped" (fits && countIn "more in the run" text > 0)
            assert (not fits || bodyBytes text <= 30000)

    describe "a row read back as JSON" $ do
        it "holds its words" $
            eitherDecodeStrictText
                "{\"runId\":\"r1\",\"important\":true,\"withheld\":false,\"words\":\"a\\nb\"}"
                `shouldBe` Right (said lead Important "a\nb")

        it "holds no words when they are withheld, sent or not" $
            map
                eitherDecodeStrictText
                [ "{\"runId\":\"r1\",\"important\":false,\"withheld\":true}"
                , "{\"runId\":\"r1\",\"important\":false,\"withheld\":true,\"words\":\"secret\"}"
                ]
                `shouldBe` replicate 2 (Right (Decided lead Routine Withheld))

        it "is refused with no words that are not withheld, or with a flag as a number" $
            map
                (eitherDecodeStrictText @Decided)
                [ "{\"runId\":\"r1\",\"important\":false,\"withheld\":false,\"words\":null}"
                , "{\"runId\":\"r1\",\"important\":false,\"withheld\":0,\"words\":\"a\"}"
                ]
                `shouldSatisfy` all isLeft

-- | A run tree under 'lead': its repos, the runs whose words its PR may show, and its rows.
data Tree = Tree {repos :: Map RunId Repo, open :: [RunId], rows :: [Decided]}
    deriving stock (Show)

shownOf :: Tree -> [Decided]
shownOf tree = [row | row <- tree.rows, row.said /= Withheld, row.run `elem` tree.open]

{- | The words of each row open with a token of its own, then a dot. The rest
is what could break the block, short or long enough to be cut.
-}
genTree :: Gen Tree
genTree = do
    (repos, open) <- Gen.element trees
    long <- Gen.bool
    rows <- Gen.list (Range.constant 0 40) (genRow long)
    pure Tree {repos, open, rows = zipWith tokened [1 :: Int ..] rows}
  where
    genRow long =
        (,,)
            <$> Gen.element runs
            <*> Gen.enumBounded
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
    tokened n (run, weight, rest) =
        Decided
            run
            weight
            (maybe Withheld (Words . knownVerbatim . (("token" <> tshow n <> ".") <>)) rest)

{- | The repos a tree's runs name, and the runs whose words the lead's PR may
show then. The second run spells the lead's repo in another case.
-}
trees :: [(Map RunId Repo, [RunId])]
trees =
    [ (Map.fromList [(lead, app), (child, Repo "acme" "APP")], runs)
    ,
        ( Map.fromList [(lead, app), (child, Repo "acme" "APP"), (runId "r3", lib)]
        , [lead, child]
        )
    , (Map.fromList [(child, app)], runs)
    , (Map.fromList [(child, app), (runId "r3", lib)], [])
    , (Map.empty, [])
    ]

runs :: [RunId]
runs = [lead, child, runId "r3", runId "r4"]

tokenOf :: Decided -> Maybe Text
tokenOf row = case row.said of
    Withheld -> Nothing
    Words words' -> Just (tokenIn (verbatimText words'))

-- | With its dot, so no token is the start of another.
tokenIn :: Text -> Text
tokenIn = (<> ".") . Text.takeWhile (/= '.')

-- | The list's lines.
items :: Text -> [Text]
items = filter ("- " `Text.isPrefixOf`) . Text.lines

-- | Whether a line counts decisions instead of showing one.
isCount :: Text -> Bool
isCount item = any (`Text.isSuffixOf` item) ["see the run", "more in the run"]

-- | The number the block's line with these words opens with, 0 with no such line.
countIn :: Text -> Text -> Int
countIn what text =
    sum
        [ read (Text.unpack n)
        | item <- items text
        , isCount item
        , what `Text.isInfixOf` item
        , _ : n : _ <- [Text.words item]
        ]

said :: RunId -> Weight -> Text -> Decided
said run weight = Decided run weight . Words . knownVerbatim

lead, child :: RunId
lead = runId "r1"
child = runId "r2"

app, lib :: Repo
app = Repo "Acme" "app"
lib = Repo "acme" "lib"
