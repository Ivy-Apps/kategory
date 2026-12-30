module Processes.Evals.View.ReviewReportSpec (spec) where

import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day, fromGregorian)
import Hedgehog (assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Evals.Api hiding (report)
import Processes.Evals.Testlib.Reviews
import Shared.Show (utf8Bytes)
import Test.Hspec (
    Spec,
    describe,
    it,
    shouldBe,
    shouldNotSatisfy,
    shouldSatisfy,
 )
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the first line" $
        it "says the verdict, both counts, and what did not finish or is missing" $
            map
                (Text.takeWhile (/= '\n') . page)
                [ tenPairs [found, found, quiet] [quiet, quiet, quiet]
                , tenPairs [found, stopped, quiet] [quiet, quiet, found]
                , tenPairs [found] [quiet]
                ]
                `shouldBe` [ "# PASS: found 20 of 30, false alarms 0 of 30"
                           , "# FAIL: found 10 of 30 (10 unfinished), false alarms 10 of 30"
                           , "# NO VERDICT: found 10 of 30 (20 not counted), false alarms 0 of 30 (20 not counted)"
                           ]

    describe "the page" $ do
        it "has a row a pair, and tells to read the findings of one never found" $
            page
                ( pairOf "seen" (tried [found, quiet, quiet]) (tried [quiet, quiet, found])
                    :| [ pairOf "unseen" (tried [quiet, quiet, stopped]) (tried [quiet, quiet, quiet])
                       , pairOf "dead" (tried [stopped, stopped, stopped]) (tried [quiet, quiet, quiet])
                       ]
                )
                `holds` [ "| `seen` | 1 of 3 | 1 of 3 |  |\n"
                        , "| `unseen` | 0 of 3 (1 unfinished) | 0 of 3 | read its findings: the words may be wrong |\n"
                        , "| `dead` | 0 of 3 (3 unfinished) | 0 of 3 |  |\n"
                        ]

        it "names what it ran on, its tokens and its cost" $
            page (tenPairs [found] [quiet])
                `holds` [ "aaa` on 2026-12-29 (UTC), `deepseek-flash, client 1.2.3`"
                        , "Tokens: 200 input, of them 140 read from the cache and 40 written to it, and 100 output."
                        , "Cost: $0.20 by the client's own sum, up to double at peak."
                        ]

        it "names each day that its trials ran" $
            page (monday [found] <> tuesday [found])
                `holds` ["aaa` on 2026-12-28 and 2026-12-29 (UTC), "]

        it "lists each trial that is unfinished, lost, extra, unknown or went looking" $ do
            let odd' = Finished [bugFinding {severity = Left (UnknownReportWord "critical")}]
                looking = Map.map (\result -> result {use = result.use {lookedAt = ["a secret path"]}})
                text =
                    page
                        ( pairOf
                            "p"
                            (tried [stopped, odd'])
                            (looking (tried [quiet, quiet, quiet, quiet]))
                            :| []
                        )
            text
                `holds` [ "- `p/bug/1`: `no review began`\n"
                        , "- `p/bug/2`: a word in its report is unknown: `critical`\n"
                        , "- `p/bug/3`: lost, it left no result\n"
                        , "- `p/twin/4`: not one of the trials the eval asks for\n"
                        , "where the answers are\n\n- `p/twin/1`\n"
                        ]
            text `shouldNotSatisfy` Text.isInfixOf "a secret path"

        it "shows each posted finding with what it counts for, and no other" $ do
            let text =
                    page
                        (pairOf "p" (tried [Finished [bugFinding, unproven]]) (tried [found]) :| [])
                unproven = bugFinding {title = "Only a guess", placement = Right Unproven}
            text
                `holds` [ "`p/bug/1`, `Major`, `inline`, `src/a.sh`, a hit:\n\n```\nThe retry never ends\n\nSeen in the diff.\n```\n"
                        , "`p/twin/1`, `Major`, `inline`, `src/a.sh`, a false alarm:"
                        ]
            text `shouldNotSatisfy` Text.isInfixOf "Only a guess"

        it "shows what an unfinished review posted, as not counted on either side" $ do
            let text = page (pairOf "p" (tried [early]) (tried [early]) :| [])
                early =
                    cutShort
                        [bugFinding, bugFinding {title = "Only a guess", placement = Right Unproven}]
            text
                `holds` [ "| `p` | 0 of 3 (1 unfinished, 2 not counted) | 1 of 3 (1 unfinished, 2 not counted) |  |\n"
                        , "- `p/bug/1`: `not terminal`\n"
                        , "`p/bug/1`, `Major`, `inline`, `src/a.sh`, not counted, unfinished:\n\n```\nThe retry never ends\n"
                        , "`p/twin/1`, `Major`, `inline`, `src/a.sh`, not counted, unfinished:\n\n```\nThe retry never ends\n"
                        ]
            text `shouldNotSatisfy` Text.isInfixOf "Only a guess"

        it
            "keeps a finding inside its fence, with no control character, whatever it says"
            . hedgehog
            $ do
                title <-
                    forAll $
                        Text.concat
                            <$> Gen.list
                                (Range.linear 1 12)
                                (Gen.element ["```", "`````", "`", "\n", "\r", "\ESC", "\DEL", "#", "a"])
                cover 5 "a line of the title could close a plain fence" $
                    any
                        (\line -> Text.length line >= 3 && Text.all (== '`') line)
                        (Text.lines title)
                let block =
                        snd
                            ( Text.breakOn
                                "## Posted findings"
                                (page (onlyFinding bugFinding {title}))
                            )
                    lines' = filter (Text.isPrefixOf "```") (Text.lines block)
                    fence = Text.takeWhileEnd (== '`') (Text.stripEnd block)

                assert (Text.all (`notElem` ['\r', '\ESC', '\DEL']) block)
                length (filter (>= fence) (filter (Text.all (== '`')) lines')) === 2

    describe "runPage" $ do
        let long = Finished [bugFinding {why = Text.replicate 60000 "é"}]
            report = reportOn (tenPairs [long, long, long] [quiet, quiet, quiet]) Nothing

        it "stays under GitHub's limit with the table whole, and says what it left out" $ do
            runPage report `shouldSatisfy` ((<= 1048576) . utf8Bytes)
            runPage report
                `holds` [ "# PASS: found 30 of 30"
                        , "| `p9` | 3 of 3 | 0 of 3 |"
                        , "22 more findings are in the full report"
                        ]

        it "leaves every finding in the full report" $
            Text.count "a hit:" (fullReport report) `shouldBe` 30

    describe "beside an earlier run" $ do
        let good = tenPairs [found, found, found] [quiet, quiet, quiet]
            bad = tenPairs [quiet, quiet, quiet] [quiet, quiet, quiet]
            beside before now = runPage (reportOn now (Just (dated before)))
            warned =
                Text.isInfixOf
                    "Warning: the trials of both runs are not known to be all of one day."

        it
            "says no change was seen and what it can miss, never that there is no regression"
            $ do
                let text = beside good good
                text
                    `holds` [ "Bugs found: no change seen."
                            , "Twins left quiet: no change seen."
                            , "seen about 1 time in 3"
                            ]
                text `shouldNotSatisfy` Text.isInfixOf "no regression"

        it "says which side is worse, with the counts" $
            beside good bad
                `holds` [ "Bugs found: **significantly worse** than the earlier run."
                        , "passes: 30 of 30 to 0 of 30, 100 points down"
                        , "Twins left quiet: no change seen."
                        ]

        it "gives the days of both runs" $
            beside (monday [found]) (tuesday [found])
                `holds` [ "Earlier: harness commit `" <> Text.replicate 40 "a" <> "` on 2026-12-28 (UTC)"
                        , "This run: harness commit `" <> Text.replicate 40 "a" <> "` on 2026-12-29 (UTC)"
                        ]

        it "warns unless all trials of both runs ran on one same day" $ do
            let both = monday [found] <> tuesday [found]
                lost = tuesday []
            map
                (warned . uncurry beside)
                [ (tuesday [found], tuesday [found])
                , (monday [found], tuesday [found])
                , (tuesday [found], both)
                , (both, tuesday [found])
                , (both, both)
                , (lost, tuesday [found])
                , (lost, lost)
                ]
                `shouldBe` [False, True, True, True, True, True, True]

        it "refuses other pairs, and keeps its own verdict" $
            beside (pairOf "other" mempty mempty :| []) good
                `holds` [ "# PASS: "
                        , "Bugs found: not compared: `the cases are not those of the earlier run`."
                        ]
  where
    reportOn pairs = reviewReport "out" (runOn pairs) pairs
    page pairs = runPage (reportOn pairs Nothing)
    dated pairs =
        DatedRun
            { run = runOn pairs
            , days = daysOf (foldMap usesOf pairs)
            }
    monday = onDay "monday" (fromGregorian 2026 12 28)
    tuesday = onDay "tuesday" (fromGregorian 2026 12 29)
    onlyFinding finding = pairOf "p" (tried [Finished [finding]]) mempty :| []
    onDay :: Text -> Day -> [ReviewTrial] -> NonEmpty ReviewedPair
    onDay name day bug =
        pairOf
            name
            (Map.map (\result -> result {use = result.use {day}}) (tried bug))
            mempty
            :| []
    holds :: Text -> [Text] -> IO ()
    holds text = traverse_ (\part -> text `shouldSatisfy` Text.isInfixOf part)
