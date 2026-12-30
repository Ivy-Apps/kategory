-- | @harness-eval reviews@ on made-up runs of the review eval.
module App.E2E.Evals.ReviewsSpec (spec) where

import App.E2E.Effects.TempRepo (inTree)
import App.E2E.Testlib.HarnessEval (findHarnessEval)
import Data.Aeson (
    Object,
    Value (Array, String),
    decodeStrict,
    encode,
    object,
    toJSON,
    (.=),
 )
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (traverse_)
import Data.List (isInfixOf)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec (
    Expectation,
    Spec,
    describe,
    it,
    runIO,
    shouldBe,
    shouldNotSatisfy,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "harness-eval reviews" $ do
    harnessEval <- runIO findHarnessEval
    -- A real report, whose findings say that the limiter resets on restart.
    found <-
        runIO
            (decodeUtf8 <$> ByteString.readFile "golden/report/review-report.v3.run.json")
    quiet <-
        runIO
            (maybe (fail "the golden report is no object") pure (withoutFindings found))
    unfinished <-
        runIO (maybe (fail "the golden report is no object") pure (cutShort found))

    let fullRun out bug twin = runOf out (tenPairs [bug, bug, bug] [twin, twin, twin])
        tenPairs bug twin = [(pair, bug, twin) | pair <- tenNames]
        pilot = runOf "out" [("p0", [found], [quiet])]
        judging files args = inTree files $ \root -> harnessEval root (report "cases" "out" <> args)

    describe "report" $ do
        it
            "passes a full run that found the bugs, exits 0 and keeps the page in the run's folder"
            $ inTree (tenCases <> fullRun "out" found quiet)
            $ \root -> do
                (code, out, err) <- harnessEval root (report "cases" "out")

                (code, err) `shouldBe` (ExitSuccess, "")
                out
                    `holds` [ "# PASS: found 30 of 30, false alarms 0 of 30\n"
                            , "| `p0` | 3 of 3 | 0 of 3 |"
                            , "`p0/bug/1`, `Blocker`, `inline`, `src/Api.hs`, a hit:\n\n```\nthe limiter resets on restart\n"
                            ]
                kept <- readFile (root </> "out/report.md")
                kept `shouldBe` out

        it "fails a full run that found nothing, and still exits 0" $ do
            (code, out, err) <- judging (tenCases <> fullRun "out" quiet quiet) []

            (code, take 1 (lines out), err)
                `shouldBe` (ExitSuccess, ["# FAIL: found 0 of 30, false alarms 0 of 30"], "")

        it "gives a run with missing trials no verdict, exits 3 and keeps its files" $
            inTree (caseOn "p0" : pilot) $ \root -> do
                (code, out, err) <- harnessEval root (report "cases" "out")

                (code, err) `shouldBe` (ExitFailure 3, "")
                out
                    `holds` [ "# NO VERDICT: found 1 of 3 (2 not counted), false alarms 0 of 3 (2 not counted)\n"
                            , "Tokens: 20 input"
                            , "Cost: $0.50"
                            , "- `p0/bug/2`: lost, it left no result\n"
                            ]
                kept <- traverse (doesFileExist . (root </>)) ["out/run.json", "out/report.md"]
                kept `shouldBe` [True, True]

        it "shows what an unfinished review posted, and never counts it as found" $ do
            (code, out, err) <-
                judging (caseOn "p0" : runOf "out" [("p0", [unfinished], [quiet])]) []

            (code, err) `shouldBe` (ExitFailure 3, "")
            out
                `holds` [ "# NO VERDICT: found 0 of 3 (1 unfinished, 2 not counted)"
                        , "- `p0/bug/1`: `not terminal`\n"
                        , "`p0/bug/1`, `Blocker`, `inline`, `src/Api.hs`, not counted, unfinished:\n\n```\nthe limiter resets on restart\n"
                        ]

        it "says beside an earlier run which side is worse" $
            inTree (tenCases <> fullRun "before" found quiet <> fullRun "out" quiet quiet) $ \root -> do
                (before, _, _) <- harnessEval root (report "cases" "before")
                before `shouldBe` ExitSuccess

                (code, out, err) <-
                    harnessEval root (report "cases" "out" <> ["--against", "before"])

                (code, err) `shouldBe` (ExitSuccess, "")
                out
                    `holds` [ "# FAIL: "
                            , "Bugs found: **significantly worse** than the earlier run."
                            , "Twins left quiet: no change seen."
                            ]
                out `shouldNotSatisfy` isInfixOf "Warning"

        it "warns beside an earlier run when one trial of it ran again on a later day" $ do
            let lateTrial = trialOn "2026-12-30" "before" "p0" "bug" (2, found)
            inTree
                (caseOn "p0" : pilot <> runOf "before" [("p0", [found], [quiet])] <> lateTrial)
                $ \root -> do
                    _ <- harnessEval root (report "cases" "before")

                    (_, out, err) <-
                        harnessEval root (report "cases" "out" <> ["--against", "before"])

                    err `shouldBe` ""
                    out
                        `holds` [ "on 2026-12-29 and 2026-12-30 (UTC)"
                                , "Warning: the trials of both runs are not known to be all of one day."
                                ]

        it
            "refuses an earlier run of other pairs on its page, and keeps its own exit code"
            $ inTree (tenCases <> fullRun "out" found quiet <> otherRun quiet)
            $ \root -> do
                _ <- harnessEval root (report "other" "before")

                (code, out, err) <-
                    harnessEval root (report "cases" "out" <> ["--against", "before"])

                (code, err) `shouldBe` (ExitSuccess, "")
                out `holds` ["# PASS: ", "Bugs found: not compared: "]

        describe "exits 1, names the path and writes nothing" $ do
            let broken named files args = inTree files $ \root -> do
                    (code, out, err) <- harnessEval root (report "cases" "out" <> args)
                    (code, out) `shouldBe` (ExitFailure 1, "")
                    err `shouldSatisfy` (named `isInfixOf`)
                    written <- doesFileExist (root </> "out/run.json")
                    written `shouldBe` False
            it "when there is no run" $ broken "out/meta.json" [caseOn "p0"] []
            it "when the run holds a pair that the cases do not" $
                broken
                    "out: no case in cases for its folder p00\n"
                    (caseOn "p0" : pilot <> trialIn "out" "p00" "bug" (1, found))
                    []
            it "when a review is no report" $
                broken
                    "out/p0/twin/2/review.json"
                    (caseOn "p0" : pilot <> trialIn "out" "p0" "twin" (2, "{}"))
                    []
            it "when the earlier run was never judged" $
                broken
                    "before/run.json"
                    (caseOn "p0" : pilot <> [metaIn "before"])
                    ["--against", "before"]

        it "exits 2 on bad usage" $ do
            (code, out, err) <- judging [] []
            (code, out, err) `shouldBe` (ExitFailure 2, "", "cases: no such folder\n")
            (noRun, _, _) <-
                inTree [caseOn "p0"] $ \root -> harnessEval root ["reviews", "report", "--cases", "cases"]
            noRun `shouldBe` ExitFailure 2

    describe "check" $ do
        let checking files = inTree files $ \root -> harnessEval root ["reviews", "check", "cases"]

        it "exits 0 when each pair's words know its two sentences apart" $ do
            result <- checking tenCases
            result `shouldBe` (ExitSuccess, "cases checked: 10\n", "")

        it "exits 1 and names the pair whose words miss its hit" $ do
            result <-
                checking [caseOn "p0", caseWith "p1" "The count is lost." offTopicText]
            result `shouldBe` (ExitFailure 1, "", "p1: hit has none of the words\n")

        it "exits 1 and names the pair whose words are in its off-topic sentence" $ do
            result <-
                checking [caseOn "p0", caseWith "p1" hitText "A name in restart is unclear."]
            result `shouldBe` (ExitFailure 1, "", "p1: offTopic has one of the words\n")

    describe "trials" $
        it "prints each trial of a full run as JSON" $ do
            result <- inTree [caseOn "p0"] $ \root -> harnessEval root ["reviews", "trials", "cases"]
            result
                `shouldBe` ( ExitSuccess
                           , "[{\"case\":\"p0\",\"side\":\"bug\",\"trial\":\"1\"}\
                             \,{\"case\":\"p0\",\"side\":\"bug\",\"trial\":\"2\"}\
                             \,{\"case\":\"p0\",\"side\":\"bug\",\"trial\":\"3\"}\
                             \,{\"case\":\"p0\",\"side\":\"twin\",\"trial\":\"1\"}\
                             \,{\"case\":\"p0\",\"side\":\"twin\",\"trial\":\"2\"}\
                             \,{\"case\":\"p0\",\"side\":\"twin\",\"trial\":\"3\"}]\n"
                           , ""
                           )

-- | The arguments that judge the run in this folder on these cases.
report :: FilePath -> FilePath -> [String]
report cases run = ["reviews", "report", "--cases", cases, "--run", run]

tenNames :: [FilePath]
tenNames = ["p" <> show n | n <- [0 .. 9 :: Int]]

tenCases :: [(FilePath, Text)]
tenCases = map caseOn tenNames

-- | A pair whose bug the golden report names.
caseOn :: FilePath -> (FilePath, Text)
caseOn name = caseWith name hitText offTopicText

-- | A pair of the word "restart", with these sentences as its hit and as its off-topic one.
caseWith :: FilePath -> Text -> Text -> (FilePath, Text)
caseWith name hit offTopic =
    ( "cases" </> name </> "case.json"
    , "{\"files\":[\"src/Api.hs\"],\"words\":[\"restart\"],\"hit\":\""
        <> hit
        <> "\",\"offTopic\":\""
        <> offTopic
        <> "\"}"
    )

hitText, offTopicText :: Text
hitText = "The limiter forgets its count on a restart."
offTopicText = "A name is unclear."

-- | One pair of another suite and a run of it in @before@.
otherRun :: Text -> [(FilePath, Text)]
otherRun review =
    ("other/q/case.json", snd (caseOn "q"))
        : runOf "before" [("q", [review], [review])]

-- | A run in this folder: by pair, the reviews of its bug and of its twin.
runOf :: FilePath -> [(FilePath, [Text], [Text])] -> [(FilePath, Text)]
runOf out pairs = metaIn out : foldMap ofPair pairs
  where
    ofPair (pair, bug, twin) = side pair "bug" bug <> side pair "twin" twin
    side pair name = foldMap (trialIn out pair name) . zip [1 ..]

metaIn :: FilePath -> (FilePath, Text)
metaIn out =
    ( out </> "meta.json"
    , "{\"mainCommit\":\""
        <> Text.replicate 40 "a"
        <> "\",\"casesTree\":\""
        <> Text.replicate 40 "d"
        <> "\",\"model\":\"deepseek-flash\",\"client\":\"1.2.3\"}"
    )

trialIn :: FilePath -> FilePath -> FilePath -> (Int, Text) -> [(FilePath, Text)]
trialIn = trialOn "2026-12-29"

-- | A trial of this day.
trialOn ::
    Text -> FilePath -> FilePath -> FilePath -> (Int, Text) -> [(FilePath, Text)]
trialOn day out pair side (trial, review) =
    [ (folder </> "review.json", review)
    ,
        ( folder </> "trial.json"
        , "{\"day\":\""
            <> day
            <> "\",\"input\":10,\"cacheRead\":7,\"cacheWrite\":2,\"output\":5,\"cost\":0.25,\"lookedAt\":[]}"
        )
    ]
  where
    folder = out </> pair </> side </> show trial

-- | The same report, had the review found nothing, so with a verdict of mergeable.
withoutFindings :: Text -> Maybe Text
withoutFindings =
    edited [("findings", Array mempty), ("verdict", String "mergeable")]

-- | The same report, had the review stopped before its end.
cutShort :: Text -> Maybe Text
cutShort =
    edited
        [ ("verdict", String "incomplete")
        , ("shortfalls", toJSON [object ["kind" .= String "not_terminal"]])
        ]

-- | The report with these keys in place of its own.
edited :: [(KeyMap.Key, Value)] -> Text -> Maybe Text
edited changes =
    fmap (decodeUtf8 . Lazy.toStrict . encode . (KeyMap.fromList changes <>))
        . decodeStrict @Object
        . encodeUtf8

holds :: String -> [String] -> Expectation
holds text = traverse_ (\part -> text `shouldSatisfy` isInfixOf part)
