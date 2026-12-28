-- | The built @harness-eval@ (@$HARNESS_EVAL_BIN@) on made-up runs and cases.
module App.E2E.Evals.HarnessEvalSpec (spec) where

import App.E2E.Effects.TempRepo (writeIn)
import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.List (isInfixOf)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Shared.Stored.Words (tshow)
import System.Directory (listDirectory)
import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "harness-eval" $ do
    bin <- runIO (getEnv "HARNESS_EVAL_BIN")
    -- In a locale of ASCII, as in a sandbox: the files are UTF-8 all the same.
    let harnessEval root args =
            readCreateProcessWithExitCode
                (proc bin args) {cwd = Just root, env = Just [("LC_ALL", "C")]}
                ""
        reportOn files args =
            inTree files $ \root -> harnessEval root (against "baseline.json" <> args)

        savedOf files = inTree files $ \root -> do
            result <- harnessEval root (against "baseline.json" <> ["--save"])
            result `shouldBe` (ExitSuccess, "saved baseline.json\n", "")
            ByteString.readFile (root </> "baseline.json")
        sixTimes = "\"input\":72,\"cacheRead\":42,\"cacheWrite\":12,\"output\":30"

    it "compares a run with the baseline and exits 0" $ do
        result <- reportOn (baseline 6 : now 1) []
        result
            `shouldBe` ( ExitSuccess
                       , unlines
                            [ sameModel
                            , "moved:"
                            , "  spawn  6/6 to 1/6  out/spawn"
                            , "passes: 6 of 6 to 1 of 6, 83 points down"
                            , "significant change: worse than the baseline of bbbbbbb on these cases"
                            ]
                       , ""
                       )

    it "confirms a change that the run of the branch's start shows too" $ do
        result <- reportOn (baseline 6 : start 6 : now 1) ["--start", "start.json"]
        result
            `shouldBe` ( ExitSuccess
                       , unlines
                            [ sameModel
                            , "moved:"
                            , "  spawn  6/6 to 1/6  out/spawn"
                            , "passes: 6 of 6 to 1 of 6, 83 points down"
                            , "against the branch's start ccccccc:"
                            , "moved:"
                            , "  spawn  6/6 to 1/6  out/spawn"
                            , "passes: 6 of 6 to 1 of 6, 83 points down"
                            , "confirmed: worse than the baseline of bbbbbbb and the branch's start ccccccc on these cases"
                            ]
                       , ""
                       )

    it "cannot compare without a baseline file, and exits 3" $ do
        result <- reportOn (now 1) []
        result
            `shouldBe` ( ExitFailure 3
                       , unlines
                            [ "model: claude-haiku-5-5, client 2.1.357 (baseline: none)"
                            , "cannot compare: there is no baseline yet"
                            ]
                       , ""
                       )

    it "saves a run that a later one is compared with" $
        inTree (now 4) $ \root -> do
            saved <- harnessEval root (against "baseline.json" <> ["--save"])
            saved `shouldBe` (ExitSuccess, "saved baseline.json\n", "")

            (code, out, err) <- harnessEval root (against "baseline.json")
            (code, take 2 (lines out), err)
                `shouldBe` (ExitSuccess, [sameModel, "moved: none"], "")

    it "names the suite by its folder, however the path to it is typed" $
        inTree (now 4) $ \root -> do
            saved <-
                harnessEval
                    (root </> "evals/first")
                    [ "report"
                    , "--suite"
                    , "."
                    , "--run"
                    , "../../out"
                    , "--baseline"
                    , "../../baseline.json"
                    , "--save"
                    ]
            saved `shouldBe` (ExitSuccess, "saved ../../baseline.json\n", "")

            (code, out, err) <- harnessEval root (against "baseline.json")
            (code, take 2 (lines out), err)
                `shouldBe` (ExitSuccess, [sameModel, "moved: none"], "")

    it "saves over an old baseline, in UTF-8 and with no other file left" $
        inTree (baseline 6 : runOf [("spawn", trialsOn "2.1.357-\233" 4 0)]) $ \root -> do
            _ <- harnessEval root (against "baseline.json" <> ["--save"])
            saved <- ByteString.readFile (root </> "baseline.json")
            saved
                `shouldSatisfy` ByteString.isInfixOf (encodeUtf8 "\"client\":\"2.1.357-\233\"")
            files <- listDirectory root
            length files `shouldBe` 3

    it "refuses to save a run with too many errors, and keeps the old baseline" $
        inTree (baseline 6 : runOf [("spawn", trialsOn "2.1.357" 5 1)]) $ \root -> do
            before <- ByteString.readFile (root </> "baseline.json")
            result <- harnessEval root (against "baseline.json" <> ["--save"])
            result
                `shouldBe` ( ExitFailure 3
                           , "not saved: 1 of 6 trials of this run ended in an error, more than 1 in 10\n"
                           , ""
                           )
            after <- ByteString.readFile (root </> "baseline.json")
            after `shouldBe` before

    it "saves the tokens of all turns, summed" $
        savedOf (now 4) >>= (`shouldSatisfy` ByteString.isInfixOf sixTimes)

    it "grades each trial by its own ids" $ do
        let resumed trial run typed =
                turnOf trial run "2.1.357" ("state init --notes n --resume " <> typed)
            resumeCase = caseOn "resume" "state init --resume {run}" "state init --resume"
        saved <-
            savedOf $
                [resumeCase, meta]
                    <> foldMap
                        (inCase "resume")
                        [ resumed 1 "1a2b3c4d" "1a2b3c4d"
                        , resumed 2 "5e6f7a8b" "5e6f7a8b"
                        , resumed 3 "5e6f7a8b" "9c0d1e2f"
                        ]
        saved
            `shouldSatisfy` ByteString.isInfixOf "\"id\":\"resume\",\"pass\":2,\"fail\":1,\"error\":0"

    it "exits 3 when every trial ended in an error" $ do
        result <-
            reportOn (baseline 6 : runOf [("spawn", foldMap brokenTrial [1 .. 6])]) []
        result
            `shouldBe` ( ExitFailure 3
                       , "cannot compare: 6 of 6 trials of this run ended in an error, more than 1 in 10\n"
                       , ""
                       )

    describe "exits 1 and names the path" $ do
        let broken file files args = inTree files $ \root -> do
                (code, out, err) <- harnessEval root args
                (code, out) `shouldBe` (ExitFailure 1, "")
                err `shouldSatisfy` (file `isInfixOf`)
        it "when there is no run" $
            broken "out/meta.json" [baseline 6, spawnCase] (against "baseline.json")
        it "when a case has no trial" $
            broken
                "out: case \"spawn\" has no trial"
                [spawnCase, meta]
                (against "baseline.json")
        it "when a turn has no ids" $
            broken
                "out/spawn/1/act.ids.json"
                [spawnCase, meta, ("out/spawn/1/act.jsonl", "")]
                (against "baseline.json")
        it "when the ids lack one that the case names" $
            broken
                "out/spawn/1: accept[0]"
                ( caseOn "spawn" "state init --resume {child}" "state next"
                    : meta
                    : inCase "spawn" (turnOf 1 "1a2b3c4d" "2.1.357" "state next")
                )
                (against "baseline.json")
        it "when there is no run of the branch's start" $
            broken
                "start.json"
                (baseline 6 : now 1)
                (against "baseline.json" <> ["--start", "start.json"])
        it "when the baseline is no run" $
            broken
                "baseline.json"
                (("baseline.json", "{}") : now 1)
                (against "baseline.json")
        it "when the baseline's folder is not there to save in" $
            broken "none: " (now 1) (against "none/baseline.json" <> ["--save"])

    describe "exits 2 on bad usage" $ do
        let misused named args = inTree (baseline 6 : start 6 : now 1) $ \root -> do
                (code, out, err) <- harnessEval root args
                (code, out) `shouldBe` (ExitFailure 2, "")
                err `shouldSatisfy` (named `isInfixOf`)
        it "of an unknown flag" $
            misused "--nope" (against "baseline.json" <> ["--nope"])
        it "of --save beside --start" $
            misused
                "--start"
                (against "baseline.json" <> ["--save", "--start", "start.json"])
        it "of a suite that is not there" $
            misused "evals/other: no such folder" (reportOf "evals/other" "baseline.json")
        it "of a suite whose folder has no name" $
            misused "/: a suite needs a folder with a name" (reportOf "/" "baseline.json")

    describe "check" $ do
        let checking files =
                inTree files $ \root -> harnessEval root ["check", "evals/first"]

        it "exits 0 when each case grades its acts as it lists them" $ do
            result <- checking [spawnCase, ("evals/first/seed.sh", "")]
            result `shouldBe` (ExitSuccess, "cases checked: 1\n", "")

        it "exits 1 and names each case that is wrong or refused" $ do
            result <-
                checking
                    [ spawnCase
                    , caseOn "both" "state next" "state next --notes n"
                    , caseOn "typo" "state next" "state next > a.md"
                    ]
            result
                `shouldBe` ( ExitFailure 1
                           , ""
                           , unlines
                                [ "both: bad[0] is graded right, as an act under accept matches it too"
                                , "typo: bad[0]: no command can match it: it holds a redirect"
                                ]
                           )

        it "exits 2 when there is no such folder, no case in it, or no folder named" $ do
            missing <- checking []
            missing `shouldBe` (ExitFailure 2, "", "evals/first: no such folder\n")
            empty <- checking [("evals/first/seed.sh", "")]
            empty `shouldBe` (ExitFailure 2, "", "evals/first: it holds no case\n")
            (unnamed, _, _) <- inTree [] $ \root -> harnessEval root ["check"]
            unnamed `shouldBe` ExitFailure 2

-- | The suite's case of this name, which takes one command for right and one for wrong.
caseOn :: FilePath -> Text -> Text -> (FilePath, Text)
caseOn name right wrong =
    ( "evals/first" </> name </> "case.json"
    , "{\"accept\":[{\"run\":\""
        <> right
        <> "\"}],\"bad\":[{\"run\":\""
        <> wrong
        <> "\"}]}"
    )

-- | The arguments that compare the run in @out@ with this baseline.
against :: FilePath -> [String]
against = reportOf "evals/first/"

reportOf :: FilePath -> FilePath -> [String]
reportOf suite file =
    ["report", "--suite", suite, "--run", "out", "--baseline", file]

-- | The action on a temp directory holding these files, by path and content.
inTree :: [(FilePath, Text)] -> (FilePath -> IO a) -> IO a
inTree files act = withSystemTempDirectory "harness-eval-e2e" $ \root ->
    traverse_ (writeIn root) files *> act root

-- | A run whose one case passed this many of 6 trials, and that case: the one to judge.
now :: Int -> [(FilePath, Text)]
now pass = runOf [("spawn", trialsOn "2.1.357" pass 0)]

-- | The run folder of these trials by case, each judged as 'spawnCase' is.
runOf :: [(FilePath, [(FilePath, Text)])] -> [(FilePath, Text)]
runOf cases = spawnCase : meta : foldMap (uncurry inCase) cases

spawnCase :: (FilePath, Text)
spawnCase = caseOn "spawn" "state brief" "state answer"

meta :: (FilePath, Text)
meta =
    ( "out/meta.json"
    , "{\"mainCommit\":\""
        <> Text.replicate 40 "a"
        <> "\",\"casesTree\":\""
        <> Text.replicate 40 "d"
        <> "\"}"
    )

inCase :: FilePath -> [(FilePath, Text)] -> [(FilePath, Text)]
inCase name files = [("out" </> name </> path, content) | (path, content) <- files]

-- | Six trials on this client, the first of them right and the last of them broken.
trialsOn :: Text -> Int -> Int -> [(FilePath, Text)]
trialsOn client pass broke = foldMap trialAt [1 .. 6]
  where
    trialAt trial
        | trial <= pass = took trial "state brief"
        | trial <= 6 - broke = took trial "state answer"
        | otherwise = brokenTrial trial
    took trial = turnOf trial "1a2b3c4d" client

-- | As the runner leaves a trial that the service failed: a part of a turn, for a person.
brokenTrial :: Int -> [(FilePath, Text)]
brokenTrial trial = [(show trial </> "act.part", "")]

-- | A trial in the world of this run, whose agent made one call on this client.
turnOf :: Int -> Text -> Text -> Text -> [(FilePath, Text)]
turnOf trial run client typed =
    [
        ( show trial </> "act.ids.json"
        , "{\"cwd\":\"/w/repo\",\"run\":\"" <> run <> "\"}"
        )
    ,
        ( show trial </> "act.jsonl"
        , Text.unlines
            [ "{\"type\":\"system\",\"subtype\":\"init\",\"model\":\"claude-haiku-5-5\",\"claude_code_version\":\""
                <> client
                <> "\"}"
            , "{\"type\":\"assistant\",\"parent_tool_use_id\":null,\"message\":{\"id\":\"m1\",\"usage\":{\"input_tokens\":3,\"cache_read_input_tokens\":7,\"cache_creation_input_tokens\":2},\"content\":[{\"type\":\"tool_use\",\"name\":\"Bash\",\"input\":{\"command\":\""
                <> typed
                <> "\"}}]}}"
            , "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"usage\":{\"output_tokens\":5}}"
            ]
        )
    ]

-- | The same, on main.
baseline :: Int -> (FilePath, Text)
baseline pass = ("baseline.json", document 'b' pass)

-- | The same, at the branch's start.
start :: Int -> (FilePath, Text)
start pass = ("start.json", document 'c' pass)

-- | A run of 6 trials of one case, by its commit's digit and its passes.
document :: Char -> Int -> Text
document digit pass =
    Text.unlines
        [ "{\"suite\":\"first\","
        , "\"mainCommit\":\"" <> Text.replicate 40 (Text.singleton digit) <> "\","
        , "\"model\":\"claude-haiku-5-5\",\"client\":\"2.1.357\","
        , "\"casesTree\":\"" <> Text.replicate 40 "d" <> "\",\"graderVersion\":1,"
        , "\"cases\":[{\"id\":\"spawn\","
        , "\"pass\":" <> tshow pass <> ","
        , "\"fail\":" <> tshow (6 - pass) <> ","
        , "\"error\":0}],"
        , "\"tokens\":{\"input\":12,\"cacheRead\":7,\"cacheWrite\":2,\"output\":3}}"
        ]

-- | The first line of a report on two runs of 'document'.
sameModel :: String
sameModel =
    "model: claude-haiku-5-5, client 2.1.357 (baseline: claude-haiku-5-5, client 2.1.357)"
