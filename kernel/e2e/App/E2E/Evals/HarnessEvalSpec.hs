-- | The built @harness-eval@ (@$HARNESS_EVAL_BIN@) on made-up counts and cases.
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

    it "compares a run with the baseline and exits 0" $ do
        result <- reportOn [now 1, baseline 6] []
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
        result <- reportOn [now 1, baseline 6, start 6] ["--start", "start.json"]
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
        result <- reportOn [now 1] []
        result
            `shouldBe` ( ExitFailure 3
                       , unlines
                            [ "model: claude-haiku-5-5, client 2.1.357 (baseline: none)"
                            , "cannot compare: there is no baseline yet"
                            ]
                       , ""
                       )

    it "saves a run that a later one is compared with" $
        inTree [now 4] $ \root -> do
            saved <- harnessEval root (against "baseline.json" <> ["--save"])
            saved `shouldBe` (ExitSuccess, "saved baseline.json\n", "")

            (code, out, err) <- harnessEval root (against "baseline.json")
            (code, take 2 (lines out), err)
                `shouldBe` (ExitSuccess, [sameModel, "moved: none"], "")

    it "saves over an old baseline, in UTF-8 and with no other file left" $
        inTree [("out/run.json", document 'a' "sp\233cial" 4 0), baseline 6] $ \root -> do
            _ <- harnessEval root (against "baseline.json" <> ["--save"])
            saved <- ByteString.readFile (root </> "baseline.json")
            saved
                `shouldSatisfy` ByteString.isInfixOf (encodeUtf8 "\"id\":\"sp\233cial\",\"pass\":4")
            files <- listDirectory root
            length files `shouldBe` 2

    it "refuses to save a run with too many errors, and keeps the old baseline" $
        inTree [("out/run.json", document 'a' "spawn" 5 1), baseline 6] $ \root -> do
            before <- ByteString.readFile (root </> "baseline.json")
            result <- harnessEval root (against "baseline.json" <> ["--save"])
            result
                `shouldBe` ( ExitFailure 3
                           , "not saved: 1 of 6 trials of this run ended in an error, more than 1 in 10\n"
                           , ""
                           )
            after <- ByteString.readFile (root </> "baseline.json")
            after `shouldBe` before

    describe "exits 1 and names the path" $ do
        let broken file files args = inTree files $ \root -> do
                (code, out, err) <- harnessEval root args
                (code, out) `shouldBe` (ExitFailure 1, "")
                err `shouldSatisfy` (file `isInfixOf`)
        it "when there is no run" $
            broken "out/run.json" [baseline 6] (against "baseline.json")
        it "when there is no run of the branch's start" $
            broken
                "start.json"
                [now 1, baseline 6]
                (against "baseline.json" <> ["--start", "start.json"])
        it "when the baseline is no run" $
            broken
                "baseline.json"
                [now 1, ("baseline.json", "{}")]
                (against "baseline.json")
        it "when the baseline's folder is not there to save in" $
            broken "none: " [now 1] (against "none/baseline.json" <> ["--save"])

    describe "exits 2 on bad usage" $ do
        let misused named args = inTree [now 1, baseline 6, start 6] $ \root -> do
                (code, out, err) <- harnessEval root args
                (code, out) `shouldBe` (ExitFailure 2, "")
                err `shouldSatisfy` (named `isInfixOf`)
        it "of an unknown flag" $
            misused "--nope" (against "baseline.json" <> ["--nope"])
        it "of --save beside --start" $
            misused
                "--start"
                (against "baseline.json" <> ["--save", "--start", "start.json"])
        it "of a suite that is not the run's" $
            misused "the run is of first" (reportOf "evals/other" "baseline.json")

    describe "check" $ do
        let checking files =
                inTree files $ \root -> harnessEval root ["check", "evals/first"]
            right = ("evals/first/spawn/case.json", caseOn "state brief" "state answer")

        it "exits 0 when each case grades its acts as it lists them" $ do
            result <- checking [right, ("evals/first/seed.sh", "")]
            result `shouldBe` (ExitSuccess, "cases checked: 1\n", "")

        it "exits 1 and names each case that is wrong or refused" $ do
            result <-
                checking
                    [ right
                    , ("evals/first/both/case.json", caseOn "state next" "state next --notes n")
                    , ("evals/first/typo/case.json", caseOn "state next" "state next > a.md")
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

-- | A case that takes one command for right and one for wrong.
caseOn :: Text -> Text -> Text
caseOn right wrong =
    "{\"accept\":[{\"run\":\""
        <> right
        <> "\"}],\"bad\":[{\"run\":\""
        <> wrong
        <> "\"}]}"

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

-- | A run whose one case passed this many of 6 trials: the one to judge.
now :: Int -> (FilePath, Text)
now pass = ("out/run.json", document 'a' "spawn" pass 0)

-- | The same, on main.
baseline :: Int -> (FilePath, Text)
baseline pass = ("baseline.json", document 'b' "spawn" pass 0)

-- | The same, at the branch's start.
start :: Int -> (FilePath, Text)
start pass = ("start.json", document 'c' "spawn" pass 0)

-- | A run of 6 trials of one case, by its commit's digit, its passes and its errors.
document :: Char -> Text -> Int -> Int -> Text
document digit name pass broke =
    Text.unlines
        [ "{\"suite\":\"first\","
        , "\"mainCommit\":\"" <> Text.replicate 40 (Text.singleton digit) <> "\","
        , "\"model\":\"claude-haiku-5-5\",\"client\":\"2.1.357\","
        , "\"casesTree\":\"" <> Text.replicate 40 "d" <> "\",\"graderVersion\":1,"
        , "\"cases\":[{\"id\":\"" <> name <> "\","
        , "\"pass\":" <> tshow pass <> ","
        , "\"fail\":" <> tshow (6 - pass - broke) <> ","
        , "\"error\":" <> tshow broke <> "}],"
        , "\"tokens\":{\"input\":12,\"cacheRead\":7,\"cacheWrite\":2,\"output\":3}}"
        ]

-- | The first line of a report on two runs of 'document'.
sameModel :: String
sameModel =
    "model: claude-haiku-5-5, client 2.1.357 (baseline: claude-haiku-5-5, client 2.1.357)"
