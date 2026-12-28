module Processes.Evals.View.ReportSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (AgentRole (..))
import Engine.Run.Stored.Span (ModelId (..))
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Numeric.Natural (Natural)
import Processes.Evals.Api (
    CaseCounts (..),
    CaseId (..),
    CaseResult (..),
    ClientVersion (..),
    GraderVersion (..),
    Outcome (..),
    Run (..),
    Runs (..),
    SuiteName (..),
    Tally (..),
    Tokens (..),
    TreeId (..),
    outcome,
    report,
 )
import Processes.Evals.Testlib.RunGen (genRerun, genRun)
import Shared.Show (tshow)
import Shared.Stored.StepArtifact (Sha (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "report" $ do
    it "says a suite got worse, the case that moved most first" $
        firstCalls [("ci", 3), ("done", 6), ("resume", 1), ("spawn", 0)]
            `against` [baseline [("ci", 2), ("done", 6), ("resume", 5), ("spawn", 6)]]
            `shouldBe` [ sameModel
                       , "moved:"
                       , "  spawn   6/6 to 0/6  /tmp/run/spawn"
                       , "  resume  5/6 to 1/6  /tmp/run/resume"
                       , "  ci      2/6 to 3/6  /tmp/run/ci"
                       , "passes: 19 of 24 to 10 of 24, 38 points down"
                       , "significant change: worse than the baseline of 1a2b3c4 on these cases"
                       ]

    it "lists a loss and an equal gain as moved, though no change is significant" $
        firstCalls [("spawn", 0), ("stopped", 6)]
            `against` [baseline [("spawn", 6), ("stopped", 0)]]
            `shouldBe` [ sameModel
                       , "moved:"
                       , "  spawn    6/6 to 0/6  /tmp/run/spawn"
                       , "  stopped  0/6 to 6/6  /tmp/run/stopped"
                       , "passes: 6 of 12 to 6 of 12, 0 points"
                       , "no significant change seen: 6 to 6 of 12, 0 points, give or take 40; a loss in a few cases can hide"
                       ]

    it "gives the size and the margin of a change that is not significant" $
        lastOf
            ( thirty (replicate 19 4 <> replicate 11 5)
                `against` [asBaseline (thirty (replicate 8 4 <> replicate 22 5))]
            )
            `shouldBe` "no significant change seen: 142 to 131 of 180, 6 points down, give or take 10; a loss in a few cases can hide"

    it "says when no case moved" $
        firstCalls [("spawn", 4)] `against` [baseline [("spawn", 4)]]
            `shouldBe` [ sameModel
                       , "moved: none"
                       , "passes: 4 of 6 to 4 of 6, 0 points"
                       , "no significant change seen: 4 to 4 of 6, 0 points, give or take 57; a loss in a few cases can hide"
                       ]

    it "counts only the cases graded on both sides, and names the others" $
        ofCases [("broke", calls 0 0 1), ("done", calls 5 5 0), ("spawn", calls 4 1 0)]
            `against` [ asBaseline $
                            ofCases [("broke", calls 6 0 0), ("done", calls 3 3 0), ("spawn", calls 3 3 0)]
                      ]
            `shouldBe` [ sameModel
                       , "moved:"
                       , "  spawn  3/6 to 4/5  /tmp/run/spawn"
                       , "not compared, as every trial of a side ended in an error: broke"
                       , "passes: 6 of 12 to 9 of 15, 10 points up"
                       , "no significant change seen: 6 of 12 to 9 of 15, 10 points up, give or take 38; a loss in a few cases can hide"
                       ]

    it "gives no points when no case was graded on both sides" $
        ofCases [("done", calls 9 0 0), ("spawn", calls 0 0 1)]
            `against` [asBaseline (ofCases [("done", calls 0 0 1), ("spawn", calls 9 0 0)])]
            `shouldBe` [ sameModel
                       , "moved: none"
                       , "not compared, as every trial of a side ended in an error: done, spawn"
                       , "passes: no case was graded on both sides"
                       , "no significant change seen: no case was graded on both sides"
                       ]

    describe "of a pair suite" $ do
        let blockers = Pair (AgentRole "blockers-reviewer")
            regressions = Pair (AgentRole "regressions-reviewer")
            good role = role (Tally 6 0) (Tally 5 1) (CaseCounts 5 1 0)
            silent role = role (Tally 0 6) (Tally 6 0) (CaseCounts 0 6 0)
            before =
                ofCases
                    [("n1", good blockers), ("n2", good regressions), ("r9", good blockers)]
            after =
                ofCases
                    [("n1", silent blockers), ("n2", good regressions), ("r9", silent blockers)]
            withBaseline =
                [ sameModel
                , "moved:"
                , "  n1  5/6 to 0/6  /tmp/run/n1"
                , "  r9  5/6 to 0/6  /tmp/run/r9"
                , "blockers-reviewer: found 12/12 to 0/12, quiet 10/12 to 12/12"
                , "regressions-reviewer: found 6/6 to 6/6, quiet 5/6 to 5/6"
                , "passes: 15 of 18 to 5 of 18, 56 points down"
                ]

        it "sums what each role found and stayed quiet on" $
            after `against` [asBaseline before]
                `shouldBe` withBaseline
                    <> ["significant change: worse than the baseline of 1a2b3c4 on these cases"]

        it "leaves a turn that never ended on one side out of its role's rate" $
            roleLinesOf
                ( ofCases [("n1", blockers (Tally 0 1) (Tally 6 0) (CaseCounts 0 6 0))]
                    `against` [ asBaseline $
                                    ofCases [("n1", blockers (Tally 0 0) (Tally 3 3) (CaseCounts 0 6 0))]
                              ]
                )
                `shouldBe` ["blockers-reviewer: found not compared, quiet 3/6 to 6/6"]

        it "shows both comparisons when the start confirms the change" $
            after `against` [asBaseline before, asStart before]
                `shouldBe` withBaseline
                    <> ["against the branch's start 5e6f7a8:"]
                    <> drop 1 withBaseline
                    <> [ "confirmed: worse than the baseline of 1a2b3c4 and the branch's start 5e6f7a8 on these cases"
                       ]

    describe "of a change the branch's start does not confirm" $ do
        let now = firstCalls [("done", 3), ("spawn", 3)]
            higher = firstCalls [("done", 6), ("spawn", 6)]
            lower = firstCalls [("done", 0), ("spawn", 0)]
            notConfirmed =
                "not confirmed: worse than the baseline of 1a2b3c4, not confirmed against the branch's start 5e6f7a8"
            withBaseline =
                [ sameModel
                , "moved:"
                , "  done   6/6 to 3/6  /tmp/run/done"
                , "  spawn  6/6 to 3/6  /tmp/run/spawn"
                , "passes: 12 of 12 to 6 of 12, 50 points down"
                ]

        it "shows both comparisons when the start shows no change" $
            now `against` [asBaseline higher, asStart now]
                `shouldBe` withBaseline
                    <> [ "against the branch's start 5e6f7a8:"
                       , "moved: none"
                       , "passes: 6 of 12 to 6 of 12, 0 points"
                       , notConfirmed
                       ]

        it "shows both comparisons when the start shows the opposite" $
            now `against` [asBaseline higher, asStart lower]
                `shouldBe` withBaseline
                    <> [ "against the branch's start 5e6f7a8:"
                       , "moved:"
                       , "  done   0/6 to 3/6  /tmp/run/done"
                       , "  spawn  0/6 to 3/6  /tmp/run/spawn"
                       , "passes: 0 of 12 to 6 of 12, 50 points up"
                       , notConfirmed
                       ]

        it "says why when the start cannot be compared" $
            now `against` [asBaseline higher, asStart higher {casesTree = TreeId "other"}]
                `shouldBe` withBaseline
                    <> [ notConfirmed
                            <> ", cannot compare: the cases are not those of the branch's start"
                       ]

    describe "of runs that cannot be compared" $ do
        let run = firstCalls [("spawn", 6)]
            broken = ofCases [("spawn", calls 5 0 1)]

        it "says that there is no baseline yet" $
            run `against` []
                `shouldBe` [ "model: claude-haiku-5-5, client 2.1.357 (baseline: none)"
                           , "cannot compare: there is no baseline yet"
                           ]

        it "names what differs or broke" $
            map
                (\(now, before) -> lastOf (now `against` [asBaseline before]))
                [ (run, run {casesTree = TreeId "other"})
                , (run, run {graderVersion = GraderVersion 2})
                , (run, run {model = ModelId "claude-opus-5-6"})
                , (broken, run)
                , (run, broken)
                ]
                `shouldBe` [ "cannot compare: the cases are not those of the baseline"
                           , "cannot compare: the grader version is 1, but 2 for the baseline"
                           , "cannot compare: the model is claude-haiku-5-5, but claude-opus-5-6 for the baseline"
                           , "cannot compare: 1 of 6 trials of this run ended in an error, more than one in ten"
                           , "cannot compare: 1 of 6 trials of the baseline ended in an error, more than one in ten"
                           ]

    it "asks for a second run exactly when the change is significant" . hedgehog $ do
        now <- forAll genRun
        before <- forAll (genRerun now)
        start <- forAll (Gen.choice [pure Nothing, Just <$> genRerun now])
        let runs = Runs {now, baseline = Just before, start}
            due = case outcome runs of
                Significant _ -> 1
                CannotCompare _ -> 0
                NotSignificant -> 0
                Unconfirmed _ _ -> 0
                Confirmed _ -> 0
        cover 5 "due" (due == 1)
        cover 5 "not due" (due == 0)

        length (filter ("significant change:" `Text.isPrefixOf`) (reported runs))
            === due
  where
    sameModel =
        "model: claude-haiku-5-5, client 2.1.357 (baseline: claude-haiku-5-5, client 2.1.350)"

{- | The report's lines on a run beside the baseline and the branch's start, as
many of the two as are given.
-}
against :: Run -> [Run] -> [Text]
against now earlier =
    reported
        Runs {now, baseline = listToMaybe earlier, start = listToMaybe (drop 1 earlier)}

reported :: Runs -> [Text]
reported runs = Text.lines (report "/tmp/run" runs (outcome runs))

lastOf :: [Text] -> Text
lastOf = Text.concat . take 1 . reverse

roleLinesOf :: [Text] -> [Text]
roleLinesOf = filter ("-reviewer: " `Text.isInfixOf`)

baseline :: [(Text, Natural)] -> Run
baseline = asBaseline . firstCalls

asBaseline :: Run -> Run
asBaseline run = run {mainCommit = Sha "1a2b3c4d5e6f", client = ClientVersion "2.1.350"}

asStart :: Run -> Run
asStart run = run {mainCommit = Sha "5e6f7a8b9c0d"}

-- | First calls with these passes of six trials.
firstCalls :: [(Text, Natural)] -> Run
firstCalls passed = ofCases [(name, calls pass (6 - pass) 0) | (name, pass) <- passed]

thirty :: [Natural] -> Run
thirty = firstCalls . zip (map tshow [1 :: Int ..])

calls :: Natural -> Natural -> Natural -> CaseResult
calls pass fail' error' = FirstCall (CaseCounts pass fail' error')

ofCases :: [(Text, CaseResult)] -> Run
ofCases results =
    Run
        { suite = SuiteName "first"
        , mainCommit = Sha "9a8b7c6d5e4f"
        , model = ModelId "claude-haiku-5-5"
        , client = ClientVersion "2.1.357"
        , casesTree = TreeId "5d6e7f8"
        , graderVersion = GraderVersion 1
        , cases = Map.fromList [(CaseId name, result) | (name, result) <- results]
        , tokens = Tokens {input = 0, cacheRead = 0, cacheWrite = 0, output = 0}
        }
