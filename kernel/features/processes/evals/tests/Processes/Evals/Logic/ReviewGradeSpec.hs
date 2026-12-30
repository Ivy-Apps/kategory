module Processes.Evals.Logic.ReviewGradeSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Facts.Review.Api (Severity (..))
import Facts.Review.Testlib.Fixtures (path)
import Hedgehog (Gen, assert, cover, forAll, (/==), (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Evals.Api hiding (trials)
import Processes.Evals.Testlib.Laws (sumsLawfully)
import Processes.Evals.Testlib.Reviews (
    bugFinding,
    cutShort,
    retryCase,
    stopped,
 )
import Processes.Evals.Testlib.RunGen (upTo)
import Shared.Stored.StepArtifact (knownNonBlank)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "scorePair" $ do
        it "counts a bug side by whether it was found" $
            (score [found, missed, stopped, Lost] []).bug
                `shouldBe` SideScore {passed = 1, missed = 1, unfinished = 1, uncounted = 1}

        it "counts a twin by whether it was left quiet" $
            (score [] [missed, Finished [offTopic], stopped, Lost]).twin
                `shouldBe` SideScore {passed = 1, missed = 1, unfinished = 1, uncounted = 1}

        it "takes only a posted Blocker or Major for a hit or a false alarm" $
            [ (severity, placement)
            | severity <- [minBound .. maxBound]
            , placement <- [minBound .. maxBound]
            , let trial = Finished [named {severity = Right severity, placement = Right placement}]
            , score [trial] [trial] == Sides {bug = passing, twin = failing}
            ]
                `shouldBe` [ (severity, placement)
                           | severity <- [Major, Blocker]
                           , placement <- [Inline, FileLevel, Summary]
                           ]

        it "takes no finding in another file for a hit" $
            found' named {path = path "src/other.sh"} `shouldBe` False

        it "finds the word in the title or in the why" $
            map found' [named, offTopic {why = "the retry loops"}, offTopic]
                `shouldBe` [True, True, False]

        it "cannot grade a trial with a word it does not know" $
            [ (score [trial] [trial]).bug.uncounted
                + (score [trial] [trial]).twin.uncounted
            | odd' <-
                [ named {severity = Left (UnknownReportWord "critical")}
                , named {placement = Left (UnknownReportWord "thread")}
                ]
            , let trial = Finished [named, odd']
            ]
                `shouldBe` [2, 2]

        it "never finds fewer bugs, nor more quiet twins, for a finding more" . hedgehog $ do
            findings <- forAll genFindings
            more <- forAll (Gen.choice [genHit, genFinding])
            let before = both (Finished findings)
                after = both (Finished (more : findings))
            cover 5 "a new hit" (after.bug.passed > before.bug.passed)

            assert (after.bug.passed >= before.bug.passed)
            assert (after.twin.passed <= before.twin.passed)

        it "never passes more for an unfinished trial, whatever it found" . hedgehog $ do
            trials <- forAll genTrials
            unfinished <- forAll genUnfinished
            let before = both' trials
                after = both' (unfinished : trials)

            ((.passed) <$> after) === ((.passed) <$> before)
            ((.fail) . caseCounts <$> after) === ((+ 1) . (.fail) . caseCounts <$> before)

        it "scores the same in any order, and however the trials are split" . hedgehog $ do
            trials <- forAll genTrials
            shuffled <- forAll (Gen.shuffle trials)
            at <- forAll (Gen.int (Range.linear 0 (length trials)))
            let (some, rest) = splitAt at shuffled

            mconcat [both' some, both' rest] === both' trials

    describe "SideScore" . sumsLawfully $
        SideScore <$> upTo 100 <*> upTo 100 <*> upTo 100 <*> upTo 100

    describe "barVerdict" $ do
        it "passes at 20 bugs found and 24 twins quiet of 30, and at no less" $
            [ barVerdict (full bugs quiet)
            | (bugs, quiet) <- [(20, 24), (19, 24), (20, 23), (19, 30), (30, 23)]
            ]
                `shouldBe` [Pass, Fail, Fail, Fail, Fail]

        it "gives none for a run that is short, or longer than a full one" $
            [ barVerdict (full 30 30) {bug = side 29 0}
            , barVerdict (full 30 30) {twin = side 30 1}
            , barVerdict mempty
            ]
                `shouldBe` [NoVerdict, NoVerdict, NoVerdict]

        it "gives none for a lost trial, whatever the others hold" . hedgehog $ do
            bugs <- forAll (genSide 30)
            twins <- forAll (genSide 30)
            bugLost <- forAll Gen.bool
            let whole = scorePair case' (Sides bugs twins)
                lost = scorePair case' (if bugLost then Sides [Lost] [] else Sides [] [Lost])
                replaced =
                    scorePair case' $
                        if bugLost
                            then Sides (Lost : drop 1 bugs) twins
                            else Sides bugs (Lost : drop 1 twins)

            barVerdict whole /== NoVerdict
            barVerdict (whole <> lost) === NoVerdict
            barVerdict replaced === NoVerdict

    describe "namesBug" $
        it "matches a whole word or phrase, case and backticks ignored" $
            [ text
            | text <-
                [ "The RETRY is lost"
                , "a `retry`."
                , "retry"
                , "re-retry-able"
                , "Extra Argument is dropped"
                , "an extra `argument`"
                , "it drops --force"
                , "retrying"
                , "`retrying`"
                , "autoretry"
                , "retry_count"
                , "noretry, then retry"
                , "extra  argument"
                , ""
                ]
            , namesBug case' text
            ]
                `shouldBe` [ "The RETRY is lost"
                           , "a `retry`."
                           , "retry"
                           , "re-retry-able"
                           , "Extra Argument is dropped"
                           , "an extra `argument`"
                           , "it drops --force"
                           , "noretry, then retry"
                           ]
  where
    score bug twin = scorePair case' Sides {bug, twin}
    both' trials = score trials trials
    both trial = both' [trial]
    found' one = (score [Finished [one]] []).bug.passed == 1
    passing = side 1 0
    failing = side 0 1
    full bugs quiet = Sides {bug = side bugs (30 - bugs), twin = side quiet (30 - quiet)}

side :: Natural -> Natural -> SideScore
side pass failed =
    SideScore {passed = pass, missed = failed, unfinished = 0, uncounted = 0}

case' :: ReviewCase
case' =
    retryCase
        { files = path "src/a.sh" :| [path "src/b.sh"]
        , words =
            knownNonBlank "retry"
                :| [knownNonBlank "extra argument", knownNonBlank "--force"]
        }

found, missed :: ReviewTrial
found = Finished [offTopic, named]
missed = Finished []

-- | A posted Major that names the bug, and one in the same file that does not.
named, offTopic :: ReviewFinding
named = bugFinding {path = path "src/b.sh"}
offTopic = named {title = "A name is unclear"}

genSide :: Int -> Gen [ReviewTrial]
genSide size = Gen.list (Range.singleton size) genTrial

genTrials :: Gen [ReviewTrial]
genTrials = Gen.list (Range.linear 0 8) (Gen.frequency [(9, genTrial), (1, pure Lost)])

-- | A trial that can be graded.
genTrial :: Gen ReviewTrial
genTrial = Gen.frequency [(4, Finished <$> genFindings), (1, genUnfinished)]

genUnfinished :: Gen ReviewTrial
genUnfinished = Gen.choice [pure stopped, cutShort <$> genFindings]

genFindings :: Gen [ReviewFinding]
genFindings = Gen.list (Range.linear 0 3) genFinding

-- | A finding that alone makes its trial a hit.
genHit :: Gen ReviewFinding
genHit = do
    file <- Gen.element (toList case'.files)
    severity <- Right <$> Gen.element [Major, Blocker]
    placement <- Right <$> Gen.element [Inline, FileLevel, Summary]
    pure named {path = file, severity, placement}

genFinding :: Gen ReviewFinding
genFinding = do
    base <- Gen.element [named, offTopic]
    file <- Gen.element (path <$> ["src/a.sh", "src/b.sh", "src/other.sh"])
    severity <- Right <$> Gen.enumBounded
    placement <- Right <$> Gen.enumBounded
    pure base {path = file, severity, placement}
