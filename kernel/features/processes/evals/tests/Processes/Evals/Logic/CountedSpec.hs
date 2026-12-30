module Processes.Evals.Logic.CountedSpec (spec) where

import Data.Either (isRight)
import Data.Foldable (fold)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Engine.Run.Stored.Span (ModelId (..))
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Evals.Api hiding (ReviewMeta (..))
import Processes.Evals.Testlib.RunGen (genRun, genTokens)
import Processes.Evals.Testlib.Turns (genCase, genFinal, genSteps, ran)
import Shared.Stored.StepArtifact (Sha (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "countRun" $ do
    it "counts a case's trials by how they ended" $
        ((.cases) <$> count [("spawn", [right, wrong, right, Broke]), ("ask", [wrong])])
            `shouldBe` Right
                ( Map.fromList
                    [ (CaseId "spawn", CaseCounts {pass = 2, fail = 1, error = 1})
                    , (CaseId "ask", CaseCounts {pass = 0, fail = 1, error = 0})
                    ]
                )

    it "refuses a case with no trial" $
        count [("spawn", [right]), ("ask", [])]
            `shouldBe` Left (Untried (CaseId "ask"))

    it "refuses trials that all broke, and says how many there are" $
        count [("spawn", [Broke, Broke]), ("ask", [Broke])] `shouldBe` Left (AllBroke 3)

    it "refuses turns that ran on two models, or on two clients" $ do
        count [("spawn", [right, took other])] `shouldBe` Left (TwoSessions haiku other)
        count [("spawn", [right]), ("ask", [took newer])]
            `shouldBe` Left (TwoSessions haiku newer)

    it "takes a turn that names no model, but not when none names one" $ do
        ((.model) <$> count [("spawn", [unnamed, right])]) `shouldBe` Right haiku.model
        count [("spawn", [unnamed, Broke])] `shouldBe` Left NoSession

    it "gives a run that reads back from its document as the same run" . hedgehog $ do
        measured <- forAll genRun
        tried <- forAll . traverse (\name -> (name,) <$> genTrials) . idsOf $ measured
        let counted' = countRun measured.suite (metaOf measured) tried
        cover 50 "a run" (isRight counted')

        (decodeRun . encodeRun <$> counted') === (Right <$> counted')

    it "sums the tokens of every turn, whatever case it is of" . hedgehog $ do
        used <- forAll (Gen.nonEmpty (Range.linear 1 6) genTokens)
        let spent = spending <$> NonEmpty.toList used

        ((.tokens) <$> (count . zip names . map pure $ spent)) === Right (fold used)
        ((.tokens) <$> count [("one", spent)]) === Right (fold used)
  where
    idsOf run = case Map.keys run.cases of
        one : more -> one :| more
        [] -> pure (CaseId "spawn")
    metaOf run = Meta {mainCommit = run.mainCommit, casesTree = run.casesTree}
    names = ["a", "b", "c", "d", "e", "f"]

-- | Counted as a run of the suite @first@. The list is never empty here.
count :: [(Text, [Trial])] -> Either Uncounted Run
count tried =
    countRun
        (SuiteName "first")
        Meta {mainCommit = Sha "9a8b7c6d5e4f", casesTree = TreeId "5d6e7f8"}
        (NonEmpty.fromList [(CaseId name, trialsOf) | (name, trialsOf) <- tried])

right, wrong, unnamed :: Trial
right = took haiku
wrong =
    Graded nextCase (turn [ran ["state", "brief"]] Nothing) {session = Just haiku}
unnamed = Graded nextCase (turn [ran ["state", "next"]] Nothing)

-- | A right turn on this model and client.
took :: Session -> Trial
took session =
    Graded nextCase (turn [ran ["state", "next"]] Nothing) {session = Just session}

spending :: Tokens -> Trial
spending tokens = Graded nextCase (turn [] Nothing) {session = Just haiku, tokens}

haiku, other, newer :: Session
haiku = on "claude-haiku-5-5" "2.1.357"
other = on "claude-opus-5-6" "2.1.357"
newer = on "claude-haiku-5-5" "2.1.358"

on :: Text -> Text -> Session
on model client = Session {model = ModelId model, client = ClientVersion client}

nextCase :: Case
nextCase = Case {accept = pure (calls "next"), bad = pure (calls "brief")}
  where
    calls verb = Calls Call {leading = "state" :| [verb], flags = []}

-- | Trials that all ran on one model, where any may have broken.
genTrials :: Gen [Trial]
genTrials =
    Gen.list (Range.linear 1 5) $
        Gen.frequency [(1, pure Broke), (4, Graded <$> genCase <*> genTurn)]
  where
    genTurn = do
        done <- turn <$> genSteps <*> genFinal
        tokens <- genTokens
        pure done {session = Just haiku, tokens}
