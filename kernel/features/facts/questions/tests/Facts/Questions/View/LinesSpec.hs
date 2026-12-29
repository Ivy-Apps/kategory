module Facts.Questions.View.LinesSpec (spec) where

import Data.Text qualified as Text
import Engine.Run.Rung (Rung (..))
import Engine.Run.Stored.Weight (Weight (..), byWeight)
import Facts.Questions.Data.Derived.Routing (Delivery (..))
import Facts.Questions.Data.Derived.Ruling (Ruling)
import Facts.Questions.Data.Stored.Question (
    Above (..),
    Kind (..),
    Proposal (..),
    Question (..),
 )
import Facts.Questions.Logic.Triage (rule)
import Facts.Questions.Testlib.QuestionGen (
    askedQid,
    asking,
    based,
    genProposal,
    genQuestion,
    reversible,
 )
import Facts.Questions.View.Lines
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.QId (QId (..))
import Shared.Stored.Words (breaksLine)
import Shared.Testlib.Spelled (oneLine, runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Questions.View.Lines" $ do
    it "spells a question on one line as #360's wire format" $
        questionLine (Question askedQid Design (oneLine "change the data model?"))
            `shouldBe` "Design r7f2:3: change the data model?"

    it "writes a hand-back's first line, its run, then a line per ruling" $
        fmap
            (\ruling -> handback "READY https://example.test/pr/1" (runId "r7f2") [ruling])
            (rule (Up TheUser) Orchestrator Security (asking Security) based)
            `shouldBe` Right
                "READY https://example.test/pr/1\nRun: r7f2\nRuling r7f2:3 Security: yes - reversible - an hour - basis: obvious: the user named the key\n"

    it
        "lists a hand-back's IMPORTANT rulings first, marked, each weight in its order"
        $ fmap
            (handback "READY ref" (runId "r7f2"))
            ( traverse
                (\(n, weight) -> rule (Up TheUser) Orchestrator Pick (pick n) reversible {weight})
                [(1, Routine), (2, Important), (3, Routine), (4, Important)]
            )
            `shouldBe` Right
                ( Text.unlines
                    [ "READY ref"
                    , "Run: r7f2"
                    , "Ruling IMPORTANT r7f2:2 Pick: yes - reversible - an hour"
                    , "Ruling IMPORTANT r7f2:4 Pick: yes - reversible - an hour"
                    , "Ruling r7f2:1 Pick: yes - reversible - an hour"
                    , "Ruling r7f2:3 Pick: yes - reversible - an hour"
                    ]
                )

    it "orders rulings by weight, Important first, each weight's order kept"
        . hedgehog
        $ do
            rulings <- forAll (Gen.list (Range.linear 0 6) genRuling)
            let weighing weight = filter ((== weight) . (.proposal.weight))
                ordered = byWeight (.proposal.weight) rulings
                weights = map (.proposal.weight) ordered
            cover
                10
                "both weights"
                (all (not . null . (`weighing` rulings)) [Routine, Important])
            map (`weighing` ordered) [Important, Routine]
                === map (`weighing` rulings) [Important, Routine]
            assert (and (zipWith (>=) weights (drop 1 weights)))

    it "keeps every hand-back line one line" . hedgehog $ do
        question <- forAll genQuestion
        ruling <- forAll genRuling
        assert . not . Text.any breaksLine . questionLine $ question
        let handbackLines = Text.lines (handback "READY ref" (runId "r7f2") [ruling])
        length handbackLines === 3
        filter (Text.any breaksLine) handbackLines === []
  where
    pick n = Question (QId (runId "r7f2") n) Pick (oneLine "a question")

-- | A 10x's ruling on a question bound for the user, read as a Pick.
genRuling :: Gen Ruling
genRuling =
    Gen.mapMaybe (either (const Nothing) Just) $
        rule (Up TheUser) Orchestrator Pick <$> genQuestion <*> genProposal
