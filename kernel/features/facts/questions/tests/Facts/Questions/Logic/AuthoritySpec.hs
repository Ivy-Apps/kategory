module Facts.Questions.Logic.AuthoritySpec (spec) where

import Facts.Questions.Data.Derived.Routing (Cond (..), Rule (..))
import Facts.Questions.Data.Stored.Question (Kind (..))
import Facts.Questions.Logic.Authority (authority)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Facts.Questions.Logic.Authority" $ do
    it "authority_table_is_total" $
        [ (kind, map (`authority` kind) [minBound .. maxBound])
        | kind <- [minBound .. maxBound]
        ]
            `shouldBe` table

{- | #360's table, a row per kind, a column per rung: Worker, Lead, ReviewLead,
Orchestrator, User. The review-lead's column is P17's, and a lead's
'PlanSettles' cells came later.
-}
table :: [(Kind, [Rule])]
table =
    [ (Fact, [Forwards, Answers, Answers, Answers, NeverAsked])
    , (Pick, [Forwards, Answers, Answers, Answers, Answers])
    ,
        ( Design
        , [Forwards, AnswersIf PlanSettles, Answers, AnswersIf RuleTest, Answers]
        )
    , (Scope, [Forwards, AnswersIf PlanSettles, Answers, AnswersIf RuleTest, Answers])
    ,
        ( Confirm
        , [Forwards, Forwards, Answers, AnswersIf FitsBreakdown, Answers]
        )
    ,
        ( Security
        , [Forwards, Forwards, Answers, AnswersIf ObviousOrAnswered, Answers]
        )
    , (Stuck, [Forwards, Forwards, Answers, AnswersIf OneRetry, Answers])
    ]
