-- | The words no golden shows: the goldens of @state show@ and @state resume@ pin the others.
module Facts.Questions.View.AskedSpec (spec) where

import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Facts.Questions.Data.Derived.Pending (Pending (..), Waits (..))
import Facts.Questions.Data.Stored.Asking (Asker (..), Asking (..))
import Facts.Questions.Data.Stored.Question (Kind (..))
import Facts.Questions.Testlib.QuestionGen (asking)
import Facts.Questions.View.Asked (pendingLine)
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Facts.Questions.View.Asked" $ do
    it "names the subagent or the child run an open question is from" $
        map
            ( \from ->
                pendingLine (Pending (Asking (asking Fact) (StateName "plan") from) ForTriage)
            )
            [Subagent (AgentRole "implementer"), ChildRun (runId "a1b2")]
            `shouldBe` [ "r7f2:3 Fact to triage from implementer: a question"
                       , "r7f2:3 Fact to triage from a1b2: a question"
                       ]
