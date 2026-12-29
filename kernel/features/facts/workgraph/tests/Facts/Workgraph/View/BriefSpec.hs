-- | The words "App.Shell.MainSpec"'s briefs do not show.
module Facts.Workgraph.View.BriefSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Facts.Workgraph.View.Brief (briefWith)
import Shared.Stored.StepArtifact (Task (..), Topic (..), shellPath)
import Shared.Testlib.TaskFixtures (plainTask)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Facts.Workgraph.View.Brief" $ do
    it "lists a task's dependencies and security topics, and says yes to its flags" $
        drop 5 (Text.lines (briefWith Map.empty flagged "state init\n"))
            `shouldBe` [ "Depends on: t1, t2"
                       , "QA: yes"
                       , "Heavy: yes"
                       , "Security-sensitive: ci, secrets"
                       , ""
                       , "state init"
                       ]
    it "starts the child in the worktree the breakdown names" $
        drop 10 (Text.lines (briefWith Map.empty housed "state init\n"))
            `shouldBe` ["cd /work/t3 && state init"]
  where
    flagged =
        (plainTask "t3" ["t1", "t2"])
            { qa = True
            , heavy = True
            , security = Set.fromList [CiTopic, SecretsTopic]
            }
    housed = (plainTask "t3" []) {worktree = shellPath "/work/t3"}
