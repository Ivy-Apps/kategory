-- | The words of the briefs "App.Shell.MainSpec" does not show.
module Facts.Workgraph.View.BriefSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Facts.Workgraph.Data.Stored.Slice (Slice (..), SliceJob (..))
import Facts.Workgraph.Testlib.SliceGen (sliceOf)
import Facts.Workgraph.View.Brief (briefWith, sliceHead)
import Shared.Stored.Problem (Problem (..))
import Shared.Stored.StepArtifact (Label (..), Task (..), Topic (..), shellPath)
import Shared.Testlib.Spelled (absolutePath)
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
    it
        "opens a fix slice's brief with its version, worktree and problems, then the lead's words"
        $ Text.lines (sliceHead 2 (Just (absolutePath "/work/f1")) fixing)
            `shouldBe` [ "Slice: f1"
                       , "Brief: v2"
                       , "Worktree: /work/f1"
                       , "Fixes: row 1.tests.1, row 1.tests.2"
                       , "Hand back with the line `Brief: v2`: it says which brief you built."
                       , ""
                       , "build f1"
                       , ""
                       ]
  where
    fixing =
        (sliceOf "f1" [])
            { job = Fixes (Row (Label "1.tests.1") :| [Row (Label "1.tests.2")])
            }
    flagged =
        (plainTask "t3" ["t1", "t2"])
            { qa = True
            , heavy = True
            , security = Set.fromList [CiTopic, SecretsTopic]
            }
    housed = (plainTask "t3" []) {worktree = shellPath "/work/t3"}
