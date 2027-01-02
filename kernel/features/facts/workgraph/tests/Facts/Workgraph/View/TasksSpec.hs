-- | The words no golden and no spec of the app shows: @App.NextSpec@ and @replay/@ pin the others.
module Facts.Workgraph.View.TasksSpec (spec) where

import Engine.Graph.Stored.Waiting (Waiting (Ci, Merge))
import Engine.Plan.Work (Stamp (..))
import Engine.Run.Stored.Child (Said (..), Stop (..), StopReason (..))
import Engine.Run.Stored.Span (AgentGone (Released))
import Facts.Workgraph.Data.Stored.TaskState (TaskState (Kept, Merged, Round))
import Facts.Workgraph.Logic.Task (gone, handedBack, moved, spawned)
import Facts.Workgraph.Testlib.TaskWorks (childFor, oneTask, t1)
import Facts.Workgraph.View.Tasks (taskLine)
import Shared.Stored.StepArtifact (Url (..))
import Shared.Testlib.Spelled (fromRight', oneLine, runId)
import Shared.Testlib.TaskFixtures (plainTask)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Facts.Workgraph.View.Tasks" $ do
    it "says what a task's child waits on, or why it stopped" $ do
        let lineAfter said =
                lineOf $
                    spawned (Stamp 2) [] (childFor "c1" t1) oneTask
                        >>= handedBack (runId "c1") said
        map
            lineAfter
            [ Awaits Ci (oneLine "https://pr/1")
            , Awaits Merge (oneLine "https://pr/1 https://pr/2")
            , Ended (Stop Blocked "no access")
            ]
            `shouldBe` [ "task t1: child c1 awaits CI on https://pr/1, tries 1"
                       , "task t1: child c1 awaits the merge of https://pr/1 https://pr/2, tries 1"
                       , "task t1: child c1 stopped blocked: no access, tries 1"
                       ]

    it "says why a merged task's child was released" $
        lineOf
            ( spawned (Stamp 2) [] (childFor "c1" t1) oneTask
                >>= moved (Stamp 3) t1 (Merged (Url "https://pr/1"))
                >>= gone (runId "c1") (Released (oneLine "its work is merged"))
            )
            `shouldBe` "task t1: child c1 released: its work is merged, PR merged https://pr/1, tries 1"

    it "says a round's PR is kept" $
        lineOf
            ( moved (Stamp 2) t1 (Round (Url "https://pr/1")) oneTask
                >>= moved (Stamp 3) t1 (Kept (Url "https://pr/1"))
            )
            `shouldBe` "task t1: not started, PR kept https://pr/1, tries 0"
  where
    lineOf work = taskLine (fromRight' work) [] (plainTask "t1" [])
