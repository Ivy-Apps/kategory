-- | The words no golden shows: @resume/packet.txt@ and @replay/@ pin the others.
module Facts.Workgraph.View.LinesSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Engine.Graph.Stored.Waiting (Waiting (Ci))
import Engine.Plan.Work (Stamp (..))
import Engine.Run.Stored.Child (Said (..), Stop (..), StopReason (..))
import Facts.Workgraph.Logic.Task (broken, handedBack, spawned)
import Facts.Workgraph.Testlib.TaskWorks (childFor, oneTask, t1)
import Facts.Workgraph.View.Lines (childRuns, tasks)
import Shared.Layout (sectionLines)
import Shared.Stored.Id (runIdText)
import Shared.Stored.QId (QId (..))
import Shared.Testlib.Spelled (fromRight', oneLine, runId, tasksOf)
import Shared.Testlib.TaskFixtures (plainTask)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Facts.Workgraph.View.Lines" $ do
    describe "a child run" $ do
        let lineAfter said =
                take 1
                    . drop 1
                    . foldMap sectionLines
                    . childRuns resumed (Map.singleton c1 "/notes/c1")
                    . pure
                    . fromRight'
                    $ spawned (Stamp 2) [] (childFor "c1" t1) oneTask >>= handedBack c1 said
            c1 = runId "c1"
            resumed run = "state resume " <> runIdText run
        it "that asked or waits is still active, by the token it handed back" $
            map lineAfter [AsksUp (QId c1 3), Awaits Ci (oneLine "https://pr/1")]
                `shouldBe` [ ["  c1 t1 active needs_decision notes dir /notes/c1"]
                           , ["  c1 t1 active await notes dir /notes/c1"]
                           ]
        it "that stopped says so, by the token of its reason" $
            map (lineAfter . Ended . (`Stop` "why")) [Blocked, Failed, Replan]
                `shouldBe` [ ["  c1 t1 stopped blocked notes dir /notes/c1"]
                           , ["  c1 t1 stopped failed notes dir /notes/c1"]
                           , ["  c1 t1 stopped needs_decision notes dir /notes/c1"]
                           ]

    it "lists the tasks of a replaced breakdown before those of the current one" $
        filter
            ("tasks" `Text.isPrefixOf`)
            ( foldMap sectionLines $
                tasks
                    (runId "r1")
                    [fromRight' (broken 5 (tasksOf (plainTask "t2" [] :| [])) oneTask)]
            )
            `shouldBe` [ "tasks (breakdown r1:1, replaced by a later one):"
                       , "tasks (breakdown r1:5, in breakdown order):"
                       ]
