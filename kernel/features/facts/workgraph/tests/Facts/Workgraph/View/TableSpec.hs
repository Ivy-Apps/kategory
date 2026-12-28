module Facts.Workgraph.View.TableSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Engine.Plan.Work qualified as Work
import Engine.Store.Table (Insert (..), Value (..))
import Facts.Workgraph.Logic.Epic (Epic (..), OpenEpic (..), ReadyEpic (..))
import Facts.Workgraph.Logic.Task (broken)
import Facts.Workgraph.View.Table (Reading (..), rows)
import Shared.Stored.StepArtifact (Branch (..), Repo (..), Url (..))
import Shared.Testlib.Spelled (epicNamed, run, tasksOf)
import Shared.Testlib.TaskFixtures (plainTask)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Facts.Workgraph.View.Table" $ do
    it "gives epics a row per epic, by its name" $
        cellsOf (rows reading {epics = twoEpics})
            `shouldBe` [
                           [ ("run_id", SqlText "r7f2")
                           , ("name", SqlText "auth")
                           , ("repo", SqlText "o/r")
                           , ("branch", SqlText "epic/auth")
                           , ("status", SqlText "ready_for_review")
                           , ("pr_url", SqlText "https://pr.test/1")
                           ]
                       ,
                           [ ("run_id", SqlText "r7f2")
                           , ("name", SqlText "store")
                           , ("repo", SqlText "o/r")
                           , ("branch", SqlText "epic/store")
                           , ("status", SqlText "open")
                           , ("pr_url", SqlNull)
                           ]
                       ]
    it "gives task_dependencies a row per task waited for, after every task" $ do
        let planned = either (error . show) (rows . planning) (broken 3 chained Work.empty)
        cellsOf [row | row <- planned, row.table == "task_dependencies"]
            `shouldBe` [ waiting "b" "a"
                       , waiting "c" "b"
                       , waiting "c" "a"
                       ]
        map (.table) planned
            `shouldBe` ("breakdowns" : replicate 3 "tasks" <> replicate 3 "task_dependencies")
  where
    planning fan = reading {fans = [("engineers", fan)]}
    chained = tasksOf (plainTask "a" [] :| [plainTask "b" ["a"], plainTask "c" ["b", "a"]])
    waiting task after =
        [ ("run_id", SqlText "r7f2")
        , ("breakdown_id", SqlInteger 3)
        , ("task_id", SqlText task)
        , ("after_task_id", SqlText after)
        ]
    twoEpics =
        Map.fromList
            [ (epicNamed "store", Open (OpenEpic (Repo "o" "r") (Branch "epic/store")))
            ,
                ( epicNamed "auth"
                , Ready
                    (ReadyEpic (Repo "o" "r") (Branch "epic/auth") (Url "https://pr.test/1"))
                )
            ]

-- | Each row's cells, in the order the rows are stored.
cellsOf :: [Insert] -> [[(Text, Value)]]
cellsOf = map (toList . (.values))

-- | A run with no fan-out and no epic.
reading :: Reading
reading = Reading {run, lines = [], fans = [], epics = Map.empty}
