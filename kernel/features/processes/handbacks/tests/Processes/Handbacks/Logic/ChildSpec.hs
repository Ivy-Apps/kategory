module Processes.Handbacks.Logic.ChildSpec (spec) where

import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text qualified as Text
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Graph.Stored.Waiting (Waiting (..))
import Engine.Run.Stored.Child (Said (..))
import Engine.Run.Stored.Child qualified as Event (
    Stop (..),
    StopReason (..),
 )
import Engine.Run.Stored.Weight (Weight (..))
import Engine.Testlib.ChildGen (childOf)
import Facts.Questions.Api (
    Asker (..),
    Asking (..),
    Kind (..),
    Question (..),
    QuestionEvent (Asked),
 )
import Facts.Workgraph.Api (
    TaskState (..),
    WorkgraphEvent (HandedBack, Spawned, TaskMoved),
 )
import Processes.Handbacks.Data.Derived.Handback (Typed (..))
import Processes.Handbacks.Logic.Refusal (refusalText)
import Processes.Handbacks.Testlib.Fixtures (typedFrom)
import Run.Event (Event (OfQuestion, OfWorkgraph))
import Run.Testlib.RunGen (loadSteps, tenXAt)
import Shared.Stored.QId (QId (..))
import Shared.Stored.StepArtifact (Url (..))
import Shared.Testlib.Spelled (oneLine, runId, sliceId)
import Shared.Testlib.TaskFixtures (plainTask, refTo, roundTask)
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Processes.Handbacks.Logic.Child"
    . describe "typeHandback"
    . describe "a child's hand-back at the fan-out"
    $ do
        steps <- runIO loadSteps
        let typed = typedFrom Nothing steps . Just $ sliceId "s1"
            fromChild = typed atFanOut "engineer"
            c1 = runId "c1"
            fromC1 = OfWorkgraph . HandedBack c1 (Just (refTo "t1"))
        it "refuses one that does not name its run" $
            fromChild "READY https://pr/1"
                `shouldSatisfy` either
                    (Text.isInfixOf "add Run: <run id> as line 2" . refusalText)
                    (const False)
        it "records READY as the child finished, the PR it names in review" $
            fromChild "READY https://pr/1\nRun: c1"
                `shouldBe` Right
                    ( Typed
                        [ fromC1 (Finished (oneLine "https://pr/1") Routine)
                        , OfWorkgraph (TaskMoved (refTo "t1") (InReview (Url "https://pr/1")))
                        ]
                        Nothing
                    )
        it "records only the finish of a READY naming the PR its task merged by" $
            typed (atMerged (plainTask "t1" [])) "engineer" "READY https://pr/1\nRun: c1"
                `shouldBe` Right
                    (Typed [fromC1 (Finished (oneLine "https://pr/1") Routine)] Nothing)
        it "records only the finish of a round's READY once its PR merged" $
            typed
                (atMerged (roundTask "t1" "https://pr/1"))
                "engineer"
                "READY https://pr/1\nRun: c1"
                `shouldBe` Right
                    (Typed [fromC1 (Finished (oneLine "https://pr/1") Routine)] Nothing)
        it
            "still moves a merged task for a READY naming another PR, which the fold refuses"
            $ map
                ( \task ->
                    [ state
                    | Right recorded <-
                        [typed (atMerged task) "engineer" "READY https://pr/2\nRun: c1"]
                    , OfWorkgraph (TaskMoved _ state) <- recorded.events
                    ]
                )
                [plainTask "t1" [], roundTask "t1" "https://pr/1"]
                `shouldBe` [[InReview (Url "https://pr/2")], [Kept (Url "https://pr/1")]]
        it "records only the finish of a READY that names no PR" $
            fromChild "READY done\nRun: c1"
                `shouldBe` Right
                    (Typed [fromC1 (Finished (oneLine "done") Routine)] Nothing)
        it "records a READY carrying an IMPORTANT ruling line as finished, important" $
            fromChild
                "READY done\nRun: c1\nRuling c1:1 Pick: zod - used - none\nRuling IMPORTANT c1:2 Design: sqlite - one file - a migration"
                `shouldBe` Right
                    (Typed [fromC1 (Finished (oneLine "done") Important)] Nothing)
        it "records a question as asked up by the child, which joins this run's pending" $
            fromChild "NEEDS_DECISION Design c1:2: which store?\nRun: c1"
                `shouldBe` Right
                    ( Typed
                        [ fromC1 (AsksUp (QId c1 2))
                        , OfQuestion
                            ( Asked
                                ( Asking
                                    (Question (QId c1 2) Design (oneLine "which store?"))
                                    engineers
                                    (ChildRun c1)
                                )
                                mempty
                            )
                        ]
                        Nothing
                    )
        it "records AWAIT ci or merge as the child awaiting it" $
            map
                fromChild
                [ "AWAIT ci https://pr/1\nRun: c1"
                , "AWAIT merge https://pr/1 https://pr/2\nRun: c1"
                ]
                `shouldBe` [ Right
                                (Typed [fromC1 (Awaits Ci (oneLine "https://pr/1"))] Nothing)
                           , Right
                                ( Typed
                                    [fromC1 (Awaits Merge (oneLine "https://pr/1 https://pr/2"))]
                                    Nothing
                                )
                           ]
        it "records a stop as the child ended, for this run to triage" $
            map
                fromChild
                [ "BLOCKED no access\nRun: c1"
                , "NEEDS_DECISION plan wrong: no such table\nRun: c1"
                ]
                `shouldBe` [ Right
                                ( Typed
                                    [fromC1 (Ended (Event.Stop Event.Blocked "no access"))]
                                    (Just (oneLine "BLOCKED no access"))
                                )
                           , Right
                                ( Typed
                                    [fromC1 (Ended (Event.Stop Event.Replan "no such table"))]
                                    (Just (oneLine "NEEDS_DECISION plan wrong: no such table"))
                                )
                           ]
        it "reads a child's rounds stop as the log spells it" $
            fromChild "BLOCKED out of rounds: three rounds\nRun: c1"
                `shouldBe` Right
                    ( Typed
                        [fromC1 (Ended (Event.Stop Event.OutOfRounds "three rounds"))]
                        (Just (oneLine "BLOCKED out of rounds: three rounds"))
                    )
        it "refuses a question the child did not ask in its own run" $
            fromChild "NEEDS_DECISION stuck: same rows\nRun: c1" `shouldSatisfy` isLeft
  where
    atFanOut = tenXAt (plainTask "t1" [] :| []) [OfWorkgraph (Spawned (childOf "c1" "t1"))]
    -- The same fan-out, the task's PR merged before its child hands back.
    atMerged task =
        tenXAt
            (task :| [])
            [ OfWorkgraph (Spawned (childOf "c1" "t1"))
            , OfWorkgraph (TaskMoved (refTo "t1") (Merged (Url "https://pr/1")))
            ]
    engineers = StateName "engineers"
