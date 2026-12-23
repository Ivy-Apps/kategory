module Data.Report.WaitingSpec (spec) where

import Data.Report.Waiting (printed, printedQuestion)
import Data.Text qualified as Text
import State.FlowName (FlowName (EngineerFlow))
import State.Protocol.Waiting (
    Due (..),
    Ending (..),
    Lead (..),
    Life (..),
    OpenQuestion (..),
    Report (..),
    Root (..),
    Row (..),
 )
import State.Run.Ask (Kind (Pick), QId (..), Question (..))
import State.Run.Event (Envelope (..), SessionId (..))
import State.Run.EventGen (absolutePath, lineOf, oneLine, runId, started)
import State.Step.Artifact (Repo (..), Url (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Data.Report.Waiting" $ do
    it "prints one line per row, its kind first" $
        Text.lines
            ( printed
                none
                    { rows =
                        [ QuestionRow asked
                        , QuestionRow asked {due = DueLater}
                        , PrRow root Live (Url "https://github.com/acme/kategory/pull/1")
                        , OverRow root (Just lead) EndFinished time
                        , OverRow root (Just lead) EndStopped time
                        ]
                    }
            )
            `shouldBe` [ "question\tK5\tc1:5\tPick\tr1\tengineer\tacme/kategory\ta\t/t/a.jsonl\tWhich?"
                       , "parked\tK5\tc1:5\tPick\tr1\tengineer\tacme/kategory\ta\t/t/a.jsonl\tWhich?"
                       , "pr\tr1\tengineer\tacme/kategory\thttps://github.com/acme/kategory/pull/1"
                       , "finished\tr1\tengineer\tacme/kategory\ta\t/t/a.jsonl"
                       , "stopped\tr1\tengineer\tacme/kategory\ta\t/t/a.jsonl"
                       ]

    it "prints an unknown repo, session and transcript as \\N" $
        map
            printed
            [ none {rows = [OverRow root {repo = Nothing} held EndStopped time]}
            | held <- [Nothing, Just lead {transcript = Nothing}]
            ]
            `shouldBe` [ "stopped\tr1\tengineer\t\\N\t\\N\t\\N\n"
                       , "stopped\tr1\tengineer\t\\N\ta\t\\N\n"
                       ]

    it "prints each count but a zero one" $
        map printed [none {silent = 2, older = 3, unreadable = 1}, none {older = 3}]
            `shouldBe` ["silent\t2\nolder\t3\nunreadable\t1\n", "older\t3\n"]

    it "says so when nothing waits" $
        printed none `shouldBe` "nothing waits\n"

    it "keeps a tab in a question's text inside its cell" $
        printedQuestion asked {question = Question (QId (runId "c1") 5) Pick (oneLine "a\tb")}
            `shouldBe` "question\tK5\tc1:5\tPick\tr1\tengineer\tacme/kategory\ta\t/t/a.jsonl\ta\\tb\n"
  where
    none = Report {rows = [], silent = 0, older = 0, unreadable = 0}
    root = Root (runId "r1") EngineerFlow (Just (Repo "acme" "kategory"))
    lead = Lead (SessionId "a") (Just (absolutePath "/t/a.jsonl"))
    time = (lineOf (runId "r1") 5 started).ts
    asked =
        OpenQuestion
            { root
            , lead = Just lead
            , question = Question (QId (runId "c1") 5) Pick (oneLine "Which?")
            , due = DueNow
            , askedAt = time
            }
