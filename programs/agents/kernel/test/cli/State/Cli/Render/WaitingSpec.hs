module State.Cli.Render.WaitingSpec (spec) where

import Data.Text qualified as Text
import State.Cli.Render.Waiting (help, rows)
import State.FlowName (FlowName (EngineerFlow))
import State.Protocol.Waiting (
    Due (..),
    Ending (..),
    Lead (..),
    Life (..),
    OpenQuestion (..),
    Relayed (..),
    RelayedBy (..),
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
spec = describe "State.Cli.Render.Waiting" $ do
    it "gives each row its cells, its kind first" $
        rows
            none
                { rows =
                    [ QuestionRow asked
                    , QuestionRow asked {due = DueLater}
                    , UnmovedRow answered
                    , UnmovedRow answered {by = ByChief}
                    , PrRow root Live (Url "https://github.com/acme/kategory/pull/1")
                    , OverRow root (Just lead) EndFinished time
                    , OverRow root (Just lead) EndStopped time
                    ]
                }
            `shouldBe` map
                (map Just . Text.words)
                [ "question K5 c1:5 Pick r1 engineer acme/kategory a /t/a.jsonl Which?"
                , "parked K5 c1:5 Pick r1 engineer acme/kategory a /t/a.jsonl Which?"
                , "unmoved K5 c1:5 r1 engineer acme/kategory a /t/a.jsonl user"
                , "unmoved K5 c1:5 r1 engineer acme/kategory a /t/a.jsonl chief"
                , "pr r1 engineer acme/kategory https://github.com/acme/kategory/pull/1"
                , "finished r1 engineer acme/kategory a /t/a.jsonl"
                , "stopped r1 engineer acme/kategory a /t/a.jsonl"
                ]

    it "names in its help a column for each cell of each kind of row" $
        [ (kind, length cells)
        | Just kind : cells <-
            rows
                none
                    { rows =
                        [ QuestionRow asked
                        , UnmovedRow answered
                        , PrRow root Live (Url "u")
                        , OverRow root Nothing EndStopped time
                        ]
                    }
        ]
            `shouldBe` [ (kind, length (Text.splitOn ", " (Text.takeWhile (/= '.') columns)))
                       | said <- help
                       , (kinds, columns) <- [Text.breakOn ": " said]
                       , kind <- Text.splitOn ", " kinds
                       , kind `elem` ["question", "unmoved", "pr", "stopped"]
                       ]

    it "gives an unknown repo, session and transcript no value" $
        rows
            none
                { rows =
                    [ OverRow root {repo = Nothing} held EndStopped time
                    | held <- [Nothing, Just lead {transcript = Nothing}]
                    ]
                }
            `shouldBe` [ [Just "stopped", Just "r1", Just "engineer", Nothing, Nothing, Nothing]
                       , [Just "stopped", Just "r1", Just "engineer", Nothing, Just "a", Nothing]
                       ]

    it "gives each count but a zero one a row, and none when nothing waits" $
        map rows [none {silent = 2, older = 3, unreadable = 1}, none {older = 3}, none]
            `shouldBe` [
                           [ [Just "silent", Just "2"]
                           , [Just "older", Just "3"]
                           , [Just "unreadable", Just "1"]
                           ]
                       , [[Just "older", Just "3"]]
                       , []
                       ]
  where
    none = Report {rows = [], silent = 0, older = 0, unreadable = 0}
    root = Root (runId "r1") EngineerFlow (Just (Repo "acme" "kategory"))
    lead = Lead (SessionId "a") (Just (absolutePath "/t/a.jsonl"))
    time = (lineOf (runId "r1") 5 started).ts
    answered = Relayed root (Just lead) asked.question ByTheUser 7 time
    asked =
        OpenQuestion
            { root
            , lead = Just lead
            , question = Question (QId (runId "c1") 5) Pick (oneLine "Which?")
            , due = DueNow
            , askedAt = time
            }
