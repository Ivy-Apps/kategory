module State.Cli.Render.WaitingSpec (spec) where

import Data.Text qualified as Text
import State.Cli.Render.Waiting (questionHelp, questionRow)
import State.Protocol.LineageGen (leadSession, leadTranscript, openQuestion)
import State.Protocol.Waiting (Due (..), Lead (..), OpenQuestion (..))
import State.Run.Ask (QId (..))
import State.Run.EventGen (runId)
import State.Step.Artifact (Repo (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "State.Cli.Render.Waiting" $ do
    it "gives a question its cells, its kind first" $
        map questionRow [led, led {due = DueLater}]
            `shouldBe` map
                (map Just . Text.words)
                [ "question K5 c1:5 Pick c1 engineer acme/kategory a Which?"
                , "parked K5 c1:5 Pick c1 engineer acme/kategory a Which?"
                ]

    it "gives an unknown repo and session no value" $
        questionRow (openQuestion qid Nothing)
            `shouldBe` [ Just "question"
                       , Just "X5"
                       , Just "c1:5"
                       , Just "Pick"
                       , Just "c1"
                       , Just "engineer"
                       , Nothing
                       , Nothing
                       , Just "Which?"
                       ]

    it "names in its help both kinds, and a column for each cell" $
        Text.takeWhile (/= '.') questionHelp
            `shouldBe` "question, parked: code, question id, question kind, run, flow, repo, session, text"
  where
    qid = QId (runId "c1") 5
    led =
        (openQuestion qid (Just (Repo "acme" "kategory")))
            { lead = Just (Lead leadSession (Just leadTranscript))
            }
