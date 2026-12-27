module State.Cli.Render.WaitingSpec (spec) where

import Data.Text qualified as Text
import Effects.Log (terminalLines)
import State.Cli.Render.HelpColumns (linesUnlikeHelp)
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
        map questionRow dueNowAndLater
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

    it "names in its help a column for each cell of a question, due now or later" $
        linesUnlikeHelp
            [questionHelp]
            (terminalLines . map questionRow $ dueNowAndLater)
            `shouldBe` []

    it "names in its help both kinds, and the columns in order" $
        Text.takeWhile (/= '.') questionHelp
            `shouldBe` "question, parked: code, question id, question kind, run, flow, repo, session, text"
  where
    dueNowAndLater = [led, led {due = DueLater}]
    qid = QId (runId "c1") 5
    led =
        (openQuestion qid (Just (Repo "acme" "kategory")))
            { lead = Just (Lead leadSession (Just leadTranscript))
            }
