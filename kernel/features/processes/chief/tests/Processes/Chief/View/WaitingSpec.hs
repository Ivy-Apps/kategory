module Processes.Chief.View.WaitingSpec (spec) where

import Processes.Chief.Testlib.HelpColumns (linesUnlikeHelp)
import Data.Text qualified as Text
import Engine.Store.Tsv (terminalLines)
import Processes.Chief.Logic.Waiting (Due (..), Lead (..), OpenQuestion (..))
import Processes.Chief.Testlib.LineageGen (
    leadSession,
    leadTranscript,
    openQuestion,
 )
import Processes.Chief.View.Waiting (questionHelp, questionRow)
import Shared.Stored.QId (QId (..))
import Shared.Stored.StepArtifact (Repo (..))
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Processes.Chief.View.Waiting" $ do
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
