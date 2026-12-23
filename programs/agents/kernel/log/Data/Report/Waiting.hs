{- | What @state report waiting@ prints: one line per row, its first cell the
row's kind and the rest that kind's own columns, as git's porcelain v2
status prints. A cell is escaped as "Data.Tsv" escapes it. It is no TSV
table: rows of several kinds have no one header, so the command's help names
the columns.

<https://git-scm.com/docs/git-status#_porcelain_format_version_2>
-}
module Data.Report.Waiting (
    printed,
    printedQuestion,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Tsv (Cell (..), tsvLine)
import Numeric.Natural (Natural)
import State.Artifact (absPathText)
import State.FlowName (flowText)
import State.Protocol.Waiting (
    Due (..),
    Ending (..),
    Lead (..),
    OpenQuestion (..),
    Report (..),
    Root (..),
    Row (..),
    codeText,
    questionCode,
 )
import State.Run.Ask (Question (..), kindName, oneLineText, qidText)
import State.Run.Event (SessionId (..))
import State.Run.Id (runIdText)
import State.Show (tshow)
import State.Step.Artifact (repoText, urlText)

-- | The report, or that nothing waits. A count of zero has no line.
printed :: Report -> Text
printed report = case map row report.rows <> counts of
    [] -> "nothing waits\n"
    rows -> Text.concat rows
  where
    counts =
        [ tsvLine [Text kind, Text (tshow count)]
        | (kind, count) <-
            [ ("silent", report.silent)
            , ("older", report.older)
            , ("unreadable", report.unreadable)
            ] ::
                [(Text, Natural)]
        , count > 0
        ]

row :: Row -> Text
row = \case
    QuestionRow open -> printedQuestion open
    PrRow root _ url -> tsvLine (Text "pr" : rootCells root <> [Text (urlText url)])
    OverRow root lead ending _ ->
        tsvLine (Text (endingText ending) : rootCells root <> leadCells lead)

-- | A question's line, alone as in the report.
printedQuestion :: OpenQuestion -> Text
printedQuestion open =
    tsvLine
        ( [ Text (dueText open.due)
          , Text (codeText (questionCode open))
          , Text (qidText open.question.qid)
          , Text (kindName open.question.kind)
          ]
            <> rootCells open.root
            <> leadCells open.lead
            <> [Text (oneLineText open.question.text)]
        )

-- | The run, its flow and its repo.
rootCells :: Root -> [Cell]
rootCells root =
    [ Text (runIdText root.run)
    , Text (flowText root.flow)
    , maybe Null (Text . repoText) root.repo
    ]

-- | The session and its transcript.
leadCells :: Maybe Lead -> [Cell]
leadCells lead =
    [ maybe Null (sessionCell . (.session)) lead
    , maybe Null (Text . Text.pack . absPathText) (lead >>= (.transcript))
    ]
  where
    sessionCell (SessionId session) = Text session

dueText :: Due -> Text
dueText = \case
    DueNow -> "question"
    DueLater -> "parked"

endingText :: Ending -> Text
endingText = \case
    EndFinished -> "finished"
    EndStopped -> "stopped"
