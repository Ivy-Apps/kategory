{- | The line of a question that waits on the user, and the columns that the
lines of chief's lists share: 'State.Cli.Render.Open' and
'State.Cli.Render.Snapshot'. A line's first cell is its kind and the rest that
kind's own columns, as git's porcelain v2 status prints. It is no TSV table:
rows of several kinds have no one header, so a help names the columns. A cell
is plain text here, 'Nothing' for an absent value: 'Effects.Log.terminalLines'
escapes and prints it.

<https://git-scm.com/docs/git-status#_porcelain_format_version_2>
-}
module State.Cli.Render.Waiting (
    questionRow,
    questionHelp,

    -- * Columns
    Column (..),
    described,
    cellsOf,
    of',
    rootColumns,
    sessionColumn,
    endingText,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import State.FlowName (flowText)
import State.Protocol.Waiting (
    Due (..),
    Ending (..),
    Lead (..),
    OpenQuestion (..),
    Root (..),
    codeText,
    questionCode,
 )
import State.Run.Ask (Question (..), kindName, oneLineText, qidText)
import State.Run.Event (SessionId, sessionText)
import State.Run.Id (runIdText)
import State.Run.Lifecycle (StatusCase (..), statusName)
import State.Step.Artifact (repoText)

questionRow :: OpenQuestion -> [Maybe Text]
questionRow open = Just (dueText open.due) : cellsOf questionColumns open

questionHelp :: Text
questionHelp =
    described (map dueText [minBound ..]) questionColumns
        <> " A code is the first letter of the repo's name, X with none known, and the question's number. The run goes on without a parked one's answer."

-- | These kinds of row and the columns they share.
described :: [Text] -> [Column from] -> Text
described kinds columns =
    Text.intercalate ", " kinds
        <> ": "
        <> Text.intercalate ", " (map (.name) columns)
        <> "."

cellsOf :: [Column from] -> from -> [Maybe Text]
cellsOf columns from = [column.cell from | column <- columns]

-- | A column of a kind of row: its name in the help, and its cell of a row.
data Column from = Column {name :: Text, cell :: from -> Maybe Text}

questionColumns :: [Column OpenQuestion]
questionColumns =
    [ Column
        "code"
        (\open -> Just (codeText (questionCode open.root open.question.qid)))
    , Column "question id" (Just . qidText . (.question.qid))
    , Column "question kind" (Just . kindName . (.question.kind))
    ]
        <> map (of' (.root)) rootColumns
        <> [ of' (fmap (.session) . (.lead)) sessionColumn
           , Column "text" (Just . oneLineText . (.question.text))
           ]

rootColumns :: [Column Root]
rootColumns =
    [ Column "run" (Just . runIdText . (.run))
    , Column "flow" (Just . flowText . (.flow))
    , Column "repo" (fmap repoText . (.repo))
    ]

sessionColumn :: Column (Maybe SessionId)
sessionColumn = Column "session" (fmap sessionText)

-- | The column, of a row that holds what it reads.
of' :: (row -> part) -> Column part -> Column row
of' part column = Column column.name (column.cell . part)

dueText :: Due -> Text
dueText = \case
    DueNow -> "question"
    DueLater -> "parked"

endingText :: Ending -> Text
endingText =
    statusName . \case
        EndFinished -> FinishedCase
        EndStopped -> StoppedCase
