{- | What @state report waiting@ prints: one line per row, its first cell the
row's kind and the rest that kind's own columns, as git's porcelain v2
status prints. It is no TSV table: rows of several kinds have no one header,
so 'help' names the columns. A cell is plain text here, 'Nothing' for an
absent value: 'Effects.Log.terminalLines' escapes and prints it.

<https://git-scm.com/docs/git-status#_porcelain_format_version_2>
-}
module State.Cli.Render.Waiting (
    rows,
    row,
    help,

    -- * Columns
    Column (..),
    described,
    cellsOf,
    of',
    namingColumns,
    rootColumns,
    sessionColumn,
    dueText,
    endingText,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, nominalDay)
import Numeric.Natural (Natural)
import State.Artifact (absPathText)
import State.FlowName (flowText)
import State.Protocol.Waiting (
    Due (..),
    Ending (..),
    Lead (..),
    OpenQuestion (..),
    Relayed (..),
    RelayedBy (..),
    Report (..),
    Root (..),
    Row (..),
    codeText,
    overRowsKept,
    questionCode,
 )
import State.Run.Ask (QId, Question (..), kindName, oneLineText, qidText)
import State.Run.Event (SessionId, sessionText)
import State.Run.Id (runIdText)
import State.Run.Lifecycle (StatusCase (..), statusName)
import State.Run.Stall (stallAfter)
import State.Show (tshow)
import State.Step.Artifact (Url, repoText, urlText)

-- | Each line's cells, none when nothing waits. A count of zero has no line.
rows :: Report -> [[Maybe Text]]
rows report = map row report.rows <> totals
  where
    totals =
        [ [Just count.kind, Just (tshow total)]
        | count <- counts
        , let total = count.total report
        , total > 0
        ]

-- | Each kind of line: its columns in order, and what it says.
help :: [Text]
help =
    [ described (map dueText every) questionColumns
        <> " A code is the first letter of the repo's name, X with none known, and the question's number. The run goes on without a parked one's answer."
    , described [unmovedKind] unmovedColumns
        <> " An answer given through chief, by the user or by chief itself. The run logged no work of its own since: its agent may not have read it, or works and logs nothing."
    , described [prKind] prColumns
        <> " Handed over ready, as the log claims: it may be merged since."
    , described (map endingText every) overColumns
        <> " The run is over, its session still open and leading no other run that goes on."
    ]
        <> [count.kind <> ": how many " <> count.means <> "." | count <- counts]

-- | These kinds of row and the columns they share.
described :: [Text] -> [Column from] -> Text
described kinds columns =
    Text.intercalate ", " kinds
        <> ": "
        <> Text.intercalate ", " (map (.name) columns)
        <> "."

row :: Row -> [Maybe Text]
row = \case
    QuestionRow open -> Just (dueText open.due) : cellsOf questionColumns open
    UnmovedRow relayed -> Just unmovedKind : cellsOf unmovedColumns relayed
    PrRow root _ url -> Just prKind : cellsOf prColumns (root, url)
    OverRow root lead ending _ -> Just (endingText ending) : cellsOf overColumns (root, lead)

cellsOf :: [Column from] -> from -> [Maybe Text]
cellsOf columns from = [column.cell from | column <- columns]

-- | A column of a kind of row: its name in the 'help', and its cell of a row.
data Column from = Column {name :: Text, cell :: from -> Maybe Text}

questionColumns :: [Column OpenQuestion]
questionColumns =
    map (of' (\open -> (open.root, open.question.qid))) namingColumns
        <> [Column "question kind" (Just . kindName . (.question.kind))]
        <> map (of' (.root)) rootColumns
        <> map (of' (.lead)) leadColumns
        <> [Column "text" (Just . oneLineText . (.question.text))]

unmovedColumns :: [Column Relayed]
unmovedColumns =
    map (of' (\relayed -> (relayed.root, relayed.question.qid))) namingColumns
        <> map (of' (.root)) rootColumns
        <> map (of' (.lead)) leadColumns
        <> [Column "decided by" (Just . byText . (.by))]

-- | What names a question: in this root run, by its id.
namingColumns :: [Column (Root, QId)]
namingColumns =
    [ Column "code" (Just . codeText . uncurry questionCode)
    , Column "question id" (Just . qidText . snd)
    ]

prColumns :: [Column (Root, Url)]
prColumns = map (of' fst) rootColumns <> [Column "url" (Just . urlText . snd)]

overColumns :: [Column (Root, Maybe Lead)]
overColumns = map (of' fst) rootColumns <> map (of' snd) leadColumns

rootColumns :: [Column Root]
rootColumns =
    [ Column "run" (Just . runIdText . (.run))
    , Column "flow" (Just . flowText . (.flow))
    , Column "repo" (fmap repoText . (.repo))
    ]

leadColumns :: [Column (Maybe Lead)]
leadColumns =
    [ of' (fmap (.session)) sessionColumn
    , Column "transcript" (fmap (Text.pack . absPathText) . (>>= (.transcript)))
    ]

sessionColumn :: Column (Maybe SessionId)
sessionColumn = Column "session" (fmap sessionText)

-- | The column, of a row that holds what it reads.
of' :: (row -> part) -> Column part -> Column row
of' part column = Column column.name (column.cell . part)

-- | A line that only counts: its kind, its count, and what it counts.
data Count = Count {kind :: Text, total :: Report -> Natural, means :: Text}

counts :: [Count]
counts =
    [ Count
        "silent"
        (.silent)
        ( "active runs with no question and no unmoved answer logged nothing for "
            <> tshow (whole (stallAfter / 60))
            <> " minutes"
        )
    , Count
        "older"
        (.older)
        ( "runs were over for more than "
            <> tshow (whole (overRowsKept / nominalDay))
            <> " days, their rows left out"
        )
    , Count "unreadable" (.unreadable) "runs this kernel cannot read"
    ]
  where
    whole :: NominalDiffTime -> Integer
    whole = round

prKind :: Text
prKind = "pr"

unmovedKind :: Text
unmovedKind = "unmoved"

byText :: RelayedBy -> Text
byText = \case
    ByTheUser -> "user"
    ByChief -> "chief"

dueText :: Due -> Text
dueText = \case
    DueNow -> "question"
    DueLater -> "parked"

endingText :: Ending -> Text
endingText =
    statusName . \case
        EndFinished -> FinishedCase
        EndStopped -> StoppedCase

every :: (Bounded a, Enum a) => [a]
every = [minBound ..]
