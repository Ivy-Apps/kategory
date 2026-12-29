{- | The read side of the store (#552 s9): @state report@'s fixed reports
and @state sql@'s read-only SELECT, as the command line asks for them. Only
these read the projections; a command that decides reads the fold.
-}
module Engine.Store.Query (
    Report (..),
    reportName,
    Window (..),
    parseSince,
    parseUntil,
    DecisionsForm (..),
    Range (..),
    Period (..),
    periodName,
    Bounds (..),
    boundsAt,
    Group (..),
    groupName,
    SqlRefusal (..),
) where

import Control.Applicative ((<|>))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (
    Day,
    NominalDiffTime,
    UTCTime (..),
    addDays,
    addUTCTime,
    nominalDay,
    zonedTimeToUTC,
 )
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Engine.Store.Relation (Relation)
import Shared.Stored.Id (RunId)

{- | A fixed report: its columns are the body's table (#552 slice 6). The
gaps report has its own command, as it also prints JSON and filters by repo.
-}
data Report
    = RunsReport
    | StepsReport
    | SignalsReport
    | FeedbackReport
    | WaitsReport
    deriving stock (Eq, Show, Enum, Bounded)

-- | The report's name on the command line.
reportName :: Report -> Text
reportName = \case
    RunsReport -> "runs"
    StepsReport -> "steps"
    SignalsReport -> "signals"
    FeedbackReport -> "feedback"
    WaitsReport -> "waits"

{- | The rows a report keeps: at or after this time, by the row's own time,
and of this run, each when given.
-}
data Window = Window {since :: Maybe UTCTime, run :: Maybe RunId}
    deriving stock (Eq, Show)

{- | What @state report decisions@ prints: the table of this window's lines, or
the block for the PR of this run, of its whole tree.
-}
data DecisionsForm = DecisionsTable Window | DecisionsBlock RunId
    deriving stock (Eq, Show)

{- | A @--since@: an RFC 3339 s5.6 date-time, or a full-date, the start of that
UTC day.
-}
parseSince :: Text -> Maybe UTCTime
parseSince = parseBound id

{- | An @--until@: an RFC 3339 s5.6 date-time, or a full-date, the start of the
next UTC day. 'Bounds' leaves its until out, so that whole day is in.
-}
parseUntil :: Text -> Maybe UTCTime
parseUntil = parseBound (addDays 1)

{- | A full-date is the start of the UTC day this function gives for it. A
date-time takes any offset and any fraction, as UTC. A fraction past the
millisecond rounds up, as the store keeps whole milliseconds: a row stored at
a millisecond before the time is before it still.
-}
parseBound :: (Day -> Day) -> Text -> Maybe UTCTime
parseBound startDay raw =
    startOf . startDay <$> iso8601ParseM text
        -- time's ISO 8601 format for a zoned time takes an offset only: Z is UTC's.
        <|> roundedUp <$> (iso8601ParseM text <|> zonedTimeToUTC <$> iso8601ParseM text)
  where
    text = Text.unpack raw
    startOf day = UTCTime day 0
    roundedUp =
        posixSecondsToUTCTime
            . (\s -> fromInteger (ceiling (s * 1000)) / 1000)
            . utcTimeToPOSIXSeconds

{- | The model requests the usage report sums, by each request's own time,
as the command line names them: between two times, each bound open when not
given, or a trailing period before now.
-}
data Range = Between (Maybe UTCTime) (Maybe UTCTime) | Trailing Period
    deriving stock (Eq, Show)

-- | A trailing @--window@: the last 5 hours, or the last 7 days.
data Period = FiveHours | Week
    deriving stock (Eq, Show, Enum, Bounded)

-- | The period's name on the command line.
periodName :: Period -> Text
periodName = \case
    FiveHours -> "5h"
    Week -> "week"

{- | A range as absolute times: at or after @since@ and before @until@, each
when given. The until is exclusive, so two ranges meeting at a time split
the requests between them, none counted twice.
-}
data Bounds = Bounds {since :: Maybe UTCTime, until :: Maybe UTCTime}
    deriving stock (Eq, Show)

-- | The range's bounds at this time, now: a trailing period ends at none.
boundsAt :: UTCTime -> Range -> Bounds
boundsAt now = \case
    Between from to -> Bounds from to
    Trailing period -> Bounds (Just (addUTCTime (negate (lengthOf period)) now)) Nothing
  where
    lengthOf :: Period -> NominalDiffTime
    lengthOf = \case
        FiveHours -> 5 * 3600
        Week -> 7 * nominalDay

-- | A key the usage report sums its requests by: @--by@ lists them in its columns' order.
data Group = ByRole | ByStep | ByModel | ByEffort
    deriving stock (Eq, Show, Enum, Bounded)

-- | The group's name on the command line, and its column of @v_usage@.
groupName :: Group -> Text
groupName = \case
    ByRole -> "role"
    ByStep -> "step"
    ByModel -> "model"
    ByEffort -> "effort"

-- | Why @state sql@ runs no statement.
data SqlRefusal
    = -- | A guard denied it: it would write, attach, run a PRAGMA or recurse.
      SqlNotReadOnly
    | -- | It holds no statement, or more than one.
      SqlNotOneStatement
    | -- | SQLite could not run it, in SQLite's words.
      SqlError Text
    | -- | It names a column or table the store does not hold, in SQLite's words: what it holds.
      SqlUnknownName Text [Relation]
    deriving stock (Eq, Show)
