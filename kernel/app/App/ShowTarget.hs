{- | What @state show@ prints when it is asked for more than this worktree's
run: any run in one page, one of its parts, or one of its lines.
-}
module App.ShowTarget (
    ShowTarget (..),
    showTarget,
    targetCommand,
    lineCommand,
    parseCursorOr,
) where

import App.Argument (runId)
import App.RunPart (Part, partCommand, partName, summaryCommand)
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Handover.Api (
    Cursor (..),
    LogPoint (..),
    atCursor,
    parseCursor,
    storedLoad,
 )
import Shared.Console (Exit (BadInput), Failure (..))
import Shared.Stored.Fuel (choices, parseByNameAnyCase)
import Shared.Stored.Id (EventRef (..), RunId, parseEventRef)
import Shared.Stored.Words (tshow)

-- | A summary is one page, so it takes no cursor.
data ShowTarget
    = SummaryOf RunId
    | PartOf RunId Part (Maybe Cursor)
    | LineOf EventRef (Maybe Cursor)
    deriving stock (Eq, Show)

-- | The target of a @<run>@ or @<run:seq>@, a @<part>@ and a @--page@ as typed.
showTarget :: Text -> Maybe Text -> Maybe Text -> Either Failure ShowTarget
showTarget raw typedPart typedPage
    | Text.elem ':' raw = lineOf =<< orRefused badLine (parseEventRef raw)
    | otherwise = runOf =<< runId raw
  where
    lineOf ref = case typedPart of
        Nothing -> LineOf ref <$> traverse (pageOfLine ref) typedPage
        Just part -> Left (partOfLine ref part)
    pageOfLine ref page = do
        cursor <- parseCursorOr (lineCommand ref) page
        if cursor.at.seq < ref.seq then Left (beforeLine ref page) else Right cursor
    runOf run = case (typedPart, typedPage) of
        (Nothing, Nothing) -> Right (SummaryOf run)
        (Nothing, Just page) -> Left (pageOfSummary run page)
        (Just name, _) -> do
            part <- orRefused (noPart run name) (parseByNameAnyCase partName name)
            PartOf run part <$> traverse (parseCursorOr (partCommand run part)) typedPage
    orRefused refusal = maybe (Left refusal) Right
    badLine =
        refused
            ("line " <> raw)
            "a line is named <run:seq>, as state resume prints it"
            "state help"
    beforeLine ref page =
        refused
            ("--page " <> page)
            ("its log point is before line " <> tshow ref.seq <> ", which the page is of")
            (lineCommand ref Nothing)
    partOfLine ref part =
        refused
            (raw <> " with " <> part)
            "a part is of a run, and a <run:seq> names one line"
            (lineCommand ref Nothing)
    pageOfSummary run page =
        refused
            ("--page " <> page <> " without a part")
            ("a run's summary is one page; its parts are " <> choices partName)
            (summaryCommand run)
    noPart run name =
        refused
            ("no part " <> name)
            ("one of " <> choices partName)
            (summaryCommand run)

-- | The command that prints a target.
targetCommand :: ShowTarget -> Text
targetCommand = \case
    SummaryOf run -> summaryCommand run
    PartOf run part cursor -> partCommand run part cursor
    LineOf ref cursor -> lineCommand ref cursor

lineCommand :: EventRef -> Maybe Cursor -> Text
lineCommand = atCursor . storedLoad

-- | A @--page@ as typed, given the command it follows, which the refusal names without one.
parseCursorOr :: (Maybe Cursor -> Text) -> Text -> Either Failure Cursor
parseCursorOr command raw = maybe (Left notCursor) Right (parseCursor raw)
  where
    notCursor =
        refused
            ("--page " <> raw)
            "a page is <n>@<seq>: its number and a line's number in the log, both from 1"
            (command Nothing)

refused :: Text -> Text -> Text -> Failure
refused what why fix = Failure BadInput what why (pure fix)
