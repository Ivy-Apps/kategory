-- | What a starting session is told of its run's pages.
module Processes.Handover.View.SessionStart (sessionStartLines) where

import Data.Maybe (maybeToList)
import Data.Text (Text)
import Processes.Handover.Data.Derived.Takeover (PageDue (..))
import Processes.Handover.View.Page (resumeCommand)
import Shared.Stored.Id (RunId)
import Shared.Stored.Trigger (StartSource (..))
import Shared.Stored.Words (tshow)

{- | The page this session has due, and after a compaction the command that prints
what the session read before it.
-}
sessionStartLines :: RunId -> StartSource -> Maybe PageDue -> [Text]
sessionStartLines run source owed = dropped <> maybeToList (dueLine <$> owed)
  where
    dueLine page = "page " <> tshow page.number <> " is due: run state next"
    dropped = case source of
        Compact ->
            [ "a compaction dropped what you read of this run: "
                <> resumeCommand (Just run) Nothing
                <> " prints it again"
            ]
        Startup -> []
        Resumed -> []
        Clear -> []
