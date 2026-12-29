{- | Which acts of chief wait until its session has every page of the handover
it took over, and how one is refused until then.
-}
module App.ChiefHold (waitsForPages, pageFirst) where

import Data.Maybe (isNothing)
import Data.Text (Text)
import Processes.Chief.Api (ChiefStep (..))
import Processes.Handover.Api (PageDue (..))
import Shared.Console (Exit (BadInput), Failure (..))
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.Words (tshow)

{- | An act that can't be undone waits. A command that only reads, or that
records an act already done, never does: held, it would lose that act.
-}
waitsForPages :: ChiefStep -> Bool
waitsForPages = \case
    MergeChief _ _ -> True
    StartNew _ -> True
    StartRound _ -> True
    StartItem _ -> True
    StartRevive _ -> True
    StartAdmin _ -> True
    -- It opens a pull request, which GitHub never deletes.
    DraftItem _ _ -> True
    TellRun {} -> True
    AnswerChief _ -> True
    CloseIssue _ -> True
    ArchiveDead -> True
    -- With no end to record it only reads, but its caller then ends the session.
    ArchiveRun _ ended -> isNothing ended
    CheckChief -> False
    LogLaunch _ _ -> False
    LogRevive {} -> False
    LogRound _ -> False
    OpenChief _ -> False
    ListActs -> False
    WatchChief -> False
    SeeItems _ -> False
    TakeItem _ -> False
    -- Both only write to chief's own log.
    ActOnItem _ _ -> False
    SwitchMode _ -> False

-- | The refusal of an act while this page of the run is due, given the shell line that prints it.
pageFirst :: RunId -> Text -> PageDue -> Failure
pageFirst run command owed =
    Failure
        BadInput
        ( "page "
            <> tshow owed.number
            <> " of the handover of run "
            <> runIdText run
            <> " is due"
        )
        "an act that can't be undone waits until this session has every page"
        (pure command)
