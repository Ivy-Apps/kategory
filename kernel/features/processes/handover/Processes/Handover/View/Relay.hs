-- | The commands that start a successor and end the session that handed over.
module Processes.Handover.View.Relay (
    launchLine,
    endingCommand,
    relayOutcome,
) where

import Data.Text (Text)
import Numeric.Natural (Natural)
import Processes.Handover.Data.Derived.Relay (Ending (..))
import Processes.Handover.Data.Derived.Relay qualified as Relay
import Processes.Handover.Data.Stored.SelfResume (RelayRefusal (..))
import Processes.Handover.Logic.Relay qualified as Relay
import Run.Commands (reopenInit, resumeInit)
import Shared.Console (Exit (..), Failure (..))
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.StepArtifact (NonBlank, nonBlankText)
import Shared.Stored.Words (tshow)

{- | The line that runs the launcher: @<launcher> <run> <restart> '<prompt>'@,
the prompt the successor starts with (@/engineer resume <run>@). The
launcher asks @state relay successor@ before it starts one, which names its
session ('Processes.Handover.Logic.Title.sessionTitle'). The prompt holds no quote.
-}
launchLine :: Text -> Text -> Natural -> Text -> Text
launchLine launcher run restart prompt =
    launcher <> " " <> run <> " " <> tshow restart <> " '" <> prompt <> "'"

{- | The command that ends a session that handed its run over, and what
running it means: the launch line, else @state show@ and who resumes.
-}
endingCommand :: Ending -> (Text, Text)
endingCommand = \case
    Launches line ->
        ( line
        , "the handover is recorded: this starts the successor session, which takes the run on, then ends this one"
        )
    UserResumes prompt ->
        ( "state show"
        , "the handover is recorded: end this session and tell the user to resume the run in a fresh one with `"
            <> prompt
            <> "`"
        )
    EndsByHand ->
        ( "state show"
        , "the handover is recorded: end this session, a fresh one takes the run on"
        )

-- | What @state relay successor@ prints, or why it refuses.
relayOutcome ::
    RunId -> (Natural -> NonBlank) -> Relay.Relay -> Either Failure Text
relayOutcome run title = \case
    Relay.Relay n ->
        Right
            ( "relay: restart "
                <> tshow n
                <> " of run "
                <> runIdText run
                <> "\nsession name: "
                <> nonBlankText (title n)
                <> "\nresume with: "
                <> resumeInit run
                <> "\n"
            )
    Relay.NothingToRelay ->
        Left
            ( Failure
                BadInput
                ("no handover to relay in run " <> runIdText run)
                "a successor starts once per handover"
                ( pure
                    "state handover --reason context --summary \"<s>\" --next \"<step>\", then rerun"
                )
            )
    Relay.Refuse why ->
        Left
            ( uncurry
                (Failure BadInput ("no successor for run " <> runIdText run))
                (refusalOf why)
            )
  where
    refusalOf = \case
        StoppedRun ->
            ( "the run is stopped (state stop)"
            , pure ("the user resumes it by hand, if at all: " <> reopenInit run "\"<why>\"")
            )
        FinishedRun -> ("the run finished", pure "nothing to resume")
        AgentsAtWork ->
            ( "agents are at work: a fresh session would lose them"
            , pure "wait for their hand-backs, record them, then rerun"
            )
        RestartCap ->
            ( "the run restarted " <> tshow Relay.maxRestarts <> " times, the most it relays"
            , pure ("ask the user: they resume it by hand with " <> resumeInit run)
            )
