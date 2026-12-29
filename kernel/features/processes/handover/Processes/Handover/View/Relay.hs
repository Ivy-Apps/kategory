-- | The commands that start a successor and end the session that handed over.
module Processes.Handover.View.Relay (
    launchLine,
    endingCommand,
) where

import Data.Text (Text)
import Numeric.Natural (Natural)
import Processes.Handover.Data.Derived.Relay (Ending (..))
import Shared.Stored.Words (tshow)

{- | The line that runs the launcher: @<launcher> <run> <restart> '<prompt>'@,
the prompt the successor starts with (@/engineer resume <run>@). The
launcher asks @state relay successor@ before it starts one, which names its
session ('sessionTitle'). The prompt holds no quote.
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
