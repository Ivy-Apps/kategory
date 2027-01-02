{- | The commands that hand a run over and let its successor take it on:
their arguments and help. App runs what it reads.
-}
module Processes.Handover.View.Command (
    HandingOver (..),
    Review (..),
    handoverInfo,
    RelayAsk (..),
    LaunchSite (..),
    relayInfo,
) where

import Control.Applicative (many)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Codec (handoverReasonText)
import Numeric.Natural (Natural)
import Options.Applicative (ParserInfo)
import Options.Applicative qualified as Optparse
import Processes.Handover.Data.Derived.Relay (EndWait, endWaitName)
import Processes.Handover.Data.Stored.Handover (Handover (..))
import Shared.Arguments (
    named,
    parsedOr,
    rerunWith,
    runId,
    sub,
    textArgument,
    textOption,
 )
import Shared.Console (Failure)
import Shared.Stored.Fuel (choices, parseByName)
import Shared.Stored.Id (RunId)
import Shared.Stored.StepArtifact (NonBlank, parseNonBlank)
import Shared.Stored.Text (Verbatim, parseVerbatim)
import Text.Read (readMaybe)

-- | A handover, and whether its caller saw the list of what can move.
data HandingOver = HandingOver Handover Review

{- | Whether a handover's caller saw the list of what can move, which a
context handover prints first: a confirmation of the command, no fact of the
run, so no event stores it.
-}
data Review
    = -- | Not seen yet: the command line that confirms it, this argv with @--reviewed@.
      Unreviewed Text
    | Reviewed
    deriving stock (Eq, Show)

-- | @state handover@, for this argv: the line that confirms it is this argv with @--reviewed@.
handoverInfo :: [Text] -> ParserInfo (Either Failure HandingOver)
handoverInfo argv =
    Optparse.info
        ( ( \reason summary first' rest review ->
                (`HandingOver` review)
                    <$> ( Handover
                            <$> named "handover reason" (parseByName handoverReasonText) reason
                            <*> said "--summary" summary
                            <*> traverse (said "--next") (first' :| rest)
                            <*> pure mempty
                        )
          )
            <$> textOption "reason" (choices handoverReasonText) "why the agent hands over"
            <*> textOption "summary" "<s>" "where the work stands"
            <*> nextStep mempty
            <*> many (nextStep Optparse.hidden)
            <*> Optparse.flag
                (Unreviewed (rerunWith ["--reviewed"] argv))
                Reviewed
                ( Optparse.long "reviewed"
                    <> Optparse.help
                        "hand over now: without it a context handover only lists what can move and logs nothing; a user's or crash handover ignores it"
                )
        )
        (Optparse.progDesc "Hand the run over to a fresh agent")

-- | A fresh agent reads the handover's words alone: none may be blank.
said :: Text -> Text -> Either Failure Verbatim
said flag =
    parsedOr
        flag
        "a fresh agent resumes from it: one character at least that is no space"
        . parseVerbatim

nextStep :: Optparse.Mod Optparse.OptionFields Text -> Optparse.Parser Text
nextStep hiding =
    Optparse.strOption
        ( Optparse.long "next"
            <> Optparse.metavar "<step>"
            <> Optparse.help "a next step, once per step"
            <> hiding
        )

-- | A step of the relay from a run's session to the one that takes it on.
data RelayAsk
    = -- | Whether a successor session, started here by the launcher, may take the run on after its handover.
      SuccessorAt LaunchSite
    | -- | The predecessor session of this run ended, after its successor started.
      PredecessorGone RunId
    | -- | The relay's end step waits up to these seconds for what it awaits, in this run, else the worktree's.
      AwaitFor EndWait Natural (Maybe RunId)

-- | Where a launcher starts a successor: its tmux session and its platform.
data LaunchSite = LaunchSite {tmux :: NonBlank, platform :: NonBlank}
    deriving stock (Eq, Show)

relayInfo :: ParserInfo (Either Failure RelayAsk)
relayInfo =
    Optparse.info
        (Optparse.hsubparser (relaySuccessor <> relayEnded <> relayAwait))
        ( Optparse.progDesc
            "Let a fresh session take the run on after its handover, await it, or record its predecessor ended"
        )

relaySuccessor :: Optparse.Mod Optparse.CommandFields (Either Failure RelayAsk)
relaySuccessor =
    sub
        "successor"
        "Whether a successor session may start, recorded: exit 0 lets the launcher start it, under the name and in the directory its session name: and successor dir: lines name"
        ( (\tmux platform -> SuccessorAt <$> (LaunchSite <$> tmux <*> platform))
            <$> launcherField "tmux-session" "<session>" "the tmux session it runs in"
            <*> launcherField "platform" "<platform>" "the platform it starts on"
        )

relayEnded :: Optparse.Mod Optparse.CommandFields (Either Failure RelayAsk)
relayEnded =
    sub
        "ended"
        "The run's predecessor session ended, after its successor started"
        (fmap PredecessorGone . runId <$> textArgument "<run>")

relayAwait :: Optparse.Mod Optparse.CommandFields (Either Failure RelayAsk)
relayAwait =
    sub
        "await"
        "Wait until the successor bound the run, or the predecessor's turn ended, read only: exit 0 once it holds; exit 1 when the seconds run out"
        ( ( \wait seconds run ->
                AwaitFor
                    <$> named "wait" (parseByName endWaitName) wait
                    <*> secondsOf seconds
                    <*> traverse runId run
          )
            <$> textArgument (choices endWaitName)
            <*> textOption "seconds" "<n>" "the longest it waits"
            <*> Optparse.optional
                (textOption "run" "<run>" "the run, which may have moved; else the worktree's")
        )

launcherField ::
    String -> Text -> String -> Optparse.Parser (Either Failure NonBlank)
launcherField flag meta about =
    ( \raw ->
        parsedOr
            ("--" <> Text.pack flag <> " " <> raw)
            "one line, not blank"
            (parseNonBlank raw)
    )
        <$> textOption flag meta about

secondsOf :: Text -> Either Failure Natural
secondsOf raw =
    parsedOr
        ("--seconds " <> raw)
        "whole seconds, from 0"
        (readMaybe (Text.unpack raw))
