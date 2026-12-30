{- | What the old side does next. Pure: each 'LaunchAction' but the last holds
what follows once the shell has run it, so every choice is made here.

The law: the user reads the resume command only while no next agent can start.
So once a ticket may exist, only its withdrawal ends the launch.
-}
module Processes.Relay.Logic.Launch (
    Order (..),
    LaunchAction (..),
    Withdrawal (..),
    Ending (..),
    WhyNot (..),
    launch,
    endingExit,
    agentCommand,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Processes.Relay.Data.Derived.Answer (Answer (..))
import Processes.Relay.Data.Derived.Backend (Backend (..), Command (..))
import Processes.Relay.Data.Derived.Environment (Name, RawEnvironment)
import Processes.Relay.Data.Derived.Host (Tab (..), WorkspaceId)
import Processes.Relay.Data.Derived.Process (Process)
import Processes.Relay.Data.Derived.Successor (Asked (..), Successor (..))
import Processes.Relay.Data.Derived.Ticket (LaunchName, Ticket (..))
import Processes.Relay.Logic.Flags (flagArguments)
import Processes.Relay.Logic.Inside (Doubt, Inside (..))
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Id (RunId)
import Shared.Stored.StepArtifact (NonBlank, nonBlankText)
import System.Exit (ExitCode (..))

-- | No Show: its environment holds the user's tokens.
data Order = Order
    { name :: LaunchName
    , run :: RunId
    , environment :: Map Name Text
    -- ^ What the next agent inherits.
    , agent :: NonBlank -> Command
    -- ^ The next agent's command, given its session's name.
    , tabCommand :: Command
    -- ^ What the tab runs: it takes the ticket.
    }

data LaunchAction
    = -- | The folder the relay runs in. Nothing: it is not UTF-8.
      FindRunFolder (Maybe AbsPath -> LaunchAction)
    | -- | The old agent, when its id is one above the relay.
      FindOld (Maybe Process -> LaunchAction)
    | AskInside (Inside () -> LaunchAction)
    | AskWorkspace (Answer WorkspaceId -> LaunchAction)
    | -- | In the next agent's exact environment.
      CheckLogin (Bool -> LaunchAction)
    | -- | Delete the ticket, then look what became of it.
      Withdraw (Withdrawal -> LaunchAction)
    | -- | Run @state relay successor@, in the run's folder.
      AskState (Asked -> LaunchAction)
    | Trust AbsPath (Bool -> LaunchAction)
    | -- | False when it could not be written whole, or one is there.
      WriteTicket Ticket (Bool -> LaunchAction)
    | OpenTab Tab (Answer () -> LaunchAction)
    | -- | Until the ticket is gone, or the open limit is over.
      AwaitTaken LaunchAction
    | End Ending

{- | What became of the ticket. Look at the ticket first and at the taken file
second: a claim between the two looks is then seen, the other way round missed.
-}
data Withdrawal
    = -- | Neither file is there: no tab can start an agent.
      Withdrawn
    | Taken
    | -- | An error other than "no such file": a tab may still take it.
      NotKnown
    deriving stock (Bounded, Enum, Eq, Show)

data Ending
    = Started
    | -- | By an earlier relay of the same handover.
      AlreadyStarted
    | -- | No agent can start: the only one that gives the resume command.
      NoAgent WhyNot
    | -- | @state@ refused, in its words.
      StateRefused Text
    | MayHaveStarted
    deriving stock (Eq, Show)

data WhyNot
    = FolderNotUtf8
    | -- | The variable names no process above the relay.
      NoOldAgent
    | NotInside
    | InsideUnclear Doubt
    | NoWorkspace
    | LoggedOut
    | StateSilent
    | NotTrusted
    | NoTicket
    | TabRefused
    | -- | In time, or it could not enter the folder.
      TabTookNothing
    deriving stock (Eq, Show)

launch :: Order -> LaunchAction
launch order =
    FindRunFolder . orNoAgent FolderNotUtf8 $ \runFolder ->
        FindOld . orNoAgent NoOldAgent $ \old ->
            AskInside $ \case
                Outside -> noAgent NotInside
                Unknown doubt -> noAgent (InsideUnclear doubt)
                Inside () -> AskWorkspace $ \case
                    Clear workspace -> CheckLogin $ \case
                        False -> noAgent LoggedOut
                        True -> claimed order runFolder old workspace
                    Refused _ -> noAgent NoWorkspace
                    Gone -> noAgent NoWorkspace
                    Unclear _ -> noAgent NoWorkspace
  where
    orNoAgent why = maybe (noAgent why)

{- | A ticket found here is of a relay that was cut, or still waits: it then
reads its ticket as withdrawn. @state@ refuses a second launch.
-}
claimed :: Order -> AbsPath -> Process -> WorkspaceId -> LaunchAction
claimed order runFolder old workspace = Withdraw $ \case
    Taken -> End AlreadyStarted
    NotKnown -> End MayHaveStarted
    Withdrawn -> AskState $ \case
        Refuses why -> End (StateRefused why)
        NoAnswer -> noAgent StateSilent
        Goes next -> Trust next.folder $ \case
            False -> noAgent NotTrusted
            True -> opened (ticketOf next) (tabOf next)
  where
    ticketOf next =
        Ticket
            { name = order.name
            , run = order.run
            , runFolder
            , nextFolder = next.folder
            , sessionName = next.sessionName
            , command = order.agent next.sessionName
            , sent = Map.keysSet order.environment
            , old
            }
    tabOf next =
        Tab
            { workspace
            , label = nonBlankText next.sessionName
            , folder = next.folder
            , command = order.tabCommand
            , environment = order.environment
            }

opened :: Ticket -> Tab -> LaunchAction
opened ticket tab = WriteTicket ticket $ \case
    -- A part of it may be there.
    False -> withdrawn NoTicket
    True -> OpenTab tab $ \case
        Refused _ -> withdrawn TabRefused
        Gone -> withdrawn TabRefused
        Clear () -> AwaitTaken (withdrawn TabTookNothing)
        Unclear _ -> AwaitTaken (withdrawn TabTookNothing)

withdrawn :: WhyNot -> LaunchAction
withdrawn why = Withdraw $ \case
    Withdrawn -> noAgent why
    Taken -> End Started
    NotKnown -> End MayHaveStarted

noAgent :: WhyNot -> LaunchAction
noAgent = End . NoAgent

-- | As @grep@ does: 0 yes, 1 no, 2 not known. 1 comes with the resume command.
endingExit :: Ending -> ExitCode
endingExit = \case
    Started -> ExitSuccess
    NoAgent _ -> ExitFailure 1
    AlreadyStarted -> ExitFailure 2
    StateRefused _ -> ExitFailure 2
    MayHaveStarted -> ExitFailure 2

-- | From the old agent's whole environment, as a flag's rule may read any of it.
agentCommand :: Backend -> RawEnvironment -> Text -> NonBlank -> Command
agentCommand backend environment prompt sessionName =
    backend.command
        { arguments =
            backend.command.arguments
                <> flagArguments backend.flags sessionName environment
                <> [prompt]
        }
