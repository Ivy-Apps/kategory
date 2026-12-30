{- | What the old side does next. Pure: each 'LaunchAction' but the last holds
what follows once the shell has run it, so every choice is made here.

The law: the user reads the resume command only while no next agent can start.
So once a ticket may exist, only its withdrawal ends the launch. And one relay of
a handover runs at a time: another's ticket could come after any look for it.
-}
module Processes.Relay.Logic.Launch (
    Order (..),
    LaunchAction (..),
    Check (..),
    Withdrawal (..),
    Found (..),
    Ending (..),
    WhyNot (..),
    launch,
    withdrawal,
    endingExit,
    agentCommand,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Processes.Relay.Data.Derived.Answer (Answer (..))
import Processes.Relay.Data.Derived.Backend (Backend (..), Command (..))
import Processes.Relay.Data.Derived.Environment (Name, RawEnvironment)
import Processes.Relay.Data.Derived.Host (Place, Tab (..), WorkspaceId)
import Processes.Relay.Data.Derived.Process (Process)
import Processes.Relay.Data.Derived.Successor (Asked (..), Successor (..))
import Processes.Relay.Data.Derived.Ticket (Ticket (..))
import Processes.Relay.Logic.Flags (flagArguments)
import Processes.Relay.Logic.Inside (Doubt, Inside (..))
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Id (RunId)
import Shared.Stored.StepArtifact (NonBlank, nonBlankText)

-- | No Show: its environment holds the user's tokens.
data Order = Order
    { run :: RunId
    , environment :: Map Name Text
    -- ^ What the next agent inherits.
    , agent :: NonBlank -> Command
    -- ^ The next agent's command, given its session's name.
    , tabCommand :: Command
    -- ^ What the tab runs: it takes the ticket.
    }

data LaunchAction
    = -- | Held until this relay ends. False: another relay of the handover has it.
      TakeLock (Bool -> LaunchAction)
    | -- | The folder the relay runs in. Nothing: it is not UTF-8.
      FindRunFolder (Maybe AbsPath -> LaunchAction)
    | -- | The old agent, when its id is one above the relay.
      FindOld (Maybe Process -> LaunchAction)
    | AskInside (Inside Place -> LaunchAction)
    | AskWorkspace Place (Answer WorkspaceId -> LaunchAction)
    | -- | In the next agent's exact environment.
      CheckLogin (Check -> LaunchAction)
    | -- | A deletion that fails shows in the look that follows.
      RemoveTicket LaunchAction
    | FindTicket (Found -> LaunchAction)
    | FindTaken (Found -> LaunchAction)
    | -- | Run @state relay successor@, in the run's folder.
      AskState (Asked -> LaunchAction)
    | Trust AbsPath (Check -> LaunchAction)
    | -- | False when it could not be written whole, or one is there.
      WriteTicket Ticket (Bool -> LaunchAction)
    | OpenTab Place Tab (Answer () -> LaunchAction)
    | -- | Until the ticket is gone, or the open limit is over.
      AwaitTaken LaunchAction
    | End Ending

-- | A program that says yes by exit 0.
data Check
    = Passed
    | Failed
    | -- | It did not end in time.
      NoVerdict
    deriving stock (Eq, Show)

-- | What became of the ticket.
data Withdrawal
    = -- | Neither file is there: no tab can start an agent.
      Withdrawn
    | Taken
    | -- | An error other than "no such file": a tab may still take it.
      NotKnown
    deriving stock (Eq, Show)

-- | A file, as one system call saw it. Absent only by "no such file".
data Found = There | Absent | Unsure
    deriving stock (Bounded, Enum, Eq, Show)

data Ending
    = -- | In the tab with this label.
      Started NonBlank
    | -- | By an earlier relay of the same handover, or one that still runs.
      AlreadyStarted
    | -- | No agent can start: the only one that gives the resume command.
      NoAgent WhyNot
    | -- | @state@ refused, in its words.
      StateRefused (NonEmpty NonBlank)
    | MayHaveStarted
    deriving stock (Eq, Show)

data WhyNot
    = -- | The run's id fits no file name, so there is no 'LaunchName'.
      RunUnfit
    | FolderNotUtf8
    | -- | The variable names no process above the relay.
      NoOldAgent
    | NotInside
    | InsideUnclear Doubt
    | NoWorkspace
    | LoggedOut
    | LoginSilent
    | StateSilent
    | NotTrusted
    | TrustSilent
    | NoTicket
    | TabRefused
    | -- | In time, or it could not enter the folder.
      TabTookNothing
    deriving stock (Eq, Show)

{- | It looks for the ticket before any check: once a tab took it, no later check may give
the resume command. A ticket found there is of a relay that was cut, or still
waits: it then reads its ticket as withdrawn. @state@ refuses a second launch.
-}
launch :: Order -> LaunchAction
launch order = TakeLock $ \case
    False -> End AlreadyStarted
    True -> withdraw $ \case
        Taken -> End AlreadyStarted
        NotKnown -> End MayHaveStarted
        Withdrawn -> checked order

checked :: Order -> LaunchAction
checked order =
    FindRunFolder . orNoAgent FolderNotUtf8 $ \runFolder ->
        FindOld . orNoAgent NoOldAgent $ \old ->
            AskInside $ \case
                Outside -> noAgent NotInside
                Unknown doubt -> noAgent (InsideUnclear doubt)
                Inside place -> AskWorkspace place $ \case
                    Clear workspace -> CheckLogin $ \case
                        Failed -> noAgent LoggedOut
                        NoVerdict -> noAgent LoginSilent
                        Passed -> asked order runFolder old place workspace
                    Refused _ -> noAgent NoWorkspace
                    Gone -> noAgent NoWorkspace
                    Unclear _ -> noAgent NoWorkspace
  where
    orNoAgent why = maybe (noAgent why)

asked :: Order -> AbsPath -> Process -> Place -> WorkspaceId -> LaunchAction
asked order runFolder old place workspace = AskState $ \case
    Refuses why -> End (StateRefused why)
    NoAnswer -> noAgent StateSilent
    Goes next -> Trust next.folder $ \case
        Failed -> noAgent NotTrusted
        NoVerdict -> noAgent TrustSilent
        Passed -> opened next.sessionName (ticketOf next) place (tabOf next)
  where
    ticketOf next =
        Ticket
            { run = order.run
            , runFolder
            , nextFolder = next.folder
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

opened :: NonBlank -> Ticket -> Place -> Tab -> LaunchAction
opened label ticket place tab = WriteTicket ticket $ \case
    -- A part of it may be there.
    False -> withdrawn NoTicket
    True -> OpenTab place tab $ \case
        Refused _ -> withdrawn TabRefused
        Gone -> withdrawn TabRefused
        Clear () -> AwaitTaken (withdrawn TabTookNothing)
        Unclear _ -> AwaitTaken (withdrawn TabTookNothing)
  where
    withdrawn why = withdraw $ \case
        Withdrawn -> noAgent why
        Taken -> End (Started label)
        NotKnown -> End MayHaveStarted

noAgent :: WhyNot -> LaunchAction
noAgent = End . NoAgent

{- | The ticket first, the taken file second: a claim between the two looks is
then seen, the other way round missed.
-}
withdraw :: (Withdrawal -> LaunchAction) -> LaunchAction
withdraw next =
    RemoveTicket . FindTicket $ \ticket ->
        FindTaken (next . withdrawal ticket)

-- | Given the ticket after its deletion, then the taken file.
withdrawal :: Found -> Found -> Withdrawal
withdrawal ticket taken = case (ticket, taken) of
    (_, There) -> Taken
    (Absent, Absent) -> Withdrawn
    (Absent, Unsure) -> NotKnown
    (There, _) -> NotKnown
    (Unsure, _) -> NotKnown

{- | The exit code, as @grep@ has them: 0 yes, 1 no, 2 not known. 1 comes with
the resume command.
-}
endingExit :: Ending -> Int
endingExit = \case
    Started _ -> 0
    NoAgent _ -> 1
    AlreadyStarted -> 2
    StateRefused _ -> 2
    MayHaveStarted -> 2

-- | From the old agent's whole environment, as a flag's rule may read any of it.
agentCommand :: Backend -> RawEnvironment -> Text -> NonBlank -> Command
agentCommand backend environment prompt sessionName =
    backend.command
        { arguments =
            backend.command.arguments
                <> flagArguments backend.flags sessionName environment
                <> [prompt]
        }
