module Processes.Relay.Logic.LaunchSpec (spec) where

import Data.ByteString qualified as ByteString
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Text qualified as Text
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Relay.Data.Derived.Answer
import Processes.Relay.Data.Derived.Backend
import Processes.Relay.Data.Derived.Environment (knownName)
import Processes.Relay.Data.Derived.Host (WorkspaceId (..))
import Processes.Relay.Data.Derived.Process (Process (..), StartTime (..))
import Processes.Relay.Data.Derived.Successor
import Processes.Relay.Data.Derived.Ticket (Ticket, launchName)
import Processes.Relay.Logic.Inside (Doubt (..), Inside (..))
import Processes.Relay.Logic.Launch
import Processes.Relay.Logic.Tab (TabAction (..), tab)
import Processes.Relay.Testlib.ProcessGen (knownPid)
import Processes.Relay.Testlib.TicketGen (mostly)
import Processes.Relay.View.Messages (endingText, resumeText)
import Processes.Relay.View.Ticket (ticketBytes)
import Shared.Stored.Artifact (AbsPath, absPath)
import Shared.Stored.Id (parseRunId)
import Shared.Stored.StepArtifact (knownNonBlank)
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the relay and its tab, at any pace" $ do
        it "give the resume command exactly when no agent starts" . hedgehog $ do
            world <- forAll (raced (launch order))

            cover 10 "started" (world.ending == Started)
            cover 5 "withdrawn from an open tab" (world.ending == NoAgent TabTookNothing)
            cover 1 "refused" (world.ending == NoAgent TabRefused)
            cover 5 "no tab asked for" (world.opens == 0)
            (world.ending == Started) === (world.agents == 1)
            assert (world.opens <= 1 && world.agents <= 1)

        it "write no variable's value to the ticket" . hedgehog $ do
            world <- forAll (raced (launch order))

            let written = map ticketBytes world.tickets

            cover 20 "a ticket" (not (null written))
            assert (all ("TOKEN" `ByteString.isInfixOf`) written)
            assert (not (any ("s3cret" `ByteString.isInfixOf`) written))

    describe "a ticket whose fate is not known" $
        it "never gives the resume command" $
            map (\fate -> endingOf fate (launch order)) [minBound ..]
                `shouldBe` [NoAgent TabTookNothing, AlreadyStarted, MayHaveStarted]

    describe "an ending" $ do
        it "exits 1 with the resume command, and never gives it with another code" $
            for_ endings $ \(ending, code) -> do
                endingExit ending `shouldBe` code
                (resumeText prompt `Text.isInfixOf` endingText prompt ending)
                    `shouldBe` (code == ExitFailure 1)

        it "passes the words of state on" $
            endingText prompt (StateRefused "why") `shouldBe` "why"

    it "starts the agent with the backend's arguments, the flags, then the prompt" $
        (agentCommand backend [("MODE", "auto")] prompt (knownNonBlank "fix it")).arguments
            `shouldBe` ["--settings", "s.json", "--mode", "auto", "--name", "fix it", prompt]
  where
    prompt = "/engineer resume r"
    endings =
        [ (Started, ExitSuccess)
        , (NoAgent LoggedOut, ExitFailure 1)
        , (AlreadyStarted, ExitFailure 2)
        , (StateRefused "why", ExitFailure 2)
        , (MayHaveStarted, ExitFailure 2)
        ]
    backend =
        Backend
            { command = Command {program = folder, arguments = ["--settings", "s.json"]}
            , login = "auth" :| []
            , pidVariable = knownName "PID"
            , drops = mempty
            , flags =
                Map.fromList
                    [ (knownNonBlank "--name", FromSessionName Always)
                    , (knownNonBlank "--mode", FromVariable (knownName "MODE" :| []))
                    ]
            , trust = folder
            , limits = Limits {open = 1, answer = 1, idle = 1, end = 1, poll = 1}
            }

order :: Order
order =
    Order
        { name = fromJust (launchName run 2)
        , run
        , environment = Map.fromList [(knownName "TOKEN", "s3cret")]
        , agent = const (Command {program = folder, arguments = []})
        , tabCommand = Command {program = folder, arguments = ["tab"]}
        }
  where
    run = fromJust (parseRunId "r")

folder :: AbsPath
folder = fromJust (absPath "/work")

-- | Every answer good, each withdrawal after the first one with this result.
endingOf :: Withdrawal -> LaunchAction -> Ending
endingOf fate = go
  where
    go = \case
        Withdraw next -> case next Withdrawn of
            End ending -> if fate == Withdrawn then ending else ended (next fate)
            later -> if fate == Taken then ended (next Taken) else go later
        FindRunFolder next -> go (next (Just folder))
        FindOld next -> go (next (Just old))
        AskInside next -> go (next (Inside ()))
        AskWorkspace next -> go (next (Clear workspace))
        CheckLogin next -> go (next True)
        AskState next -> go (next (Goes successor))
        Trust _ next -> go (next True)
        WriteTicket _ next -> go (next True)
        OpenTab _ next -> go (next (Clear ()))
        AwaitTaken next -> go next
        End ending -> ending
    ended = \case
        End ending -> ending
        _ -> error "goes on"

-- | The folder of the ticket, and what both sides did.
data World = World
    { ending :: Ending
    , file :: File
    , opens :: Int
    , agents :: Int
    , tickets :: [Ticket]
    }
    deriving stock (Show)

data File = NoFile | TicketFile | TakenFile
    deriving stock (Eq, Show)

-- | Runs the old side, the tab taking none or more of its steps between any two.
raced :: LaunchAction -> Gen World
raced =
    go
        Nothing
        World
            { ending = MayHaveStarted
            , file = NoFile
            , opens = 0
            , agents = 0
            , tickets = []
            }
  where
    go side before action = do
        steps <- Gen.int (Range.constant 0 2)
        let (side', world) = iterate tabStep (side, before) !! steps
            on = go side' world
        case action of
            FindRunFolder next -> on . next =<< mostly (Just folder) [Nothing]
            FindOld next -> on . next =<< mostly (Just old) [Nothing]
            AskInside next -> on . next =<< mostly (Inside ()) [Outside, Unknown NoProcessFacts]
            AskWorkspace next -> on . next =<< mostly (Clear workspace) unclear
            CheckLogin next -> on . next =<< mostly True [False]
            AskState next -> on . next =<< mostly (Goes successor) [Refuses "no", NoAnswer]
            Trust _ next -> on . next =<< mostly True [False]
            WriteTicket ticket next ->
                mostly True [False] >>= \case
                    True ->
                        go side' world {file = TicketFile, tickets = ticket : world.tickets} (next True)
                    False -> on (next False)
            OpenTab _ next -> do
                (opened, answer) <-
                    Gen.element $
                        [(True, Clear ()), (False, Clear ()), (True, Unclear silent)]
                            <> [(False, Unclear silent), (False, Refused LayoutApplyFailed), (False, Gone)]
                let tabSide = if opened then tab <$> firstOf world.tickets else Nothing
                go tabSide world {opens = world.opens + 1} (next answer)
            AwaitTaken next -> on next
            Withdraw next -> case world.file of
                TakenFile -> on (next Taken)
                _ -> go side' world {file = NoFile} (next Withdrawn)
            End ending -> pure (snd (iterate tabStep (side', world {ending}) !! 5))
    unclear = [Refused PaneNotFound, Gone, Unclear silent]
    silent = Report {method = "ask", cause = Silent TimedOut}
    firstOf = foldr (const . Just) Nothing

tabStep :: (Maybe TabAction, World) -> (Maybe TabAction, World)
tabStep (side, world) = case side of
    Just (EnterFolder _ next) -> (Just (next True), world)
    Just (DeleteTicket next) -> (Just next, world {file = NoFile})
    Just (TakeTicket next)
        | world.file == TicketFile -> (Just (next True), world {file = TakenFile})
        | otherwise -> (Just (next False), world)
    Just (StartAgent {}) -> (Nothing, world {agents = world.agents + 1})
    Just (Stop _) -> (Nothing, world)
    Nothing -> (Nothing, world)

old :: Process
old = Process {pid = knownPid 7, start = StartTime "1"}

workspace :: WorkspaceId
workspace = WorkspaceId (knownNonBlank "w1")

successor :: Successor
successor = Successor {sessionName = knownNonBlank "fix it", folder}
