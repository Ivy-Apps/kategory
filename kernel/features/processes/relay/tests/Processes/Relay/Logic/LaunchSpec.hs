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
import Processes.Relay.Data.Derived.Host (
    PaneId (..),
    Place (..),
    WorkspaceId (..),
 )
import Processes.Relay.Data.Derived.Process (Process (..), StartTime (..))
import Processes.Relay.Data.Derived.Successor
import Processes.Relay.Data.Derived.Ticket (Ticket, launchName)
import Processes.Relay.Logic.Inside (Doubt (..), Inside (..))
import Processes.Relay.Logic.Launch
import Processes.Relay.Logic.Tab (TabAction (..), tab)
import Processes.Relay.Testlib.ProcessGen (knownPid)
import Processes.Relay.Testlib.TicketGen (mostly)
import Processes.Relay.View.Messages (endingLogText, endingText, resumeText)
import Processes.Relay.View.Ticket (ticketBytes)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.StepArtifact (knownNonBlank)
import Shared.Testlib.Spelled (absolutePath, runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the relay and its tab, at any pace" $ do
        it "give the resume command only when no agent can start any more" . hedgehog $ do
            world <- forAll (raced NoFile (launch order))

            cover 10 "started" (world.ending == Started)
            cover 5 "withdrawn from an open tab" (world.ending == NoAgent TabTookNothing)
            cover 1 "refused" (world.ending == NoAgent TabRefused)
            cover 5 "no tab asked for" (world.opens == 0)
            cover 3 "a ticket whose fate is not known" world.lost
            (world.ending == MayHaveStarted) === world.lost
            (world.ending == Started) === (world.agents == 1 && not world.lost)
            assert (world.opens <= 1 && world.agents <= 1)
            case world.ending of
                NoAgent _ -> (world.file, world.agents) === (NoFile, 0)
                _ -> pure ()

        it "open no second tab for a handover that has one" . hedgehog $ do
            world <- forAll (raced TakenFile (launch order))

            cover 20 "told so" (world.ending == AlreadyStarted)
            world.ending === if world.lost then MayHaveStarted else AlreadyStarted
            (world.opens, world.agents) === (0, 0)

        it "write no variable's value to the ticket" . hedgehog $ do
            world <- forAll (raced NoFile (launch order))

            let written = map ticketBytes world.tickets

            cover 20 "a ticket" (not (null written))
            assert (all ("TOKEN" `ByteString.isInfixOf`) written)
            assert (not (any ("s3cret" `ByteString.isInfixOf`) written))

    describe "a withdrawal" $ do
        it "is certain only when the ticket is gone and no tab took it" $
            [ (ticket, taken)
            | ticket <- [minBound ..]
            , taken <- [minBound ..]
            , withdrawal ticket taken == Withdrawn
            ]
                `shouldBe` [(Absent, Absent)]

        it "finds the tab that took it, however its own deletion went" $
            map (`withdrawal` There) [minBound ..] `shouldBe` [Taken, Taken, Taken]

    describe "an ending" $ do
        it "exits 1 with the resume command, and never gives it with another code" $
            for_ endings $ \(ending, code) -> do
                endingExit ending `shouldBe` code
                (resumeText prompt `Text.isInfixOf` endingText prompt ending)
                    `shouldBe` (code == 1)

        it "keeps the prompt and the words of state out of the log" $
            for_ (NoAgent RunUnfit : StateRefused "s3cret" : map fst endings) $ \ending ->
                [word | word <- [prompt, "s3cret"], word `Text.isInfixOf` endingLogText ending]
                    `shouldBe` []

        it "passes the words of state on" $
            endingText prompt (StateRefused "why") `shouldBe` "why"

    it "starts the agent with the backend's arguments, the flags, then the prompt" $
        (agentCommand backend [("MODE", "auto")] prompt (knownNonBlank "fix it")).arguments
            `shouldBe` ["--settings", "s.json", "--mode", "auto", "--name", "fix it", prompt]
  where
    prompt = "/engineer resume r"
    endings =
        [ (Started, 0)
        , (NoAgent LoggedOut, 1)
        , (AlreadyStarted, 2)
        , (StateRefused "why", 2)
        , (MayHaveStarted, 2)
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
    run = runId "r"

folder :: AbsPath
folder = absolutePath "/work"

-- | The folder of the ticket, and what both sides did.
data World = World
    { ending :: Ending
    , file :: File
    , opens :: Int
    , agents :: Int
    , tickets :: [Ticket]
    , lost :: Bool
    -- ^ A withdrawal could not tell what became of the ticket.
    }
    deriving stock (Show)

data File = NoFile | TicketFile | TakenFile
    deriving stock (Eq, Show)

-- | Runs the old side, the tab taking none or more of its steps between any two.
raced :: File -> LaunchAction -> Gen World
raced found =
    go
        Nothing
        World
            { ending = MayHaveStarted
            , file = found
            , opens = 0
            , agents = 0
            , tickets = []
            , lost = False
            }
  where
    go side before action = do
        steps <- Gen.int (Range.constant 0 2)
        let (side', world) = iterate tabStep (side, before) !! steps
            on = go side' world
        case action of
            FindRunFolder next -> on . next =<< mostly (Just folder) [Nothing]
            FindOld next -> on . next =<< mostly (Just old) [Nothing]
            AskInside next -> on . next =<< mostly (Inside place) [Outside, Unknown NoProcessFacts]
            AskWorkspace _ next -> on . next =<< mostly (Clear workspace) unclear
            CheckLogin next -> on . next =<< mostly True [False]
            AskState next -> on . next =<< mostly (Goes successor) [Refuses "no", NoAnswer]
            Trust _ next -> on . next =<< mostly True [False]
            WriteTicket ticket next ->
                mostly True [False] >>= \case
                    True ->
                        go side' world {file = TicketFile, tickets = ticket : world.tickets} (next True)
                    -- A part of it may be there.
                    False -> do
                        file <- Gen.element [NoFile, TicketFile]
                        go side' world {file} (next False)
            OpenTab _ _ next -> do
                (opened, answer) <-
                    Gen.element $
                        [(True, Clear ()), (False, Clear ()), (True, Unclear silent)]
                            <> [(False, Unclear silent), (False, Refused LayoutApplyFailed), (False, Gone)]
                let tabSide = if opened then tab <$> firstOf world.tickets else Nothing
                go tabSide world {opens = world.opens + 1} (next answer)
            AwaitTaken next -> on next
            Withdraw next -> do
                known <- Gen.frequency [(9, pure True), (1, pure False)]
                case (known, world.file) of
                    (False, _) -> go side' world {lost = True} (next NotKnown)
                    (True, TakenFile) -> on (next Taken)
                    (True, _) -> go side' world {file = NoFile} (next Withdrawn)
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

place :: Place
place = Place {socket = "/run/host.sock", pane = PaneId (knownNonBlank "w1:p1")}

workspace :: WorkspaceId
workspace = WorkspaceId (knownNonBlank "w1")

successor :: Successor
successor = Successor {sessionName = knownNonBlank "fix it", folder}
