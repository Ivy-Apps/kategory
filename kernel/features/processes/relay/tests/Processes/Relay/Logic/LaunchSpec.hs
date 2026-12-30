module Processes.Relay.Logic.LaunchSpec (spec) where

import Data.ByteString qualified as ByteString
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Text qualified as Text
import Data.Traversable (mapAccumL, mapAccumM)
import Hedgehog (Gen, assert, cover, failure, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Relay.Data.Derived.Answer
import Processes.Relay.Data.Derived.Backend
import Processes.Relay.Data.Derived.Environment (knownName)
import Processes.Relay.Data.Derived.Host (
    App (..),
    PaneId (..),
    Place (..),
    WorkspaceId (..),
 )
import Processes.Relay.Data.Derived.Limits (limitsOf)
import Processes.Relay.Data.Derived.Process (Process (..), StartTime (..))
import Processes.Relay.Data.Derived.Successor
import Processes.Relay.Data.Derived.Ticket (Ticket)
import Processes.Relay.Logic.Inside (Doubt (..), Inside (..))
import Processes.Relay.Logic.Launch
import Processes.Relay.Logic.Tab (TabAction (..), tab)
import Processes.Relay.Testlib.ProcessGen (knownPid)
import Processes.Relay.Testlib.TicketGen (genTicket, mostly)
import Processes.Relay.View.Messages (endingLogText, endingText, resumeText)
import Processes.Relay.View.Ticket (ticketBytes)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.StepArtifact (NonBlank, knownNonBlank)
import Shared.Testlib.Spelled (absolutePath, runId)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = do
    modifyMaxSuccess (const 1000) . describe "the relay and its tab, at any pace" $ do
        it "give the resume command only when no agent can start any more" . hedgehog $ do
            world <- forAll (raced NoFile (launch order))

            cover 3 "started" (world.agents == 1)
            cover 3 "withdrawn from an open tab" (world.ending == NoAgent TabTookNothing)
            cover 1 "refused" (world.ending == NoAgent TabRefused)
            cover 3 "a ticket whose fate is not known" (world.ending == MayHaveStarted)
            assert (world.opens <= 1)
            case world.ending of
                Started label -> (label, world.agents) === (successor.sessionName, 1)
                NoAgent _ -> (world.file, world.agents) === (NoFile, 0)
                StateRefused _ -> (world.file, world.agents) === (NoFile, 0)
                MayHaveStarted -> assert world.troubled
                AlreadyStarted -> failure

        it "open no second tab for a handover that has one" . hedgehog $ do
            world <- forAll (raced TakenFile (launch order))

            cover 20 "told so" (world.ending == AlreadyStarted)
            world.ending === if world.troubled then MayHaveStarted else AlreadyStarted
            (world.opens, world.agents) === (0, 0)

        it "give no resume command that the tab of a killed relay can outlive"
            . hedgehog
            $ do
                world <- forAll (raced TicketFile (launch order))

                cover 3 "its ticket withdrawn, and no agent" (isNoAgent world.ending)
                cover 3 "its tab took the ticket" (world.ending == AlreadyStarted)
                case world.ending of
                    Started _ -> world.agents === 1
                    AlreadyStarted -> world.agents === 1
                    NoAgent _ -> (world.file, world.agents) === (NoFile, 0)
                    StateRefused _ -> (world.file, world.agents) === (NoFile, 0)
                    MayHaveStarted -> assert world.troubled

        it "give no resume command to a second relay while the first one runs"
            . hedgehog
            $ do
                world <- forAll (raced NoFile (launch order))

                cover 3 "before the first one's ticket" (world.early > 0)
                cover 3 "after it" (length world.rivals > world.early)
                assert (all (== AlreadyStarted) world.rivals)

        it "open no tab after a check that did not pass, and say which" . hedgehog $ do
            world <- forAll (raced NoFile (launch order))

            cover 1 "logged out" (world.denied == Just (NoAgent LoggedOut))
            cover 1 "no login answer" (world.denied == Just (NoAgent LoginSilent))
            cover 1 "refused by state" (world.denied == Just refusal)
            cover 1 "no answer of state" (world.denied == Just (NoAgent StateSilent))
            cover 1 "not trusted" (world.denied == Just (NoAgent NotTrusted))
            cover 1 "no trust answer" (world.denied == Just (NoAgent TrustSilent))
            for_ world.denied $ \ending ->
                (world.ending, world.opens, world.tickets) === (ending, 0, [])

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

        it "keeps the prompt, the tab's label and the words of state out of the log" $
            for_ (NoAgent RunUnfit : map fst endings) $ \ending ->
                [word | word <- [prompt, "s3cret"], word `Text.isInfixOf` endingLogText ending]
                    `shouldBe` []

        it "passes the words of state on" $
            endingText
                prompt
                (StateRefused (knownNonBlank "why" :| [knownNonBlank "fix: x"]))
                `shouldBe` "why\nfix: x\n"

        it "names the new tab by its label" $
            endingText prompt (Started (knownNonBlank "fix it"))
                `shouldSatisfy` Text.isInfixOf "\"fix it\""

        it "says of a check that did not end just that, never that the answer was no" $
            for_ [LoginSilent, TrustSilent] $ \why ->
                endingText prompt (NoAgent why)
                    `shouldSatisfy` Text.isInfixOf "did not end in time"

    it "starts the agent with the backend's arguments, the flags, then the prompt" $
        (agentCommand backend [("MODE", "auto")] prompt (knownNonBlank "fix it")).arguments
            `shouldBe` ["--settings", "s.json", "--mode", "auto", "--name", "fix it", prompt]
  where
    prompt = "/engineer resume r"
    endings =
        [ (Started (knownNonBlank "s3cret"), 0)
        , (NoAgent LoggedOut, 1)
        , (NoAgent LoginSilent, 1)
        , (AlreadyStarted, 2)
        , (StateRefused (knownNonBlank "s3cret" :| []), 2)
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
            , limits = fromJust (limitsOf 1 1 1 1 1)
            }

order :: Order
order =
    Order
        { run = runId "r"
        , environment = Map.fromList [(knownName "TOKEN", "s3cret")]
        , agent = const (Command {program = folder, arguments = []})
        , tabCommand = Command {program = folder, arguments = ["tab"]}
        }

folder :: AbsPath
folder = absolutePath "/work"

-- | The folder of the ticket, and what both sides did.
data World = World
    { ending :: Ending
    , file :: File
    , locked :: Bool
    , opens :: Int
    , agents :: Int
    , tickets :: [Ticket]
    , rivals :: [Ending]
    -- ^ Of each other relay of the handover that ran while this one did.
    , early :: Int
    -- ^ How many of them ran before this one wrote a ticket.
    , denied :: Maybe Ending
    -- ^ What a check that did not pass must lead to.
    , troubled :: Bool
    -- ^ The system failed a deletion or the last look for the taken file.
    }
    deriving stock (Show)

data File = NoFile | TicketFile | TakenFile
    deriving stock (Eq, Show)

isNoAgent :: Ending -> Bool
isNoAgent = \case
    NoAgent _ -> True
    Started _ -> False
    AlreadyStarted -> False
    StateRefused _ -> False
    MayHaveStarted -> False

{- | Runs the old side. Between any two of its steps each tab takes none or more of
its own, and a second relay may run from start to end. A ticket found there has
its own tab, of the relay that was killed.
-}
raced :: File -> LaunchAction -> Gen World
raced found action = do
    tabs <- case found of
        TicketFile -> pure . Just . tab <$> genTicket
        NoFile -> pure []
        TakenFile -> pure []
    walked
        rivalled
        tabs
        World
            { ending = MayHaveStarted
            , file = found
            , locked = False
            , opens = 0
            , agents = 0
            , tickets = []
            , rivals = []
            , early = 0
            , denied = Nothing
            , troubled = False
            }
        action

rivalled :: World -> Gen World
rivalled world
    | world.locked = Gen.frequency [(19, pure world), (1, beside <$> rival)]
    | otherwise = pure world
  where
    rival = walked pure [] world (launch order)
    beside after =
        after
            { ending = world.ending
            , locked = True
            , rivals = after.ending : world.rivals
            , early = world.early + if null world.tickets then 1 else 0
            , denied = world.denied
            }

walked ::
    (World -> Gen World) -> [Maybe TabAction] -> World -> LaunchAction -> Gen World
walked between tabs before action = do
    (stepped, tabs') <- mapAccumM someSteps before tabs
    world <- between stepped
    let go = walked between tabs'
        on = go world
        check no silent next =
            tried Passed [Failed, NoVerdict] >>= \case
                Passed -> on (next Passed)
                Failed -> go world {denied = Just (NoAgent no)} (next Failed)
                NoVerdict -> go world {denied = Just (NoAgent silent)} (next NoVerdict)
    case action of
        TakeLock next
            | world.locked -> on (next False)
            | otherwise -> go world {locked = True} (next True)
        FindRunFolder next -> on . next =<< mostly (Just folder) [Nothing]
        FindOld next -> on . next =<< mostly (Just old) [Nothing]
        AskInside next -> on . next =<< mostly (Inside place) [Outside, Unknown NoProcessFacts]
        AskWorkspace _ next -> on . next =<< mostly (Clear workspace) unclear
        CheckLogin next -> check LoggedOut LoginSilent next
        AskState next ->
            tried (Goes successor) [Refuses refusalWords, NoAnswer] >>= \case
                Goes to -> on (next (Goes to))
                Refuses why -> go world {denied = Just refusal} (next (Refuses why))
                NoAnswer -> go world {denied = Just (NoAgent StateSilent)} (next NoAnswer)
        Trust _ next -> check NotTrusted TrustSilent next
        WriteTicket ticket next ->
            mostly True [False] >>= \case
                True -> go world {file = TicketFile, tickets = ticket : world.tickets} (next True)
                -- A part of it may be there.
                False -> do
                    file <- Gen.element [NoFile, TicketFile]
                    go world {file} (next False)
        OpenTab _ _ next -> do
            (opened, answer) <-
                Gen.element $
                    [(True, Clear ()), (False, Clear ()), (True, Unclear silence)]
                        <> [(False, Unclear silence), (False, Refused LayoutApplyFailed), (False, Gone)]
            let new = [Just (tab ticket) | opened, ticket <- take 1 world.tickets]
            walked between (tabs' <> new) world {opens = world.opens + 1} (next answer)
        AwaitTaken next -> on next
        RemoveTicket next ->
            Gen.frequency [(3, pure True), (1, pure False)] >>= \deleted ->
                case (world.file, deleted) of
                    (TicketFile, True) -> go world {file = NoFile} next
                    (TicketFile, False) -> go world {troubled = True} next
                    (NoFile, _) -> on next
                    (TakenFile, _) -> on next
        FindTicket next -> on (next (if world.file == TicketFile then There else Absent))
        FindTaken next ->
            Gen.frequency [(29, pure True), (1, pure False)] >>= \case
                True -> on (next (if world.file == TakenFile then There else Absent))
                False -> go world {troubled = True} (next Unsure)
        End ending ->
            pure (fst (mapAccumL (tabSteps 5) world {ending, locked = False} tabs'))
  where
    someSteps world side = do
        steps <- Gen.int (Range.constant 0 2)
        pure (tabSteps steps world side)
    unclear = [Refused PaneNotFound, Gone, Unclear silence]
    silence = Report {method = "ask", cause = Silent TimedOut}

-- | Weighted so that each way not to pass comes well over its floor.
tried :: a -> [a] -> Gen a
tried good others = Gen.frequency [(4, pure good), (1, Gen.element others)]

tabSteps :: Int -> World -> Maybe TabAction -> (World, Maybe TabAction)
tabSteps steps world side = iterate tabStep (world, side) !! steps

tabStep :: (World, Maybe TabAction) -> (World, Maybe TabAction)
tabStep (world, side) = case side of
    Just (EnterFolder _ next) -> (world, Just (next True))
    Just (DeleteTicket next) -> (world {file = NoFile}, Just next)
    Just (TakeTicket next)
        | world.file == TicketFile -> (world {file = TakenFile}, Just (next True))
        | otherwise -> (world, Just (next False))
    Just (StartAgent {}) -> (world {agents = world.agents + 1}, Nothing)
    Just (Stop _) -> (world, Nothing)
    Nothing -> (world, Nothing)

old :: Process
old = Process {pid = knownPid 7, start = StartTime "1"}

place :: Place
place =
    Place
        { app = TerminalApp
        , socket = "/run/host.sock"
        , pane = PaneId (knownNonBlank "w1:p1")
        }

workspace :: WorkspaceId
workspace = WorkspaceId (knownNonBlank "w1")

successor :: Successor
successor = Successor {sessionName = knownNonBlank "fix it", folder}

refusal :: Ending
refusal = StateRefused refusalWords

refusalWords :: NonEmpty NonBlank
refusalWords = knownNonBlank "no" :| []
