module Processes.Handover.Logic.RelaySpec (spec) where

import Control.Applicative ((<|>))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, isNothing)
import Engine.Run.Stored.Event (EngineEvent (..), Session (..))
import Engine.Run.Stored.Span (Harness (..))
import Engine.Testlib.ChildGen (genStop)
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handover.Data.Derived.Drain
import Processes.Handover.Data.Derived.Relay
import Processes.Handover.Data.Stored.SelfResume (
    Launch (..),
    RelayRefusal (..),
    SelfResume (..),
    Successor (..),
 )
import Processes.Handover.Logic.Marks (restarts)
import Processes.Handover.Logic.Relay
import Processes.Handover.Testlib.RelayGen (
    genHandover,
    genLog,
    predecessor,
    successorSession,
 )
import Processes.Hooks.Data.Stored.Observation (Observation (..), Quiet (..))
import Run.Event (Envelope (..), Event (..))
import Run.Lifecycle (Standing (..))
import Run.Testlib.EventGen (genEnvelope, genEvent)
import Run.Testlib.LogLines (line)
import Run.Testlib.SessionGen (genStanding, genWorker)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Id (SessionId)
import Shared.Stored.StepArtifact (parseNonBlank)
import Shared.Stored.Trigger (Trigger (..))
import Shared.Stored.Trigger qualified as Trigger
import Shared.Testlib.IdGen (genTaskId)
import Shared.Testlib.PathGen (genAbsPath)
import Shared.Testlib.Spelled (absolutePath, titled)
import Shared.Testlib.TextGen (genText)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Handover.Logic.Relay" $ do
    describe "relay" $ do
        it "never relays a stopped or finished run: state stop is the kill switch"
            . hedgehog
            $ do
                over <- forAll (Gen.choice [pure RunFinished, RunStopped <$> genStop])
                drain <- forAll genDrain
                events <- forAll genLog
                assert (relay over drain events `elem` [Refuse StoppedRun, Refuse FinishedRun])

        it "never relays while an agent is at work" . hedgehog $ do
            standing <- forAll genStanding
            events <- forAll genLog
            agents <- forAll genAtWork
            assert (not (granted (relay standing (Busy agents) events)))

        it "never relays a run past its 50th handover" . hedgehog $ do
            standing <- forAll genStanding
            drain <- forAll genDrain
            events <- forAll genLog
            cover 5 "past the cap" (restarts events > maxRestarts)
            assert
                (restarts events <= maxRestarts || not (granted (relay standing drain events)))

        it "starts the 50th successor and refuses the 51st" . hedgehog $ do
            handover <- forAll genHandover
            let handedOver n = replicate n handover
            ( relay RunActive Drained (handedOver 50)
                , relay RunActive Drained (handedOver 51)
                )
                === (Relay 50, Refuse RestartCap)

        it
            "relays a fresh handover of a drained, active run under the cap, as its restart"
            . hedgehog
            $ do
                events <- forAll genLog
                handover <- forAll genHandover
                let handedOver = events <> [handover]
                cover 5 "past an earlier launch" (any launched events)
                relay RunActive Drained handedOver
                    === if restarts handedOver <= maxRestarts
                        then Relay (restarts handedOver)
                        else Refuse RestartCap

        it "relays one successor per handover" . hedgehog $ do
            events <- forAll genLog
            handover <- forAll genHandover
            successor <- forAll genSuccessor
            let handedOver = events <> [handover]
                logged = relayLogged (const successor) (relay RunActive Drained handedOver) handedOver
                after = handedOver <> map SelfResumed logged
            cover 5 "granted" (any isLaunch logged)
            assert (not (granted (relay RunActive Drained after)))

        it "logs a refusal once per handover however often it is asked" . hedgehog $ do
            events <- forAll genLog
            handover <- forAll genHandover
            successor <- forAll genSuccessor
            agents <- forAll genAtWork
            let busy = events <> [handover]
                first = relayLogged (const successor) (relay RunActive (Busy agents) busy) busy
                again = busy <> map SelfResumed first
            relayLogged (const successor) (relay RunActive (Busy agents) again) again === []

        it "relays nothing before any handover" $
            relay RunActive Drained [] `shouldBe` NothingToRelay

    describe "origin" $ do
        it "is first-wins over the log: origin (a <> b) = origin a <|> origin b"
            . hedgehog
            $ do
                a <- forAll genSessions
                b <- forAll genSessions
                cover 5 "a names an origin" (isJust (origin a))
                cover 5 "only b names an origin" (isNothing (origin a) && isJust (origin b))
                origin (a <> b) === (origin a <|> origin b)

        it "keeps where the run's lead was first launched over a resumed session's" $
            origin [startedIn (Just repo), OfEngine Restarted, startedIn (Just tenX)]
                `shouldBe` Just repo

        it "names none for a run whose sessions name no launch dir" $
            origin [startedIn Nothing, OfEngine Restarted, startedIn Nothing]
                `shouldBe` Nothing

    describe "endWaitHolds" $ do
        it "holds for neither before any launch" $
            map (`endWaitHolds` [bind, armedBy predecessor]) [Bound, Idle]
                `shouldBe` [False, False]

        it "holds Bound once a session's state init binds the run after the launch" $
            endWaitHolds Bound [launchedBy (Just predecessor), bind] `shouldBe` True

        it
            "never holds Bound for a session its harness resumed, as the old one revived by hand"
            $ endWaitHolds Bound [launchedBy (Just predecessor), resumedSession]
                `shouldBe` False

        it "never holds Bound for a bind before the newest launch" $
            endWaitHolds
                Bound
                [launchedBy (Just predecessor), bind, launchedBy (Just successorSession)]
                `shouldBe` False

        it
            "holds Idle once the launching session's turn end arms its wake after the launch"
            $ endWaitHolds Idle [launchedBy (Just predecessor), armedBy predecessor]
                `shouldBe` True

        it "never holds Idle for another session's wake, as the successor's" $
            endWaitHolds Idle [launchedBy (Just predecessor), armedBy successorSession]
                `shouldBe` False

        it "never holds Idle for the predecessor's wake before the launch" $
            endWaitHolds Idle [armedBy predecessor, launchedBy (Just predecessor)]
                `shouldBe` False

        it "never holds Idle for a launch no session logged" $
            endWaitHolds Idle [launchedBy Nothing, armedBy predecessor] `shouldBe` False

        it "keeps either answer whatever unrelated line joins the log, wherever"
            . hedgehog
            $ do
                wait <- forAll Gen.enumBounded
                logged <- forAll genWaitLog
                unrelated <- forAll genUnrelated
                at <- forAll (Gen.int (Range.linear 0 (length logged)))
                let (before, after) = splitAt at logged
                cover 10 "holds" (endWaitHolds wait logged)
                endWaitHolds wait (before <> [unrelated] <> after) === endWaitHolds wait logged

        it "holds for neither after a new launch, until a line it waits for follows it"
            . hedgehog
            $ do
                wait <- forAll Gen.enumBounded
                logged <- forAll genWaitLog
                launcher <- forAll genWaitSession
                quiet <- forAll (Gen.list (Range.linear 0 4) genUnrelated)
                let relaunched = logged <> [launchedBy (Just launcher)] <> quiet
                    awaited = case wait of
                        Bound -> bind
                        Idle -> armedBy launcher
                cover 10 "held before the launch" (endWaitHolds wait logged)
                endWaitHolds wait relaunched === False
                endWaitHolds wait (relaunched <> [awaited] <> quiet) === True
  where
    granted = \case
        Relay _ -> True
        Refuse _ -> False
        NothingToRelay -> False
    launched event = not (null [() | SelfResumed (SuccessorLaunched _) <- [event]])
    isLaunch step = not (null [() | SuccessorLaunched _ <- [step]])

-- | A log of sessions, some naming where they were launched, among other events.
genSessions :: Gen [Event]
genSessions =
    Gen.list
        (Range.linear 0 6)
        (Gen.frequency [(3, startedIn <$> Gen.maybe genAbsPath), (1, genEvent)])

-- | A Claude Code session started by @state init@, launched here.
startedIn :: Maybe AbsPath -> Event
startedIn dir =
    OfEngine
        ( SessionStarted
            (Session (Harness "claude-code") Nothing dir (ByInit Nothing) Nothing)
        )

repo :: AbsPath
repo = absolutePath "/home/u/repo"

tenX :: AbsPath
tenX = absolutePath "/home/u/.10x/r1"

genDrain :: Gen Drain
genDrain = Gen.choice [pure Drained, Busy <$> genAtWork]

genAtWork :: Gen (NonEmpty AtWork)
genAtWork =
    Gen.nonEmpty
        (Range.linear 1 3)
        (Gen.choice [WorkerAtWork <$> genWorker, ChildLeadAtWork <$> genTaskId])

-- | A successor launched by @state relay successor@ in this session, or in none.
launchedBy :: Maybe SessionId -> Envelope
launchedBy session =
    (line 1 (SelfResumed (SuccessorLaunched (Launch successor 1)))) {session}
  where
    successor = Successor (titled "run-1") (titled "run-1") (titled "linux")

-- | The successor's @state init@, its bind.
bind :: Envelope
bind = (line 1 (startedIn Nothing)) {session = Just successorSession}

-- | The predecessor revived by hand, its harness's own resume.
resumedSession :: Envelope
resumedSession = (line 1 resumed) {session = Just predecessor}
  where
    resumed =
        OfEngine
            ( SessionStarted
                ( Session
                    (Harness "claude-code")
                    Nothing
                    Nothing
                    (ByHarness Trigger.Resumed)
                    Nothing
                )
            )

-- | This session's turn ended: its Stop hook armed the wake.
armedBy :: SessionId -> Envelope
armedBy session = (line 1 (Observed (WakeArmed (Quiet 1800)))) {session = Just session}

genWaitSession :: Gen SessionId
genWaitSession = Gen.element [predecessor, successorSession]

-- | A log of launches, each followed by binds, revivals and turn ends by a few sessions, among other lines.
genWaitLog :: Gen [Envelope]
genWaitLog = (<>) <$> lines' <*> (concat <$> Gen.list (Range.linear 0 4) launched)
  where
    launched = (:) . launchedBy <$> Gen.maybe genWaitSession <*> lines'
    lines' =
        Gen.list
            (Range.linear 0 4)
            ( Gen.frequency
                [ (2, pure bind)
                , (1, pure resumedSession)
                , (3, armedBy <$> genWaitSession)
                , (2, genUnrelated)
                ]
            )

{- | A line neither wait reads: no launch, no bind and no turn end. A session
its harness started is among them.
-}
genUnrelated :: Gen Envelope
genUnrelated = Gen.filter (not . related . (.event)) genEnvelope
  where
    related event =
        not . null $
            [() | SelfResumed (SuccessorLaunched _) <- [event]]
                <> [() | OfEngine (SessionStarted Session {trigger = ByInit _}) <- [event]]
                <> [() | Observed (WakeArmed _) <- [event]]

genSuccessor :: Gen Successor
genSuccessor = Successor <$> nonBlank <*> nonBlank <*> nonBlank
  where
    nonBlank = Gen.mapMaybe parseNonBlank genText
