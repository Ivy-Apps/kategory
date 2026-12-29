module Processes.Handover.Logic.RelaySpec (spec) where

import Control.Applicative ((<|>))
import Control.Monad ((<=<))
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day, fromGregorian)
import Engine.Graph.Flow (AgentRole (..))
import Engine.Run.Stored.Event (EngineEvent (..), Session (..))
import Engine.Run.Stored.Span (Harness (..), SpanOrigin (..))
import Engine.Testlib.ChildGen (genStop)
import Facts.Workgraph.Api (WorkgraphEvent (..))
import Hedgehog (Gen, annotateShow, assert, cover, failure, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Handover.Data.Stored.Handover (Handover (..))
import Processes.Handover.Data.Stored.SelfResume (
    Launch (..),
    RelayRefusal (..),
    SelfResume (..),
    SpawnRefusal (..),
    Successor (..),
    Tokens (..),
 )
import Processes.Handover.Logic.Relay
import Processes.Hooks.Data.Stored.Observation (Observation (..), Quiet (..))
import Run.Event (Envelope (..), Event (..))
import Run.Lifecycle (Standing (..))
import Run.Testlib.EventGen (genEnvelope, genEvent)
import Run.Testlib.LogLines (inSession, line)
import Run.Testlib.ObservationGen (genSelfResume)
import Run.Testlib.SessionGen (genStanding, genWorker)
import Run.Testlib.SpanLines (leadSpan, leadSpawn)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.FlowName (FlowName (..), flowText)
import Shared.Stored.Id (SessionId (..), SpanId (..), TaskRef (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    Repo (..),
    nonBlankText,
    parseNonBlank,
    shellPath,
    shellPathText,
 )
import Shared.Stored.Trigger (Trigger (..))
import Shared.Stored.Trigger qualified as Trigger
import Shared.Testlib.IdGen (genTaskId, genTaskRef)
import Shared.Testlib.PathGen (genAbsPath)
import Shared.Testlib.Spelled (absolutePath, runId, titled)
import Shared.Testlib.TextGen (genText, genVerbatim)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)
import Text.Read (readMaybe)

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

    describe "parseTitle"
        $ for_
            [ ("fix - the; parser", True)
            , ("-p", False)
            , ("fix it;", False)
            , (" ", False)
            , ("a\nb", False)
            ]
        $ \(raw, taken) ->
            it ((if taken then "takes " else "refuses ") <> show raw) $
                isJust (parseTitle raw) `shouldBe` taken

    describe "sessionTitle" $ do
        for_ titles $ \(what, flow, notes, repoName, title) ->
            it what $
                titleOf flow notes repoName christmasEve 2 `shouldBe` title

        for_
            [ ("by its restart and day", christmasEve, 4, "👑 Chief · restart 4 · Dec 24")
            ,
                ( "with no zero before a one-digit day"
                , fromGregorian 2027 1 5
                , 12
                , "👑 Chief · restart 12 · Jan 5"
                )
            ]
            $ \(what, day, restart, title) ->
                it ("titles chief " <> what) $
                    titleOf FleetFlow "/tmp/fleet-o-r-relay-title" (Just "r") day restart
                        `shouldBe` title

        it "titles chief alike whatever its notes dir and repo" . hedgehog $ do
            day <- forAll genDay
            restart <- forAll genRestart
            notes <- forAll genNotesPath
            repoName <- forAll (Gen.maybe genNamePart)
            titleOf FleetFlow notes repoName day restart
                === titleOf FleetFlow "/tmp/fleet-o-r-s" (Just "r") day restart

        it "titles every other flow alike whatever the day" . hedgehog $ do
            flow <- forAll (Gen.filter (/= FleetFlow) Gen.enumBounded)
            notes <- forAll genNotesPath
            repoName <- forAll (Gen.maybe genNamePart)
            restart <- forAll genRestart
            day <- forAll genDay
            other <- forAll genDay
            titleOf flow notes repoName day restart
                === titleOf flow notes repoName other restart

        it
            "titles any notes path in one line that names the restart and reads as no option"
            . hedgehog
            $ do
                flow <- forAll Gen.enumBounded
                notes <- forAll genNotesPath
                repoName <- forAll (Gen.maybe genNamePart)
                day <- forAll genDay
                restart <- forAll genRestart
                let title = titleOf flow notes repoName day restart
                cover 5 "a leading dash" ("/-" `Text.isInfixOf` Text.pack notes)
                isJust (parseTitle title) === True
                assert (("restart " <> Text.pack (show restart)) `Text.isInfixOf` title)

        it "titles a notes dir named <flow>-<owner>-<repo>-<slug> by its slug"
            . hedgehog
            $ do
                flow <- forAll (Gen.filter (`notElem` [TenXFlow, FleetFlow]) Gen.enumBounded)
                repoName <- forAll genNamePart
                let namesRepo owner = ("-" <> repoName <> "-") `Text.isInfixOf` (owner <> "-" <> repoName)
                owner <- forAll (Gen.filter (not . namesRepo) genNamePart)
                slug <- forAll genSlug
                let notes = "/tmp/" <> Text.intercalate "-" [flowText flow, owner, repoName, slug]
                titleOf flow (Text.unpack notes) (Just repoName) christmasEve 3
                    === slug <> " · restart 3"

        it "titles the dir engineerDir names by its branch and suffix" . hedgehog $ do
            owner <- forAll genWord
            repoName <- forAll genWord
            parts <- forAll (Gen.list (Range.linear 1 3) genSlug)
            suffix <- forAll (Gen.element ["", "-r2", "-0a1b2c3d"])
            let branch = Branch (Text.intercalate "/" parts)
                dir = engineerDir suffix branch (Repo owner repoName)
            cover 5 "a slash in the branch" (length parts > 1)
            titleOf EngineerFlow (dropTrailing dir) (Just repoName) christmasEve 3
                === Text.intercalate "-" parts <> suffix <> " · restart 3"

        it
            "titles a 10x folder by its slug, its date last, whichever end the date is at"
            . hedgehog
            $ do
                slug <- forAll genSlug
                date <- Text.pack . show <$> forAll genDay
                for_ [slug <> "-" <> date, date <> "-" <> slug] $ \folder ->
                    titleOf TenXFlow ("/home/u/.10x/" <> Text.unpack folder) Nothing christmasEve 3
                        === slug <> " · restart 3 · " <> date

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

    describe "draining" $ do
        it "drains from a drain_started until the next handover" . hedgehog $ do
            events <- forAll genLog
            tokens <- forAll genTokens
            handover <- forAll genHandover
            let started = events <> [SelfResumed (DrainStarted tokens)]
            assert (draining started)
            assert . not . draining $ started <> [handover]

    describe "handover mode" $ do
        it
            "drains, then stays handed over in the session that drained while none binds it again"
            . hedgehog
            $ do
                events <- forAll genLog
                handover <- forAll genHandover
                let drained = events <> [drainStarted]
                    handedOver = map (inSession predecessor) . numbered $ drained <> [handover]
                modeOf Nothing (numbered drained) === HandsOver Drains
                modeOf (Just predecessor) handedOver === HandsOver HandedOn
                modeOf (Just successorSession) handedOver === Leads
                modeOf Nothing handedOver === Leads

        it "leaves a later session leading after a drain with no handover"
            . hedgehog
            $ do
                events <- forAll genLog
                let drained = map (inSession predecessor) . numbered $ events <> [drainStarted]
                modeOf (Just predecessor) drained === HandsOver Drains
                modeOf (Just successorSession) drained === Leads

        it
            "leads again once a successor binds the run in the same session, until its own drain"
            . hedgehog
            $ do
                events <- forAll genLog
                handover <- forAll genHandover
                let cycled = events <> [drainStarted, handover, startedIn Nothing]
                    modeAfter = modeOf (Just predecessor) . map (inSession predecessor) . numbered
                modeAfter cycled === Leads
                modeAfter (cycled <> [drainStarted]) === HandsOver Drains
                modeAfter (cycled <> [drainStarted, handover]) === HandsOver HandedOn
                modeAfter (cycled <> [drainStarted, handover, startedIn Nothing]) === Leads

        it "reads a session's mode and crossings from its own latest bind on" . hedgehog $ do
            past <- forAll genRelayedLog
            since <- forAll genRelayedLog
            let bound = (predecessor, startedIn Nothing) : since
                whole = relayedLines (past <> bound)
                crossed = crossings (Limits (Tokens 1) (Tokens 2)) (Tokens 2) (Just predecessor)
            cover 20 "drained before the bind" ((predecessor, drainStarted) `elem` past)
            cover 20 "drained since the bind" ((predecessor, drainStarted) `elem` since)
            modeOf (Just predecessor) whole
                === modeOf (Just predecessor) (relayedLines bound)
            crossed whole === crossed (relayedLines bound)

        it "keeps a session's mode whatever other session binds the run, wherever"
            . hedgehog
            $ do
                before <- forAll genRelayedLog
                after <- forAll genRelayedLog
                let modeIn = modeOf (Just predecessor) . relayedLines
                cover 20 "in handover mode" (modeIn (before <> after) /= Leads)
                modeIn (before <> [(successorSession, startedIn Nothing)] <> after)
                    === modeIn (before <> after)

        it "starts at the warn limit and lasts past the hard stop" . hedgehog $ do
            events <- forAll genLog
            tokens <- forAll genTokens
            let logged = map (SelfResumed . crossedStep tokens)
                warned = events <> logged [WarnCrossed]
            modeOf Nothing (numbered warned) === HandsOver Drains
            modeOf Nothing (numbered (warned <> logged [StopCrossed]))
                === HandsOver Drains

        it "allows a researcher and refuses every other role in handover mode"
            . hedgehog
            $ do
                handing <- forAll (Gen.element [Drains, HandedOn])
                leadsAtWork <- forAll (Gen.integral (Range.linear 0 20))
                role <- forAll (Gen.maybe genRole)
                cover 10 "a researcher" (role == Just researcher)
                spawnRefusal (HandsOver handing) OwesNone leadsAtWork role
                    === if role == Just researcher then Nothing else Just Draining

        it "lets a drain that owes a spawn spawn any role, below the cap" . hedgehog $ do
            leadsAtWork <- forAll (Gen.integral (Range.linear 0 9))
            role <- forAll (Gen.maybe genRole)
            owed <- forAll genOwes
            spawnRefusal (HandsOver Drains) owed leadsAtWork role === Nothing
            spawnRefusal (HandsOver HandedOn) owed leadsAtWork role
                === if role == Just researcher then Nothing else Just Draining

        it
            "judges a draining fleet lead's spawn as a leading one's, and changes no other lead or mode"
            $ [ (flow, mode, judged)
              | flow <- [minBound .. maxBound]
              , mode <- [Leads, HandsOver Drains, HandsOver HandedOn]
              , let judged = spawnMode (paceOf flow) mode
              , judged /= mode
              ]
                `shouldBe` [(FleetFlow, HandsOver Drains, Leads)]

    describe "owing" $ do
        it
            "owes a spawn per task recorded spawning before the drain, oldest first, less the lead's spawns, never one recorded since"
            . hedgehog
            $ do
                events <- forAll genLog
                recorded <- forAll (Gen.list (Range.linear 0 4) genTaskRef)
                spawnedBefore <- forAll (Gen.int (Range.linear 0 4))
                recordedSince <- forAll (Gen.int (Range.linear 0 4))
                spawnedSince <- forAll (Gen.int (Range.linear 0 4))
                task <- forAll genTaskRef
                role <- forAll genOtherRole
                let records = map (OfWorkgraph . Spawning)
                    spawns n = replicate n (leadSpawn role)
                    logged =
                        events
                            <> records recorded
                            <> spawns spawnedBefore
                            <> [drainStarted]
                            <> records (replicate recordedSince task)
                            <> spawns spawnedSince
                    unpaid = drop (spawnedBefore + spawnedSince) (map (.task) recorded)
                cover 10 "owes" (not (null unpaid))
                owedIn logged === maybe OwesNone Owes (NonEmpty.nonEmpty unpaid)

        it "still owes a spawn after a researcher's spawn: it pays no debt" . hedgehog $ do
            events <- forAll genLog
            task <- forAll genTaskRef
            owedIn
                (events <> [OfWorkgraph (Spawning task), drainStarted, leadSpawn researcher])
                === Owes (task.task :| [])

        it "still owes a spawn after a continuation of the lead's span: it is no spawn"
            . hedgehog
            $ do
                events <- forAll genLog
                task <- forAll genTaskRef
                role <- forAll genOtherRole
                let continuation = leadSpan (Continues (SpanId 1)) role
                owedIn (events <> [OfWorkgraph (Spawning task), drainStarted, continuation])
                    === Owes (task.task :| [])

        it "owes nothing once a restart freed the tasks" . hedgehog $ do
            events <- forAll genLog
            task <- forAll genTaskRef
            owedIn
                (events <> [OfWorkgraph (Spawning task), OfEngine Restarted, drainStarted])
                === OwesNone

    describe "the 10x cap" $ do
        it "refuses a child lead past 10 at work, and no other role" . hedgehog $ do
            leadsAtWork <- forAll (Gen.integral (Range.linear 0 20))
            role <- forAll genRole
            owed <- forAll (Gen.choice [genOwes, pure OwesNone])
            cover 10 "at the cap" (leadsAtWork >= maxChildLeads)
            spawnRefusal Leads owed leadsAtWork (Just role)
                === if role == AgentRole "engineer" && leadsAtWork >= maxChildLeads
                    then Just AtCap
                    else Nothing

    describe "crossings" $ do
        let limits = Limits (Tokens 100) (Tokens 200)
            -- The context of each call in turn, each crossing logged as the hook logs it.
            calls session = foldl (call session) ([], [])
            call session (said, logged) now =
                let crossed = crossings limits (Tokens now) (Just session) logged
                    steps = map (SelfResumed . crossedStep (Tokens now)) crossed
                    lines' = zipWith line [fromIntegral (length logged) + 1 ..] steps
                 in (said <> [crossed], logged <> map (inSession session) lines')
        it "crosses each limit once, at the first call at or past it" $
            fst (calls predecessor [90, 150, 180, 210, 260])
                `shouldBe` [[], [WarnCrossed], [], [StopCrossed], []]
        it "crosses both limits in one jump" $
            fst (calls predecessor [250]) `shouldBe` [[WarnCrossed, StopCrossed]]
        it "logs each limit the context reached once, whatever calls the hook saw"
            . hedgehog
            $ do
                sizes <-
                    forAll (Gen.list (Range.linear 1 10) (Gen.integral (Range.linear 0 300)))
                let said = concat (fst (calls predecessor sizes))
                    top = maximum sizes
                said === [WarnCrossed | top >= 100] <> [StopCrossed | top >= 200]
        it "lets a successor session cross a limit its predecessor crossed" $ do
            let (_, logged) = calls predecessor [150]
            crossings limits (Tokens 150) (Just successorSession) logged
                `shouldBe` [WarnCrossed]
        it "takes a role's limits, else other's, and the main session's for no role" $ do
            let own = Limits (Tokens 1) (Tokens 2)
                other = Limits (Tokens 3) (Tokens 4)
                main = Limits (Tokens 5) (Tokens 6)
                table = ContextLimits main (Map.fromList [("engineer", own)]) mempty other
            for_
                [ (Nothing, main)
                , (Just (AgentRole "engineer"), own)
                , (Just (AgentRole "reviewer"), other)
                ]
                $ \(role, expected) -> limitsFor table role `shouldBe` expected
        it
            "gives a flow the table names its own limits, and every other flow the main session's"
            $ do
                let fleet = Limits (Tokens 1) (Tokens 2)
                    role = Limits (Tokens 3) (Tokens 4)
                    main = Limits (Tokens 5) (Tokens 6)
                    table =
                        ContextLimits
                            main
                            (Map.fromList [("engineer", role)])
                            (Map.fromList [("fleet", fleet)])
                            role
                [(flow, flowLimits table flow) | flow <- [minBound .. maxBound]]
                    `shouldBe` [ (EngineerFlow, main)
                               , (TenXFlow, main)
                               , (ArchitectFlow, main)
                               , (UpgraderFlow, main)
                               , (FleetFlow, fleet)
                               , (ReviewFlow, main)
                               , (PrReviewFlow, main)
                               ]
    describe "contextLine" $ do
        let mainLimits = Limits (Tokens 300000) (Tokens 600000)
        it "shows a main lead its room to the handover limit" $
            contextLine mainLimits (Tokens 77000)
                `shouldBe` "context 77k · handover 300k · room 223k\n"
        it "floors the context to whole k, so context and room add up to the handover" $
            contextLine mainLimits (Tokens 189999)
                `shouldBe` "context 189k · handover 300k · room 111k\n"
        it "shows the drain and the hard stop, no room, at the handover limit" $
            contextLine mainLimits (Tokens 300000)
                `shouldBe` "context 300k · draining · hard stop 600k\n"
        it "shows the drain past the hard stop" $
            contextLine mainLimits (Tokens 612400)
                `shouldBe` "context 612k · draining · hard stop 600k\n"
        it
            "shows below the handover limit the context within 1k below it, and room of at least 1k that fills it up to the handover"
            . hedgehog
            $ do
                limits <- forAll genWholeKLimits
                context <- forAll (Gen.integral (Range.linear 0 (count limits.warn - 1)))
                case shown (contextLine limits (Tokens context)) of
                    ShownRoom contextK handoverK room -> do
                        assert (contextK * 1000 <= context && context < contextK * 1000 + 1000)
                        handoverK * 1000 === count limits.warn
                        contextK + room === handoverK
                        assert (room >= 1)
                    other -> annotateShow other >> failure
        it "shows the drain form exactly when the context reached the handover limit"
            . hedgehog
            $ do
                limits <- forAll genWholeKLimits
                context <- forAll (Tokens <$> Gen.integral (Range.linear 0 900000))
                let crossed = WarnCrossed `elem` reached limits context
                cover 10 "crossed" crossed
                cover 10 "below" (not crossed)
                case shown (contextLine limits context) of
                    ShownDrain contextK hardStopK -> do
                        assert crossed
                        contextK === count context `div` 1000
                        hardStopK * 1000 === count limits.stop
                    ShownRoom {} -> assert (not crossed)
                    other -> annotateShow other >> failure
        it "never leaves the drain and never grows the room as the context grows"
            . hedgehog
            $ do
                limits <- forAll genWholeKLimits
                smaller <- forAll (Gen.integral (Range.linear 0 900000))
                larger <- forAll (Gen.integral (Range.linear smaller 900000))
                let at = shown . contextLine limits . Tokens
                case (at smaller, at larger) of
                    (ShownRoom _ _ before, ShownRoom _ _ after) -> assert (after <= before)
                    (ShownRoom {}, ShownDrain {}) -> pure ()
                    (ShownDrain {}, ShownDrain {}) -> pure ()
                    other -> annotateShow other >> failure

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
    count (Tokens tokens) = tokens
    granted = \case
        Relay _ -> True
        Refuse _ -> False
        NothingToRelay -> False
    launched event = not (null [() | SelfResumed (SuccessorLaunched _) <- [event]])
    isLaunch step = not (null [() | SuccessorLaunched _ <- [step]])
    owedIn = owing Nothing . numbered

-- | The size of a context, up to a million tokens.
genTokens :: Gen Tokens
genTokens = Tokens <$> Gen.integral (Range.linear 0 1000000)

-- | A drain that owes one to three spawns.
genOwes :: Gen Owing
genOwes = Owes <$> Gen.nonEmpty (Range.linear 1 3) genTaskId

-- | Any role but a researcher, whose spawn pays no debt.
genOtherRole :: Gen AgentRole
genOtherRole = Gen.filter (/= researcher) genRole

-- | A log of sessions, some naming where they were launched, among other events.
genSessions :: Gen [Event]
genSessions =
    Gen.list
        (Range.linear 0 6)
        (Gen.frequency [(3, startedIn <$> Gen.maybe genAbsPath), (1, genEvent)])

-- | Limits in whole k, as @hooks/context.json@ sets them: the hard stop at or past the handover.
genWholeKLimits :: Gen Limits
genWholeKLimits = do
    warnK <- Gen.integral (Range.linear 1 700)
    stopK <- Gen.integral (Range.linear warnK 800)
    pure (Limits (Tokens (warnK * 1000)) (Tokens (stopK * 1000)))

-- | A context line as its reader takes it, each number in k.
data Shown
    = -- | The context, the handover limit and the room left to it.
      ShownRoom Natural Natural Natural
    | -- | The context and the hard stop.
      ShownDrain Natural Natural
    | ShownOther Text
    deriving stock (Show)

shown :: Text -> Shown
shown said = fromMaybe (ShownOther said) $ case Text.words said of
    ["context", context, "·", "handover", handover, "·", "room", room] ->
        ShownRoom <$> k context <*> k handover <*> k room
    ["context", context, "·", "draining", "·", "hard", "stop", hardStop] ->
        ShownDrain <$> k context <*> k hardStop
    _ -> Nothing
  where
    k = readMaybe . Text.unpack <=< Text.stripSuffix "k"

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

{- | A log of what a relay reads, among the restarts a session start logs;
a quarter open with 40 to 60 handovers, about the cap.
-}
genLog :: Gen [Event]
genLog = do
    bulk <- Gen.frequency [(3, pure 0), (1, Gen.int (Range.linear 40 60))]
    (<>)
        <$> Gen.list (Range.singleton bulk) genHandover
        <*> Gen.list
            (Range.linear 0 40)
            ( Gen.frequency
                [ (2, genHandover)
                , (3, SelfResumed <$> genSelfResume)
                , (1, pure (OfEngine Restarted))
                ]
            )

genHandover :: Gen Event
genHandover =
    HandedOver
        <$> ( Handover
                <$> Gen.enumBounded
                <*> genVerbatim
                <*> Gen.nonEmpty (Range.linear 1 2) genVerbatim
            )

genDrain :: Gen Drain
genDrain = Gen.choice [pure Drained, Busy <$> genAtWork]

genAtWork :: Gen (NonEmpty AtWork)
genAtWork =
    Gen.nonEmpty
        (Range.linear 1 3)
        (Gen.choice [WorkerAtWork <$> genWorker, ChildLeadAtWork <$> genTaskId])

genRole :: Gen AgentRole
genRole =
    AgentRole
        <$> Gen.element
            [ "engineer"
            , "implementer"
            , "fixer"
            , "reviewer"
            , "review-lead"
            , "refactorer"
            , "checker"
            , "qa-runner"
            , "researcher"
            ]

researcher :: AgentRole
researcher = AgentRole "researcher"

-- | What the predecessor and its successor session logged of drains, handovers and binds, in order.
genRelayedLog :: Gen [(SessionId, Event)]
genRelayedLog =
    Gen.list (Range.linear 0 12) $
        (,)
            <$> Gen.element [predecessor, successorSession]
            <*> Gen.frequency
                [ (3, pure drainStarted)
                , (2, genHandover)
                , (1, pure (startedIn Nothing))
                ]

-- | The lines of these events, each of its session, from seq 1.
relayedLines :: [(SessionId, Event)] -> [Envelope]
relayedLines logged = zipWith inSession (map fst logged) (numbered (map snd logged))

drainStarted :: Event
drainStarted = SelfResumed (DrainStarted (Tokens 1))

-- | The lines of these events, from seq 1.
numbered :: [Event] -> [Envelope]
numbered = zipWith line [1 ..]

predecessor, successorSession :: SessionId
predecessor = SessionId "predecessor"
successorSession = SessionId "successor"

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

-- | A dir as init logs it, with no slash at its end.
dropTrailing :: Text -> FilePath
dropTrailing = Text.unpack . Text.dropWhileEnd (== '/')

-- | The title of run @0a1b2c3d@, which it falls back to, on this day at this restart.
titleOf :: FlowName -> FilePath -> Maybe Text -> Day -> Natural -> Text
titleOf flow notes repoName day =
    nonBlankText
        . titleText
        . sessionTitle flow notes repoName (runId "0a1b2c3d") day

christmasEve :: Day
christmasEve = fromGregorian 2026 12 24

genRestart :: Gen Natural
genRestart = Gen.integral (Range.linear 1 maxRestarts)

-- | What a notes dir's name gives: the case, flow, notes, repo name and title.
titles :: [(String, FlowName, FilePath, Maybe Text, Text)]
titles =
    [
        ( "titles an engineer by its slug"
        , EngineerFlow
        , "/tmp/engineer-o-r-relay-title"
        , Just "r"
        , "relay-title · restart 2"
        )
    ,
        ( "titles an architect by its slug"
        , ArchitectFlow
        , "/tmp/architect-o-r-relay-title"
        , Just "r"
        , "relay-title · restart 2"
        )
    ,
        ( "titles an upgrader by its slug"
        , UpgraderFlow
        , "/tmp/upgrader-o-r-relay-title"
        , Just "r"
        , "relay-title · restart 2"
        )
    ,
        ( "titles a review by its slug"
        , ReviewFlow
        , "/tmp/review-o-r-relay-title"
        , Just "r"
        , "relay-title · restart 2"
        )
    ,
        ( "titles a PR review by its slug"
        , PrReviewFlow
        , "/tmp/pr-review-o-r-relay-title"
        , Just "r"
        , "relay-title · restart 2"
        )
    ,
        ( "puts a 10x's date last"
        , TenXFlow
        , "/home/u/.10x/run-state-2026-12-17"
        , Nothing
        , "run-state · restart 2 · 2026-12-17"
        )
    ,
        ( "puts an old 10x folder's leading date last"
        , TenXFlow
        , "/home/u/.10x/2026-12-17-run-state"
        , Nothing
        , "run-state · restart 2 · 2026-12-17"
        )
    ,
        ( "titles a 10x folder with no date by its name"
        , TenXFlow
        , "/home/u/.10x/run-state"
        , Nothing
        , "run-state · restart 2"
        )
    ,
        ( "keeps a 10x slug that starts with the flow"
        , TenXFlow
        , "/home/u/.10x/10x-run-state-2026-12-17"
        , Nothing
        , "10x-run-state · restart 2 · 2026-12-17"
        )
    ,
        ( "keeps no date of a 10x folder that ends in none on the calendar"
        , TenXFlow
        , "/home/u/.10x/run-state-2026-02-30"
        , Nothing
        , "run-state-2026-02-30 · restart 2"
        )
    ,
        ( "keeps a date in an engineer's slug"
        , EngineerFlow
        , "/tmp/engineer-o-r-bump-2026-12-17"
        , Just "r"
        , "bump-2026-12-17 · restart 2"
        )
    ,
        ( "drops only the flow with no repo"
        , ArchitectFlow
        , "/tmp/architect-relay-title"
        , Nothing
        , "relay-title · restart 2"
        )
    ,
        ( "drops an owner that is not the repo's"
        , EngineerFlow
        , "/tmp/engineer-some-fork-r-relay-title"
        , Just "r"
        , "relay-title · restart 2"
        )
    ,
        ( "falls back to the run id with no slug left"
        , EngineerFlow
        , "/tmp/engineer-o-r-"
        , Just "r"
        , "0a1b2c3d · restart 2"
        )
    ,
        ( "drops a slug's leading dashes"
        , EngineerFlow
        , "/tmp/engineer-o-r---resume"
        , Just "r"
        , "resume · restart 2"
        )
    ]

-- | A notes path @state init@ accepts.
genNotesPath :: Gen FilePath
genNotesPath =
    Gen.mapMaybe
        (fmap shellPathText . shellPath . ('/' :))
        (Gen.string (Range.linear 0 40) (Gen.element ("ab9-._/@+" :: String)))

-- | An owner's or a repo's name.
genNamePart :: Gen Text
genNamePart = Text.intercalate "-" <$> Gen.list (Range.linear 1 3) genWord

-- | A slug with no leading dash and no date at an end.
genSlug :: Gen Text
genSlug = Text.intercalate "-" <$> Gen.list (Range.linear 1 4) genWord

-- | Letters first, so no word is part of a date.
genWord :: Gen Text
genWord = Text.cons <$> Gen.lower <*> Gen.text (Range.linear 0 5) Gen.alphaNum

genDay :: Gen Day
genDay =
    fromGregorian
        <$> Gen.integral (Range.linear 2020 2099)
        <*> Gen.int (Range.linear 1 12)
        <*> Gen.int (Range.linear 1 31)

genSuccessor :: Gen Successor
genSuccessor = Successor <$> nonBlank <*> nonBlank <*> nonBlank
  where
    nonBlank = Gen.mapMaybe parseNonBlank genText
