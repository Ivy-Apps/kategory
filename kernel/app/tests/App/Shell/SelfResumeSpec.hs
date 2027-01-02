{- | A lead's self-resume over the test doubles (#649): its context crossing
the limits @AGENT_CONTEXT_LIMITS@ names, handover mode's spawns, and the
relay a launcher asks before it starts a successor. The test stands in for
the launcher: it runs @state relay@ and starts the successor's session.
-}
module App.Shell.SelfResumeSpec (spec) where

import App.Testlib.World
import Control.Monad (when)
import Data.Aeson (Value (..), object, (.=))
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, modifyIORef', readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (diffUTCTime)
import Numeric.Natural (Natural)
import Run.Testlib.RunGen (resumeTail)
import Shared.Effects.Git (LockReason (..))
import Shared.Testlib.Doubles.Git (Checkouts (..))
import Shared.Testlib.TaskFixtures (breakdownArgs, plainTask)
import Test.Hspec (
    Spec,
    before,
    describe,
    expectationFailure,
    it,
    shouldBe,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "self-resume over the doubles" $ before newWorld $ do
    it
        "starts the drain at the warn limit, then warns at the hard stop, each once as the context crosses it"
        $ \world -> do
            _ <- drive world atResearch
            limited world

            warned <- hook world "context" (contextAt 90 150)
            between <- hook world "context" (contextAt 150 180)
            final <- hook world "context" (contextAt 180 250)
            past <- hook world "context" (contextAt 250 300)

            events <- loggedEvents world
            (map (.code) [warned, between, final, past], filter selfResume events)
                `shouldBe` ([0, 0, 0, 0], ["drain_started", "hard_stop_crossed"])
            (contextOf between, contextOf past) `shouldBe` (Nothing, Nothing)
            contextOf warned
                `shouldSatisfy` any ("handover mode" `Text.isInfixOf`)
            contextOf final
                `shouldSatisfy` any
                    (saysAll ["never stop dead", "`state next` names"])

    it
        "logs a crossing the hook missed at the next call past the limit, as a stale or failed call skips one"
        $ \world -> do
            _ <- drive world atResearch
            limited world

            below <- hook world "context" (contextAt 80 90)
            warned <- hook world "context" (contextAt 110 120)
            stopped <- hook world "context" (contextAt 210 230)

            events <- loggedEvents world
            (contextOf below, filter selfResume events)
                `shouldBe` (Nothing, ["drain_started", "hard_stop_crossed"])
            map (fmap ("handover mode" `Text.isInfixOf`) . contextOf) [warned, stopped]
                `shouldBe` [Just True, Just False]

    it "logs a successor session's own crossing past the limit" $ \world -> do
        run <- boundLead world
        drained world
        takenOverBy world "s2" Null run

        predecessor <- hook world "context" (contextAt 150 160)
        successor <- hook world "context" (asSession "s2" (contextAt 150 160))

        events <- loggedEvents world
        (contextOf predecessor, filter selfResume events)
            `shouldBe` (Nothing, ["drain_started", "drain_started"])
        contextOf successor
            `shouldSatisfy` any ("handover mode" `Text.isInfixOf`)

    it
        "warns a lead past the limit again once it took its own handed-over run back, no bind hook run"
        $ \world -> do
            run <- boundLead world
            sessionExported world
            drainedToHandover world

            handedOn <- hook world "context" (contextAt 150 160)
            succeeds world ["init", "--resume", run]
            again <- hook world "context" (contextAt 160 170)
            once <- hook world "context" (contextAt 170 180)

            events <- loggedEvents world
            (contextOf handedOn, contextOf once, filter (== "drain_started") events)
                `shouldBe` (Nothing, Nothing, ["drain_started", "drain_started"])
            contextOf again
                `shouldSatisfy` any ("handover mode" `Text.isInfixOf`)

    it "records nothing when AGENT_CONTEXT_LIMITS names no file" $ \world -> do
        _ <- drive world atResearch

        said <- hook world "context" (contextAt 0 1000000)

        events <- loggedEvents world
        (said.code, filter selfResume events) `shouldBe` (0, [])

    it "shows a lead its context under a state call, and nothing under another call" $ \world -> do
        _ <- drive world atResearch
        limitedAt world 100000 200000

        underState <-
            hook world "context" (stateCalledAt "cd /work && state next" 1000 50000)
        underRead <- hook world "context" (contextAt 1000 50000)

        (contextOf underState, contextOf underRead)
            `shouldBe` (Just "context 50k · handover 100k · room 50k\n", Nothing)

    it "shows a lead no context under a shell call that runs no state" $ \world -> do
        _ <- drive world atResearch
        limitedAt world 100000 200000

        underLs <- hook world "context" (stateCalledAt "ls" 1000 50000)

        contextOf underLs `shouldBe` Nothing

    it
        "shows a lead its context before the notice of a limit it crossed, and under a state call past it"
        $ \world -> do
            _ <- drive world atResearch
            limitedAt world 100000 200000

            crossed <- hook world "context" (contextAt 90000 150000)
            past <- hook world "context" (stateCalledAt "state next" 150000 160000)

            contextOf crossed
                `shouldSatisfy` any
                    ( opensWith
                        "context 150k · draining · hard stop 200k"
                        "state: context past its handover limit"
                    )
            contextOf past `shouldBe` Just "context 160k · draining · hard stop 200k\n"

    it
        "shows a lead the drain and its hard stop, no room, from the handover limit on"
        $ \world -> do
            _ <- drive world atResearch
            limitedAt world 100000 200000

            atHandover <- hook world "context" (contextAt 90000 100000)

            contextOf atHandover
                `shouldSatisfy` any
                    ( opensWith
                        "context 100k · draining · hard stop 200k"
                        "state: context past its handover limit"
                    )

    it "shows a lead its context before the refusal to log a limit it crossed" $ \world -> do
        _ <- drive world atResearch
        limitedAt world 100000 200000
        editLog world appendUnread

        refused <- hook world "context" (contextAt 90000 150000)

        contextOf refused
            `shouldSatisfy` any
                (opensWith "context 150k · draining · hard stop 200k" "cannot read")

    it
        "shows no context under a state call with no size, no limits, or by a flow's worker"
        $ \world -> do
            _ <- drive world atResearch
            unlimited <- hook world "context" (stateCalledAt "state next" 1000 50000)
            limitedAt world 100000 200000

            sizeless <-
                hook world "context" $
                    hookEvent
                        Null
                        [ "event" .= String "afterTool"
                        , "tool" .= String "shell"
                        , "call" .= Null
                        , "input" .= object ["command" .= String "state next"]
                        , "output" .= object []
                        , "context" .= Null
                        ]
            worker <-
                hook world "context" $
                    calledAt
                        (object ["id" .= String "a1", "role" .= String "implementer"])
                        "shell"
                        (object ["command" .= String "state next"])
                        1000
                        50000

            map (\said -> (said.code, contextOf said)) [unlimited, sizeless, worker]
                `shouldBe` replicate 3 (0, Nothing)

    it "drains a fleet run's lead at its flow's own limit" $ \world -> do
        _ <- chiefOf world
        fleetLimitedLower world

        said <- hook world "context" (contextAt 90000 150000)

        events <- loggedEvents world
        (Text.takeWhile (/= '\n') <$> contextOf said, filter selfResume events)
            `shouldBe` (Just "context 150k · draining · hard stop 300k", ["drain_started"])

    it "leaves a fleet run's subagent of no role at the main limit" $ \world -> do
        let subagent = object ["id" .= String "a1", "role" .= Null]
        takenOverBy world "s1" subagent =<< chiefOf world
        fleetLimitedLower world

        said <-
            hook world "context" $
                calledAt
                    subagent
                    "read"
                    (object ["file_path" .= String "/work/a.hs"])
                    90000
                    150000

        events <- loggedEvents world
        (said.code, contextOf said, filter selfResume events)
            `shouldBe` (0, Nothing, [])

    it "leaves an engineer run's lead at the main limit" $ \world -> do
        _ <- boundLead world
        fleetLimitedLower world

        said <- hook world "context" (contextAt 90000 150000)

        events <- loggedEvents world
        (said.code, contextOf said, filter selfResume events)
            `shouldBe` (0, Nothing, [])

    it
        "lets a draining fleet lead spawn, telling it to start none but a second-opinion, and holds it after its handover"
        $ \world -> do
            _ <- fleetAtHub world
            limited world
            warned <- hook world "context" (contextAt 90 150)

            whileDraining <-
                traverse (hook world "route" . spawned) ("second-opinion" : bigWork)
            succeeds world handover
            afterwards <- hook world "route" (spawned "implementer")

            contextOf warned `shouldSatisfy` any (startsNoHelper `Text.isInfixOf`)
            (map denialOf whileDraining, isJust (denialOf afterwards))
                `shouldBe` (Nothing : map (const Nothing) bigWork, True)

    it "keeps a draining fleet lead's advice whole, adding how it hands over" $ \world -> do
        _ <- fleetAtHub world
        leading <- adviceOf world
        drained world

        advised <- adviceOf world

        filter (`notElem` advised) leading `shouldBe` []
        advised `shouldSatisfy` any ("fleet.research" `Text.isInfixOf`)
        case filter (`notElem` leading) advised of
            [told] ->
                told
                    `shouldSatisfy` \said ->
                        all
                            (`Text.isInfixOf` said)
                            [startsNoHelper, "let those at work hand back", handoverLine]
            added -> expectationFailure ("not one line added: " <> show added)

    it
        "refuses a fleet handover while a researcher works, in the same words below and past the limit, until it hands back"
        $ \world -> do
            _ <- fleetAtHub world
            hookSucceeds world "spawn" (spawned "researcher")
            _ <- hook world "bind" (spawnResult "researcher")

            below <- state world handover
            drained world
            past <- state world handover
            hookSucceeds world "handback" (handedBack "researcher")
            passed <- state world handover

            (below.code, past.code, passed.code) `shouldBe` (2, 2, 0)
            below.err `shouldBe` past.err
            Text.unlines past.err
                `shouldSatisfy` \said ->
                    all
                        (`Text.isInfixOf` said)
                        [ "agents are at work"
                        , startsNoHelper
                        , "rerun state handover once these agents hand back"
                        , "only for one that ended with no hand-back"
                        , "state handback researcher"
                        ]
                        && not ("keep leading" `Text.isInfixOf` said)

    it "allows a researcher and refuses new work in handover mode" $ \world -> do
        _ <- boundLead world
        drained world

        researcher <- hook world "route" (spawned "researcher")
        refused <- traverse (hook world "route" . spawned) bigWork

        (denialOf researcher, map (isJust . denialOf) refused)
            `shouldBe` (Nothing, True <$ bigWork)

    it
        "lets a drain spawn the engineer a task recorded spawning before it waits on, once"
        $ \world -> do
            _ <- boundTenX world
            succeeds world ["record", "spawning", "t1"]
            drained world

            -- Both hooks fire on one spawn call, the spawn hook's span logged first.
            spanned <- hook world "spawn" (spawned "engineer")
            routed <- hook world "route" (spawned "engineer")
            again <- hook world "route" (spawnedAs "engineer" "a2")

            events <- loggedEvents world
            (spanned.code, denialOf routed, isJust (denialOf again))
                `shouldBe` (0, Nothing, True)
            filter (== "spawn_refused") events `shouldBe` []

    it
        "advises the spawn a drain owes for a task recorded spawning before it, then awaits the task"
        $ \world -> do
            _ <- boundTenX world
            succeeds world ["record", "spawning", "t1"]
            drained world

            owed <- adviceOf world
            hookSucceeds world "spawn" (spawned "engineer")
            paid <- adviceOf world

            (take 1 owed, take 1 paid)
                `shouldBe` ( ["SPAWN engineer --task t1 background: yes"]
                           , ["AWAIT children: tasks t1 - end your turn; each hand-back wakes you"]
                           )

    it
        "tells a drain that owes a spawn to make it, in its advice and its handover refusal, forbidding it nowhere"
        $ \world -> do
            _ <- boundTenX world
            succeeds world ["record", "spawning", "t1"]
            limited world
            warned <- hook world "context" (contextAt 90 150)

            owed <- adviceOf world
            succeeds world goal
            refused <- state world handover

            let said = maybe [] Text.lines (contextOf warned) <> owed <> refused.err
            filter (owedSpawn `Text.isInfixOf`) said `shouldSatisfy` ((== 3) . length)
            filter ("no new work" `Text.isInfixOf`) said `shouldBe` []

    it
        "refuses to record a task spawning once the drain started, naming the handover"
        $ \world -> do
            _ <- boundTenX world
            drained world

            refused <- state world ["record", "spawning", "t1"]

            events <- loggedEvents world
            (refused.code, filter (== "spawning") events) `shouldBe` (2, [])
            Text.unlines refused.err
                `shouldSatisfy` saysAll ["state handover", "`state next`"]

    describe "with two faults at once, a task's spawning tells" $ do
        it "the unknown task, before the drain" $ \world -> do
            _ <- boundTenX world
            drained world
            refused <- state world ["record", "spawning", "t9"]

            refused
                `shouldRefuseSaying` "state record: unknown_task - task t9 is not in the breakdown"

        it "the drain, before the run's stop" $ \world -> do
            _ <- boundTenX world
            drained world
            stopRun world
            refused <- state world ["record", "spawning", "t1"]

            refused
                `shouldRefuseSaying` "state record: spawning t1 - the lead hands its run over, its context past its handover limit: it spawns no new task"

    it
        "keeps the predecessor in handover mode after its handover, and lets its successor spawn"
        $ \world -> do
            run <- boundLead world
            drainedToHandover world
            succeeds world relaySuccessor
            takenOverBy world "s2" Null run

            predecessor <- hook world "route" (spawned "implementer")
            successor <- hook world "route" (asSession "s2" (spawned "implementer"))

            (isJust (denialOf predecessor), denialOf successor) `shouldBe` (True, Nothing)

    it
        "tells a predecessor denied a spawn while it drains to record its handover"
        $ \world -> do
            _ <- boundLead world
            drained world

            denied <- hook world "route" (spawned "implementer")

            denialOf denied
                `shouldSatisfy` any
                    (saysAll [owedSpawn, "unless it is recorded", "what `state next` prints"])

    it
        "names the launch line state next prints to a predecessor denied a spawn after its handover"
        $ \world -> do
            _ <- boundLead world
            drainedToHandover world
            sessionExported world
            exported world "AGENT_RELAY" "fake-relay"
            advised <- adviceOf world
            launch <-
                maybe
                    (fail "state next printed no RUN line")
                    pure
                    (Text.stripPrefix "RUN " =<< listToMaybe advised)

            denied <- hook world "route" (spawned "implementer")

            denialOf denied
                `shouldSatisfy` any (("`" <> launch <> "`") `Text.isInfixOf`)

    it "lets a session resumed by hand after a drain with no handover spawn" $ \world -> do
        run <- boundLead world
        drained world
        takenOverBy world "s2" Null run

        predecessor <- hook world "route" (spawned "implementer")
        resumedByHand <- hook world "route" (asSession "s2" (spawned "implementer"))

        (isJust (denialOf predecessor), denialOf resumedByHand)
            `shouldBe` (True, Nothing)

    it
        "names the launcher AGENT_RELAY names once handed over, else the session's end"
        $ \world -> do
            run <- boundLead world
            drainedToHandover world
            -- The lead's shell names its session, as the SessionStart hook exports it.
            sessionExported world

            byHand <- adviceOf world
            exported world "AGENT_RELAY" "fake-relay"
            launched <- adviceOf world

            (take 1 byHand, take 1 launched)
                `shouldBe` ( ["RUN state show"]
                           , [relayLine run]
                           )

    it "prints the launch line state next prints as a context handover's last line" $ \world -> do
        run <- boundLead world
        drained world
        succeeds world goal
        sessionExported world
        exported world "AGENT_RELAY" "fake-relay"

        handedOver <- called world handover
        advised <- adviceOf world

        (take 1 (reverse handedOver), take 1 advised)
            `shouldBe` ( [relayLine run]
                       , [relayLine run]
                       )

    it "names the user's resume line once a root run handed over with no launcher" $ \world -> do
        run <- boundLead world
        drainedToHandover world
        sessionExported world

        byHand <- adviceOf world

        byHand
            `shouldSatisfy` any (("`/engineer resume " <> run <> "`") `Text.isInfixOf`)

    it
        "refuses state next and state record from a session that has not taken a handed-over run over, naming its take-over"
        $ \world -> do
            run <- boundLead world
            drainedToHandover world
            handedOver <- loggedEvents world
            exported world "STATE_SESSION" "s2"

            advanced <- state world ["next"]
            record <- state world goal

            after <- loggedEvents world
            (map (.code) [advanced, record], after == handedOver)
                `shouldBe` ([2, 2], True)
            map (.err) [advanced, record]
                `shouldSatisfy` all
                    (any (("fix: state init --resume " <> run) `Text.isPrefixOf`))

    it "lets a session that has not taken a handed-over run over read it" $ \world -> do
        _ <- boundLead world
        drainedToHandover world
        exported world "STATE_SESSION" "s2"

        shown <- state world ["show"]

        shown.code `shouldBe` 0

    it "lets a caller of no known session drive a handed-over run" $ \world -> do
        _ <- boundLead world
        drainedToHandover world

        advanced <- state world ["next"]

        advanced.code `shouldBe` 0

    it "lets the session that took a handed-over run over drive it" $ \world -> do
        run <- boundLead world
        drainedToHandover world
        exported world "STATE_SESSION" "s2"
        takenOverBy world "s2" Null run

        advanced <- state world ["next"]

        advanced.code `shouldBe` 0

    it "names no resume line once a child run handed over with no launcher" $ \world -> do
        parent <- tenXAtFanOut world
        atWorktree world childWorktree
        leadStarted world ["--notes", "/child", "--parent", parent, "--task", "t1"]
        drainedToHandover world
        sessionExported world

        byHand <- adviceOf world

        (take 1 byHand, any ("resume" `Text.isInfixOf`) byHand)
            `shouldBe` (["RUN state show"], False)

    it "names the launcher once handed over at a fork of child runs" $ \world -> do
        run <- boundLead world
        drained world
        succeeds world goal
        succeeds world spawnReview
        succeeds world handover
        sessionExported world
        exported world "AGENT_RELAY" "fake-relay"

        launched <- adviceOf world

        take 1 launched
            `shouldBe` [relayLine run]

    it
        "relays a lead's own run after it tried to start its child review itself (#195)"
        $ \world -> do
            run <- boundLead world
            sessionExported world
            exported world "AGENT_RELAY" "fake-relay"
            succeeds world goal
            succeeds world spawnReview

            denied <- leadInits world (reviewOf run)
            drained world
            handedOver <- called world handover

            drains <- filter (== "drain_started") <$> loggedEvents world
            (isJust denied, drains, take 1 (reverse handedOver))
                `shouldBe` (True, ["drain_started"], [relayLine run])

    it "hands over rather than brief a child run while it drains" $ \world -> do
        _ <- boundLead world
        drained world
        succeeds world goal
        succeeds world spawnReview

        advised <- adviceOf world

        take 1 advised `shouldBe` ["RUN " <> handoverLine]

    it "hands over before the new work it keeps while no agent is at work" $ \world -> do
        _ <- drive world (Record ["fuel.set", "balanced"] : toSliceStep)
        leading <- adviceOf world
        drained world

        advised <- adviceOf world

        take 1 advised `shouldBe` ["RUN " <> handoverLine]
        filter ("state slice add" `Text.isInfixOf`) advised `shouldSatisfy` (not . null)
        take 1 leading `shouldSatisfy` all ("RUN state slice add" `Text.isPrefixOf`)

    it "hands over before a recorded hand-back's triage while no agent is at work" $ \world -> do
        _ <- drive world (Record ["fuel.set", "balanced"] : atImplement)
        _ <-
            succeeded
                =<< stateIn world "BLOCKED no access\n" ["handback", "implementer", "--slice", "s1"]
        leading <- adviceOf world
        drained world

        advised <- adviceOf world

        take 1 advised `shouldBe` ["RUN " <> handoverLine]
        filter ("triage: BLOCKED no access" `Text.isInfixOf`) advised
            `shouldSatisfy` (not . null)
        take 1 leading
            `shouldSatisfy` all ("triage: BLOCKED no access" `Text.isInfixOf`)

    it
        "drains past a child lead whose agent ended without a hand-back once the lead records it gone, spending no try"
        $ \world -> do
            child <- spawnedChild world
            atWorktree world "/work"
            drained world
            succeeds world goal

            blocked <- state world handover
            succeeds world ["record", "gone", child, "its", "session", "closed"]
            shown <- shownOf world
            passed <- state world handover

            (blocked.code, passed.code) `shouldBe` (2, 0)
            blocked.err `shouldSatisfy` any ("agents are at work" `Text.isInfixOf`)
            shown
                `shouldSatisfy` any
                    ( ("task t1: child " <> child <> " released: its session closed, tries 1")
                        `Text.isInfixOf`
                    )

    it
        "resumes a tasked child that handed its run over as a fresh agent, and drains past it, spending no try"
        $ \world -> do
            child <- spawnedChild world
            succeeds world userHandover
            atWorktree world "/work"

            advised <- adviceOf world
            shown <- shownOf world
            drained world
            succeeds world goal
            passed <- state world handover

            take 1 advised
                `shouldBe` [resumeLine "user" child]
            shown
                `shouldSatisfy` any
                    (("task t1: child " <> child <> " handed over (user), tries 1") `Text.isInfixOf`)
            passed.code `shouldBe` 0

    it
        "prints a tasked child's hand-back after its handover, which its parent takes as held, still resuming it"
        $ \world -> do
            child <- spawnedChild world
            said <- called world userHandover
            atWorktree world "/work"
            let handback =
                    take 2 (drop 1 (dropWhile (not . Text.isPrefixOf "hand back these lines") said))

            piped <-
                stateIn world (encodeUtf8 (Text.unlines handback)) ["handback", "engineer"]
            advised <- adviceOf world

            handback `shouldBe` ["AWAIT handover user", "Run: " <> child]
            piped.code `shouldBe` 0
            take 1 advised
                `shouldBe` [resumeLine "user" child]

    it
        "records a child's repeated handover in its parent as its latest, resuming it once"
        $ \world -> do
            child <- spawnedChild world
            succeeds world userHandover
            succeeds world (Text.replace "user" "crash" <$> userHandover)
            atWorktree world "/work"

            advised <- adviceOf world
            shown <- shownOf world

            filter (Text.isPrefixOf "RESUME ") advised
                `shouldBe` [resumeLine "crash" child]
            shown
                `shouldSatisfy` any
                    (("task t1: child " <> child <> " handed over (crash), tries 1") `Text.isInfixOf`)

    it "hands a child over whose parent refuses it, printing its lead's release" $ \world -> do
        child <- spawnedChild world
        atWorktree world "/work"
        succeeds world ["stop", "failed", "the", "plan", "is", "wrong"]
        atWorktree world childWorktree

        said <- called world userHandover

        said
            `shouldSatisfy` any
                ( ( "fix: hand back the lines above, with this line for your lead to run: state record gone "
                        <> child
                  )
                    `Text.isPrefixOf`
                )

    it "refuses the relay while a worker runs, and relays once it handed back" $ \world -> do
        _ <- drive world atResearch
        hookSucceeds world "spawn" (spawned "researcher")
        _ <- hook world "bind" (spawnResult "researcher")
        drained world
        succeeds world goal

        refusedHandover <- state world handover
        succeeds world userHandover
        busy <- state world relaySuccessor
        hookSucceeds world "handback" (handedBack "researcher")
        relayed <- state world relaySuccessor
        again <- state world relaySuccessor

        events <- loggedEvents world
        (refusedHandover.code, busy.code, relayed.code, again.code)
            `shouldBe` (2, 2, 0, 2)
        busy.err `shouldSatisfy` any ("agents are at work" `Text.isInfixOf`)
        relayed.out `shouldSatisfy` any ("relay: restart 1 of run " `Text.isPrefixOf`)
        -- No drain_finished: the user's handover came while the researcher worked.
        filter (`elem` ["drain_finished", "relay_refused", "successor_launched"]) events
            `shouldBe` ["relay_refused", "successor_launched"]

    it "prints the session name it logs, titled by the notes dir's slug" $ \world -> do
        withOrigin world "git@github.com:o/r.git"
        succeeds world ["init", "--notes", "/tmp/engineer-o-r-relay-title"]
        succeeds world goal
        succeeds world userHandover

        relayed <- called world relaySuccessor

        shown <- shownOf world
        take 1 (drop 1 relayed) `shouldBe` ["session name: relay-title · restart 1"]
        shown
            `shouldSatisfy` any
                ( "successor launched: restart 1, session relay-title · restart 1, tmux run-1, linux"
                    `Text.isInfixOf`
                )

    it
        "prints the run's recorded title as the session name, over the notes dir's slug"
        $ \world -> do
            withOrigin world "git@github.com:o/r.git"
            succeeds world ["init", "--notes", "/tmp/engineer-o-r-relay-title"]
            succeeds world goal
            succeeds world ["record", "title", "Name the successor"]
            succeeds world userHandover

            relayed <- called world relaySuccessor

            take 1 (drop 1 relayed)
                `shouldBe` ["session name: Name the successor · restart 1"]

    it "titles a fleet run's relay as chief's, by the day it relays" $ \world -> do
        succeeds
            world
            ["init", "--notes", "/tmp/fleet-o-r-relay-title", "--flow", "fleet"]
        succeeds world goal
        succeeds world userHandover

        relayed <- called world relaySuccessor

        shown <- shownOf world
        take 1 (drop 1 relayed)
            `shouldBe` ["session name: 👑 Chief · restart 1 · Nov 13"]
        shown
            `shouldSatisfy` any
                ( "successor launched: restart 1, session 👑 Chief · restart 1 · Nov 13, tmux run-1, linux"
                    `Text.isInfixOf`
                )

    it "refuses the relay of a stopped run, telling how the user reopens it" $ \world -> do
        run <- startedRun world
        drained world
        succeeds world goal
        succeeds world userHandover
        succeeds world ["stop", "blocked", "no", "access"]

        refused <- state world relaySuccessor

        refused
            `shouldRefuseWith` [ "state relay: no successor for run "
                                    <> run
                                    <> " - the run is stopped (state stop)"
                               , "fix: the user resumes it by hand, if at all: state init --resume "
                                    <> run
                                    <> " --reopen \"<why>\""
                               ]

    it "logs each step of a self-resume, which state show lists" $ \world -> do
        _ <- drive world atResearch
        run <- runOf world
        hookSucceeds world "spawn" (spawned "researcher")
        _ <- hook world "bind" (spawnResult "researcher")
        limited world
        _ <- hook world "context" (contextAt 90 150)
        _ <- hook world "route" (spawned "implementer")
        _ <- hook world "spawn" (spawned "implementer")
        succeeds world goal
        hookSucceeds world "handback" (handedBack "researcher")
        succeeds world handover
        _ <- hook world "context" (contextAt 150 250)
        succeeds world relaySuccessor
        _ <- hook world "resume" (asSession "s2" sessionStart)
        succeeds world ["relay", "ended", run]

        events <- loggedEvents world
        shown <- shownOf world
        filter selfResume events
            `shouldBe` [ "drain_started"
                       , "spawn_refused"
                       , "drain_finished"
                       , "hard_stop_crossed"
                       , "successor_launched"
                       , "predecessor_ended"
                       ]
        shown `shouldSatisfy` elem "self-resume:"

    it "logs the predecessor's end from outside the run's worktree" $ \world -> do
        run <- relayLaunched world
        cdInto world "/"

        succeeds world ["relay", "ended", run]

        events <- loggedEvents world
        filter (== "predecessor_ended") events `shouldBe` ["predecessor_ended"]

    it "refuses the predecessor's end of a run it does not know" $ \world -> do
        _ <- relayLaunched world

        refused <- state world ["relay", "ended", "feedc0de"]

        events <- loggedEvents world
        (refused.code, take 1 refused.err, filter (== "predecessor_ended") events)
            `shouldBe` (2, ["state relay: run feedc0de - no such run in the run store"], [])

    describe
        "start the relay's own worktree of a run launched in a bridge at origin's main"
        $ do
            it "fetches origin's main first, and names the worktree" $ \world -> do
                withOrigin world "git@github.com:o/r.git"
                run <- bridgeLead world

                relayed <- called world relaySuccessor

                filter (relayDir run `Text.isInfixOf`) relayed
                    `shouldBe` ["successor dir: " <> relayDir run]

            it
                "adds none with no origin, whose fetch fails and which leaves no origin/main, and says why"
                $ \world -> do
                    run <- bridgeLead world

                    relayed <- called world relaySuccessor

                    filter (relayDir run `Text.isInfixOf`) relayed
                        `shouldBe` [ "relay worktree "
                                        <> relayDir run
                                        <> " starts at the local origin/main, as its fetch failed: git fetch --quiet origin main: fatal: 'origin' does not appear to be a git repository"
                                   , "relay worktree "
                                        <> relayDir run
                                        <> " not added: origin/main names no commit to start it at"
                                   ]

            it "fetches nothing for a later restart, which reuses the worktree as it is" $ \world -> do
                withOrigin world "git@github.com:o/r.git"
                run <- bridgeLead world
                succeeds world relaySuccessor
                hookSucceeds world "resume" (asSession "s2" sessionStart)
                succeeds world ["relay", "ended", run]
                succeeds world userHandover
                -- Gone, so a second fetch would fail and say so.
                modifyIORef' world (\w -> w {origin = Nothing})

                relayed <- called world relaySuccessor

                filter (relayDir run `Text.isInfixOf`) relayed
                    `shouldBe` ["successor dir: " <> relayDir run]

            for_
                [ ("removes it at the run's end though chief locked it", "chief", [])
                , ("keeps one another lock is on", "theirs", [()])
                ]
                $ \(name, reason, kept) -> it name $ \world -> do
                    withOrigin world "git@github.com:o/r.git"
                    run <- bridgeLead world
                    succeeds world relaySuccessor
                    let relayTop = Text.unpack (relayDir run)
                    modifyIORef' world $ \w ->
                        w
                            { checkouts =
                                w.checkouts {locks = Map.singleton relayTop (Just (LockReason reason))}
                            }

                    succeeds world ["stop", "failed", "no access"]

                    others <- (.others) <$> readIORef world
                    [() | top <- others, top == relayTop] `shouldBe` kept

    describe
        "state relay await, as the relay's end step waits before it ends the predecessor"
        $ do
            it "exits 0 for bound once the successor's state init bound the run" $ \world -> do
                run <- relayLaunched world
                exported world "STATE_SESSION" "s2"
                takenOverBy world "s2" Null run

                awaited <- called world (awaitFor "bound" 60)

                awaited `shouldBe` ["the successor bound the run"]

            it
                "waits out its seconds for bound, then exits 1, while only the old session came back by hand"
                $ \world -> do
                    _ <- relayLaunched world
                    hookSucceeds world "resume" (asSession "s1" sessionStart)
                    begun <- clockOf world

                    awaited <- state world (awaitFor "bound" 5)

                    returned <- clockOf world
                    (awaited.code, awaited.err, diffUTCTime returned begun)
                        `shouldBe` (1, ["the successor did not bind the run in 5s"], 5)

            it "exits 0 for idle once the predecessor's turn end armed its wake" $ \world -> do
                _ <- relayLaunched world
                succeeds world ["wake", "arm"]

                awaited <- called world (awaitFor "idle" 30)

                awaited `shouldBe` ["the predecessor's turn ended"]

            it "never counts the successor's turn end as the predecessor idle" $ \world -> do
                _ <- relayLaunched world
                exported world "STATE_SESSION" "s2"
                succeeds world ["wake", "arm"]

                awaited <- state world (awaitFor "idle" 3)

                (awaited.code, awaited.err)
                    `shouldBe` (1, ["the predecessor's turn did not end in 3s"])

            it "refuses a wait it does not know, exit 2" $ \world -> do
                _ <- relayLaunched world

                refused <- state world ["relay", "await", "ready", "--seconds", "5"]

                refused.code `shouldBe` 2
  where
    selfResume = (`elem` selfResumeTypes)
    selfResumeTypes =
        [ "hard_stop_crossed"
        , "drain_started"
        , "spawn_refused"
        , "drain_finished"
        , "successor_launched"
        , "relay_refused"
        , "predecessor_ended"
        ]

-- | What every drain text says of a spawn recorded before the drain (#669): make it.
owedSpawn :: Text
owedSpawn = "spawn what is already recorded as owed"

-- | What every drain text tells a fleet lead of new helpers: it is told, never refused.
startsNoHelper :: Text
startsNoHelper = "start no new subagent but a second-opinion"

-- | The roles that do new work: handover mode refuses each.
bigWork :: [Text]
bigWork =
    [ "engineer"
    , "implementer"
    , "fixer"
    , "reviewer"
    , "review-lead"
    , "refactorer"
    , "checker"
    , "qa-runner"
    ]

{- | The launch line of a run the fake relay starts in the worktree's top,
its first restart: it runs from any directory.
-}
relayLine :: Text -> Text
relayLine run = "RUN cd /work && fake-relay " <> run <> " 1 '/engineer resume " <> run <> "'"

-- | The lead's session bound to a Balanced run at the gather's research state, as its @state init@'s hook binds it; the run's id.
boundLead :: IORef World -> IO Text
boundLead world = do
    leadStarted world ["--notes", "/notes"]
    _ <- driveOn world atResearch
    runOf world

-- | A fleet lead's session bound to its Balanced run at the hub, a goal recorded; the run's id.
fleetAtHub :: IORef World -> IO Text
fleetAtHub world = do
    run <- chiefOf world
    succeeds world ["record", "fuel.set", "balanced"]
    run <$ succeeds world goal

-- | The lead's context past its handover limit, and its run handed over for it.
drainedToHandover :: IORef World -> IO ()
drainedToHandover world = do
    drained world
    succeeds world goal
    succeeds world handover

{- | The lead's session, launched in a bridge worktree of the repo, bound
to a run it started there, handed over by the user: the run's id. A run
in a bridge gets the relay's own worktree, as a 10x run in a repo of its
own does.
-}
bridgeLead :: IORef World -> IO Text
bridgeLead world = do
    let bridge = "/work/.claude/worktrees/bridge-cse_x"
    addWorktree world bridge
    cdInto world bridge
    started <- state world ["init", "--notes", "/notes"]
    hookSucceeds world "bind" (leadInitRanIn bridge (Text.unlines started.out))
    drained world
    succeeds world goal
    succeeds world userHandover
    runOf world

{- | The lead, its shell in session @s1@, handed its run over and the
launcher started its successor: the run's id.
-}
relayLaunched :: IORef World -> IO Text
relayLaunched world = do
    run <- boundLead world
    sessionExported world
    drained world
    succeeds world goal
    succeeds world userHandover
    succeeds world relaySuccessor
    pure run

-- | @state relay await@ for this wait, at most these seconds.
awaitFor :: Text -> Natural -> [Text]
awaitFor wait seconds = ["relay", "await", wait, "--seconds", Text.pack (show seconds)]

-- | The lead's session bound to a 10x run at its fan-out of two free tasks, t1 and t2; the run's id.
boundTenX :: IORef World -> IO Text
boundTenX world = do
    leadStarted world ["--notes", "/notes", "--flow", "10x"]
    traverse_
        (succeeds world)
        (breakdownArgs [plainTask "t1" [], plainTask "t2" []])
    runOf world

-- | 'spawnedChildOf' a 10x run at its fan-out.
spawnedChild :: IORef World -> IO Text
spawnedChild world = spawnedChildOf world =<< tenXAtFanOut world

-- | What @state next@ prints, which must succeed.
adviceOf :: IORef World -> IO [Text]
adviceOf world = called world ["next"]

-- | What @state show@ prints, which must succeed.
shownOf :: IORef World -> IO [Text]
shownOf world = called world ["show"]

-- | The advice to resume this child run, handed over for this reason, by a fresh engineer.
resumeLine :: Text -> Text -> Text
resumeLine reason child =
    "RESUME "
        <> child
        <> " handed over ("
        <> reason
        <> "): a fresh engineer with its spawn prompt"
        <> resumeTail child

-- | A hook's output whose first line is this one, a later line saying this phrase.
opensWith :: Text -> Text -> Text -> Bool
opensWith line phrase said = first == line && phrase `Text.isInfixOf` rest
  where
    (first, rest) = Text.breakOn "\n" said

-- | A fleet run's lead hands over from 100k tokens, every other caller from 200k.
fleetLimitedLower :: IORef World -> IO ()
fleetLimitedLower world = limitedByFlow world 200000 300000 [("fleet", (100000, 300000))]

-- | The lead's shell call of this command done, its context grown from these tokens to these.
stateCalledAt :: Text -> Natural -> Natural -> LBS.ByteString
stateCalledAt command = calledAt Null "shell" (object ["command" .= command])

goal :: [Text]
goal = ["record", "instructed", "goal", "build it"]

handover :: [Text]
handover = reviewedHandover "s"

{- | The lead's own @state init@ with these arguments, as its harness runs it:
the route hook first, then, unless it denies, the init, followed into the
run's worktree, and the bind. Why it was denied, if it was.
-}
leadInits :: IORef World -> [Text] -> IO (Maybe Text)
leadInits world arguments = do
    denied <-
        denialOf
            <$> hook world "route" (stateCall (Text.unwords ("state init" : arguments)))
    denied <$ when (isNothing denied) (bind =<< startedIn world arguments)
  where
    bind child = hookSucceeds world "bind" (leadInitRan ("started " <> child <> "\n"))

-- | The arguments of the init that starts this run's child review.
reviewOf :: Text -> [Text]
reviewOf parent =
    [ "--notes"
    , "/review"
    , "--flow"
    , "review"
    , "--parent"
    , parent
    , "--pr"
    , "https://github.com/o/r/pull/7"
    ]

-- | The run moved to the engineer's fork of its child review run.
spawnReview :: [Text]
spawnReview = ["override", "spawn_review", "the", "test", "starts", "here"]

-- | The handover the advice names while no agent is at work, its placeholders unfilled.
handoverLine :: Text
handoverLine =
    "state handover --reason context --summary \"<where the work stands>\" --next \"<the next step>\""
