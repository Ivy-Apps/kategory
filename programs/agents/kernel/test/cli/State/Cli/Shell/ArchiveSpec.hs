{- | @state chief archive@ over the doubles: what keeps chief from ending an
agent's session, what it prints when nothing does, and what it settles once the
session is gone.
-}
module State.Cli.Shell.ArchiveSpec (spec) where

import Control.Exception (AsyncException (ThreadKilled))
import Control.Monad (void, (<=<))
import Data.Aeson (Value (Null, String), decodeStrictText, object, (.=))
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, modifyIORef', readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime)
import Doubles.Git (Checkouts (..), Reach (..))
import Effectful (Eff, (:>))
import Effectful.Exception (catch, throwIO)
import Effects.Git (Git (..), LockReason (..))
import State.Cli.Shell qualified as Shell
import State.Cli.Shell.ChiefWorld (
    allAfter,
    approverSet,
    consumed,
    deeds,
    firstAfter,
    headings,
 )
import State.Cli.Shell.World
import State.Protocol.ChiefArchive (prStateQuery)
import State.Protocol.LineageGen qualified as LineageGen (live)
import State.Protocol.LiveSessions (Activity (Resting), Listing (Partial))
import State.Run.ChiefEvent (ActCase (ArchivedCase), Deed (Archived))
import State.Run.Event (
    AgentRole (..),
    Envelope (..),
    Event (Observed, SelfResumed, SessionStarted, Spawned, Stopped),
    SessionId (..),
    Sha (..),
    Stop (..),
    StopCause (ClosedByChief),
    parseRunId,
    runIdText,
 )
import State.Run.EventGen (runId, titled)
import State.Run.Observation (
    Observation (SessionEnded),
    SessionEndReason (EndedByChiefsClose),
 )
import State.Run.RunGen (breakdownArgs, leadSpawn, plainTask)
import State.Run.SelfResume (
    Launch (..),
    SelfResume (SuccessorLaunched),
    Successor (..),
 )
import State.Step.Artifact (PrAddress (..), Repo (..))
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, before, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "state chief archive over the doubles" $ before fleetWorld $ do
    describe "whose word it needs" $ do
        it "refuses who is not chief as check does, before it reads git or GitHub" $ \world -> do
            agent <- agentWithPr world
            chief <- runOf world
            takenOverBy world "s2" Null chief
            -- A read of either would be another failure.
            modifyIORef' world (\w -> w {gitOnPath = False})

            checked <- refusal world "" ["chief", "check"]
            refused <- traverse (refusal world "") [archive agent, ended agent]

            refused `shouldBe` [checked, checked]

        it "refuses chief's own run" $ \world -> do
            chief <- runOf world

            refused <- refusal world "" (archive chief)

            refused
                `shouldBe` ( "state chief: run " <> chief <> " - chief's own session leads it"
                           , ["name a run of an agent chief launched"]
                           )

        it "refuses another run chief's own session leads" $ \world -> do
            agent <- agentOf world ["--flow", "architect"]
            asAgent world (takenOverBy world "s1" Null agent)

            refused <- refusal world "" (archive agent)

            refused
                `shouldBe` ( "state chief: run " <> agent <> " - chief's own session leads it"
                           , ["name a run of an agent chief launched"]
                           )

    describe "what keeps the session" $ do
        it "a run that goes on, also once it is reopened after a stop" $ \world -> do
            agent <- agentOf world []
            goesOn <- refusal world "" (archive agent)
            stoppedIn world
            _ <-
                asAgent
                    world
                    (succeeded =<< state world ["init", "--resume", agent, "--reopen", "go on"])

            again <- refusal world "" (archive agent)

            [goesOn, again]
                `shouldBe` replicate
                    2
                    ( "state chief: run " <> agent <> " - this engineer run goes on"
                    ,
                        [ "wait until it finishes, then archive again"
                        , "only when the user's words cancel or move the work, another agent has it, or it made no progress for 6 h since your message (chief acts shows when you sent it): chief tell "
                            <> agent
                            <> " 'This work ends here: <why>. Stop your run with state stop and say why. Then end your turn.', then archive it once it stopped (while a PR it marked ready is open: only on the user's word), and tell the user"
                        ]
                    )

        it "a handover in flight, after the end too" $ \world -> do
            agent <- finishedAgent world
            editLogIn
                world
                agentNotes
                (appendEvent (SelfResumed (SuccessorLaunched successor)))

            refused <- traverse (refusal world "") [archive agent, ended agent]

            map fst refused
                `shouldBe` replicate
                    2
                    ( "state chief: run "
                        <> agent
                        <> " - a successor session was launched and has not taken it over yet"
                    )

        it "another run of the session this kernel cannot read" $ \world -> do
            agent <- finishedAgent world
            other <- inOtherRun world $ do
                other <- ranIn world otherNotes
                other <$ takenOverBy world "s9" Null other
            editLogIn world otherNotes appendUnread

            (said, fixes) <- refusal world "" (archive agent)

            (said, take 1 fixes)
                `shouldBe` ( "state chief: run "
                                <> other
                                <> " - this session may lead it, and this kernel cannot read its log"
                           , ["state dump " <> other <> "  # to see what it holds"]
                           )

        it "another run its session started after a stop and never bound" $ \world -> do
            agent <- agentOf world []
            stoppedIn world
            addWorktree world "/more"
            other <- asAgent world $ do
                atWorktree world "/more"
                startedIn world ["--notes", "/more-notes"]

            (said, _) <- refusal world "" (archive agent)

            said `shouldBe` "state chief: run " <> other <> " - this engineer run goes on"

        it "a 10x run in a linked worktree of a repository with no remote" $ \world -> do
            agent <- agentOf world ["--flow", "10x"]
            asAgent world (traverse_ (succeeded <=< state world) finishing)
            reaching Remoteless world

            (said, _) <- refusal world "" (archive agent)

            said
                `shouldBe` "state chief: worktree /agent - its repository has no remote, so its work is nowhere else"

        it "a PR never handed over, open or one GitHub does not tell of" $ \world -> do
            agent <- agentWithDraft world
            down <- refusal world "" (archive agent)
            gitHubSays world "OPEN" (headOf 0)

            open <- refusal world "" (archive agent)

            (down, open)
                `shouldBe` (
                               ( "state chief: PR "
                                    <> prUrl
                                    <> " - GitHub did not say where it stands: gh api graphql: HTTP 502: Bad Gateway, held by run "
                                    <> agent
                               , ["archive again once it can be read"]
                               )
                           ,
                               ( "state chief: PR " <> prUrl <> " - it is open, held by run " <> agent
                               , ["gh pr view " <> prUrl <> "  # merge or close it, then archive again"]
                               )
                           )

        for_
            [
                ( "local changes"
                , \world -> putFile world "/agent/new.txt" "x"
                , "it holds work that is nowhere else: it holds files: ?? /agent/new.txt"
                )
            ,
                ( "commits not pushed"
                , reaching Unpushed
                , "it holds work that is nowhere else: its HEAD holds commits no branch of origin reaches"
                )
            ,
                ( "no remote"
                , reaching Remoteless
                , "its repository has no remote, so its work is nowhere else"
                )
            ,
                ( "a silent origin"
                , reaching (OriginDown "no route")
                , "it could not be checked for local work: no route"
                )
            ]
            $ \(what, change, why) -> it ("a worktree with " <> what) $ \world -> do
                agent <- finishedAgent world
                () <- change world

                (said, _) <- refusal world "" (archive agent)

                said `shouldBe` "state chief: worktree /agent - " <> why

        it "commits past the merged head" $ \world -> do
            agent <- agentWithPr world
            reaching Unpushed world
            let merged = Sha (Text.replicate 40 "a")
            modifyIORef' world (\w -> w {originPulls = [(1, merged)]})
            gitHubSays world "MERGED" merged

            (said, _) <- refusal world "" (archive agent)

            said
                `shouldBe` "state chief: worktree /agent - it holds work that is nowhere else: its HEAD holds commits no branch of origin reaches"

        it "every reason at once, each named" $ \world -> do
            agent <- agentWithDraft world
            putFile world "/agent/new.txt" "x"

            ran <- state world (archive agent)

            (ran.code, map (Text.takeWhile (/= '-')) (take 2 ran.err))
                `shouldBe` (2, ["state chief: PR " <> prUrl <> " ", "also worktree /agent "])

    describe "a question the run still asks" $ do
        it "is settled as the refusal says, then no longer refuses" $ \world -> do
            agent <- agentOf world ["--flow", "architect"]
            _ <- asAgent world (askedQId world picking)
            fixes <- fixesOf world (archive agent)

            asAgent world (traverse_ (ranAsWritten world) fixes)

            ran <- state world (archive agent)
            ran.code `shouldBe` 0

        it "is settled in a stopped architect's run as the refusal says" $ \world -> do
            agent <- agentOf world ["--flow", "architect"]
            _ <- asAgent world (askedQId world picking)
            stoppedIn world
            fixes <- fixesOf world (archive agent)

            asAgent world (traverse_ (ranAsWritten world) fixes)

            ran <- state world (archive agent)
            (length fixes, ran.code) `shouldBe` (4, 0)

        it "is settled with a second one between one reopen and one stop" $ \world -> do
            agent <- agentOf world ["--flow", "architect"]
            for_ [picking, ["--kind", "Pick", "which", "store?"]] $
                asAgent world . askedQId world
            stoppedIn world
            fixes <- fixesOf world (archive agent)

            asAgent world (traverse_ (ranAsWritten world) fixes)

            ran <- state world (archive agent)
            (map (Text.unwords . take 2 . Text.words) fixes, ran.code)
                `shouldBe` (
                               [ "state init"
                               , "state forward"
                               , "state answer"
                               , "state forward"
                               , "state answer"
                               , "state stop"
                               ]
                           , 0
                           )

        it "leaves only the user's hand once its run finished with it in triage" $ \world -> do
            agent <- agentOf world []
            agentRecords world [["override", "gaps", "the", "test", "ends", "here"]]
            qid <- asAgent world (askedQId world picking)
            _ <- asAgent world (succeeded =<< state world ["record", "gaps.done"])

            refused <- refusal world "" (archive agent)

            refused
                `shouldBe` ( "state chief: question "
                                <> qid
                                <> " - run "
                                <> agent
                                <> " still asks it: which lib?"
                           , [byHand]
                           )

    describe "the pass" $ do
        it "names the session of a finished run, nobody at work, and logs nothing" $ \world -> do
            agent <- finishedAgent world
            before' <- loggedEventsIn world agentNotes

            passed <- passOf world agent

            after' <- loggedEventsIn world agentNotes
            (passed, after') `shouldBe` (passJson Null False, before')

        it "names the session of a stopped run, which fell short of its end" $ \world -> do
            agent <- agentOf world []
            stoppedIn world

            passed <- passOf world agent

            passed `shouldBe` passJson Null True

        it "takes a PR handed over, open or one GitHub does not tell of" $ \world -> do
            agent <- agentWithPr world
            down <- passOf world agent
            gitHubSays world "OPEN" (headOf 0)

            open <- passOf world agent

            [down, open] `shouldBe` replicate 2 (passJson Null True)

        it "takes the open PR a run handed over before it stopped" $ \world -> do
            agent <- agentOf world []
            asAgent world (readied world)
            stoppedIn world
            gitHubSays world "OPEN" (headOf 0)

            passed <- passOf world agent

            passed `shouldBe` passJson Null True

        it "takes a merged PR whose branch is gone from origin" $ \world -> do
            agent <- agentWithPr world
            reaching Unpushed world
            gitHubSays world "MERGED" (headOf 0)

            passed <- passOf world agent

            passed `shouldBe` passJson Null False

        for_
            [
                ( "changes in the main checkout the session was launched from"
                , \world -> putFile world "/work/new.txt" "x"
                )
            , ("a worktree that is gone", (`removeWorktree` agentWorktree))
            ]
            $ \(what, change) -> it ("does not mind " <> what) $ \world -> do
                agent <- finishedAgent world
                () <- change world

                passed <- passOf world agent

                passed `shouldBe` passJson Null False

        it "tells of an architect's child on no task only to wait for it" $ \world -> do
            agent <- agentOf world ["--flow", "architect"]
            child <- asAgent world $ do
                atPromptSpawn world
                addWorktree world childWorktree
                untaskedChild world agent

            passed <- passOf world agent

            passed
                `shouldBe` passJson
                    ( String
                        ( "still at work: run "
                            <> agent
                            <> " is in its turn: wait until the turn ends; child run "
                            <> child
                            <> " (engineer) of run "
                            <> agent
                            <> " has not handed back: wait for it. Then archive again, or ask the user to end the session by hand"
                        )
                    )
                    True

        it "tells of a child on a task how to record that its agent is gone" $ \world -> do
            agent <- agentOf world ["--flow", "architect"]
            (tenX, child) <- asAgent world $ do
                atPromptSpawn world
                addWorktree world "/ten-x"
                atWorktree world "/ten-x"
                tenX <-
                    startedIn world ["--flow", "10x", "--notes", "/ten-x-notes", "--parent", agent]
                traverse_ (succeeded <=< state world) (breakdownArgs [plainTask "t1" []])
                addWorktree world childWorktree
                (tenX,) <$> childRun world tenX "/child" "t1"

            ran <- succeeded =<< state world (archive agent)

            Text.concat ran
                `shouldSatisfy` Text.isInfixOf
                    ( "for each child whose agent is gone, in run "
                        <> tenX
                        <> ": state record gone "
                        <> child
                    )

        it "refuses no more once a stopped run's child is recorded as gone, as it says" $ \world -> do
            agent <- agentOf world ["--flow", "10x"]
            asAgent world $ do
                traverse_ (succeeded <=< state world) (breakdownArgs [plainTask "t1" []])
                addWorktree world childWorktree
                void (childRun world agent "/child" "t1")
            stoppedIn world
            repairs <- repairsOf world agent

            asAgent world (traverse_ (ranAsWritten world) repairs)

            passed <- passOf world agent
            (length repairs, last repairs, passed)
                `shouldBe` (3, "state stop failed \"<why>\"", passJson Null True)

        it "gives the children of a stopped run one reopen first and one stop last" $ \world -> do
            agent <- agentOf world ["--flow", "10x"]
            asAgent world $ do
                traverse_
                    (succeeded <=< state world)
                    (breakdownArgs [plainTask "t1" [], plainTask "t2" []])
                for_ [("/child", "t1"), ("/child2", "t2")] $ \(name, task) -> do
                    addWorktree world (name <> "-work")
                    atWorktree world (name <> "-work")
                    startedIn
                        world
                        ["--notes", Text.pack name, "--parent", agent, "--task", task]
            stoppedIn world
            repairs <- repairsOf world agent

            asAgent world (traverse_ (ranAsWritten world) repairs)

            passed <- passOf world agent
            (map (Text.unwords . take 2 . Text.words) repairs, passed)
                `shouldBe` ( ["state init", "state record", "state record", "state stop"]
                           , passJson Null True
                           )

        for_
            [ (lost <> " with " <> held, lose, change, why)
            | (lost, lose) <-
                [ ("recorded as gone by mistake", recordedGone)
                , ("whose spawn is voided", spawnVoided)
                ]
            , (held, change, why) <-
                [
                    ( "local changes"
                    , \world -> putFile world (childWorktree <> "/new.txt") "x"
                    , "it holds files: ?? /child-work/new.txt"
                    )
                ,
                    ( "commits not pushed"
                    , \world ->
                        modifyIORef' world $ \w ->
                            w {reaches = Map.insert childWorktree Unpushed w.reaches}
                    , "its HEAD holds commits no branch of origin reaches"
                    )
                ]
            ]
            $ \(what, lose, change, why) ->
                it ("is refused by the worktree of a child " <> what) $ \world -> do
                    agent <- agentOf world ["--flow", "10x"]
                    child <- asAgent world $ do
                        traverse_ (succeeded <=< state world) (breakdownArgs [plainTask "t1" []])
                        addWorktree world childWorktree
                        childRun world agent "/child" "t1"
                    () <- change world
                    asAgent world $ do
                        lose world child
                    stoppedIn world

                    (said, _) <- refusal world "" (archive agent)

                    said
                        `shouldBe` "state chief: worktree /child-work - it holds work that is nowhere else: "
                            <> why

        it "refuses no more once a stopped run's agent is voided, as it says" $ \world -> do
            agent <- agentOf world []
            stoppedIn world
            editLogIn world agentNotes (appendEvent (leadSpawn (AgentRole "researcher")))
            repairs <- repairsOf world agent

            asAgent world (traverse_ (ranAsWritten world) repairs)

            passed <- passOf world agent
            (length repairs, passed) `shouldBe` (1, passJson Null True)

    describe "--ended" $ do
        it
            "names each run of the session, consumes both items and says how the stopped one goes on"
            $ \world -> do
                agent <- agentOf world []
                stoppedIn world
                addWorktree world "/more"
                second <- asAgent world $ do
                    atWorktree world "/more"
                    second <- boundHere world "s9" "/more-notes"
                    second <$ records world finishing
                approverSet world
                live <- (.live) <$> readIORef world
                besideChief world [LineageGen.live "s9" Resting]
                woken <- state world ["chief", "watch"]
                modifyIORef' world (\w -> w {live})

                out <- succeeded =<< state world (ended agent)

                archived <- consumed world
                out
                    `shouldBe` [ "archived "
                                    <> agent
                                    <> " engineer, stopped: failed no access and "
                                    <> second
                                    <> " engineer, finished: session s9 was already gone; to go on with it, in that session: state init --resume "
                                    <> agent
                                    <> " --reopen \"<why>\""
                               ]
                (length (allAfter "item " woken), Set.fromList (foldMap snd archived))
                    `shouldBe` (2, Set.fromList (allAfter "item " woken))
                deeds world
                    >>= ( `shouldBe`
                            [Archived (runId closed) (SessionId "s9") | closed <- [agent, second]]
                        )

        it "consumes the item of the run it archived, and none of one it refused" $ \world -> do
            agent <- finishedAgent world
            approverSet world
            live <- (.live) <$> readIORef world
            besideChief world [LineageGen.live "s9" Resting]
            woken <- state world ["chief", "watch"]
            headings woken.out `shouldBe` ["an agent is done"]
            handle <- firstAfter "item " woken
            modifyIORef' world (\w -> w {live})

            _ <- state world (endedAs "s7" "gone" agent)
            refused <- consumed world
            _ <- succeeded =<< state world (ended agent)
            archived <- consumed world

            (refused, archived) `shouldBe` ([], [(ArchivedCase, [handle])])
            deeds world >>= (`shouldBe` [Archived (runId agent) (SessionId "s9")])

        it "refuses once another session leads the run, logging and unlocking nothing" $ \world -> do
            agent <- agentOf world ["--flow", "architect"]
            asAgent world (takenOverBy world "s7" Null agent)
            before' <- (,) <$> loggedEventsIn world agentNotes <*> locksOf world

            refused <- refusal world "" (ended agent)

            after' <- (,) <$> loggedEventsIn world agentNotes <*> locksOf world
            (refused, after')
                `shouldBe` (
                               ( "state chief: run "
                                    <> agent
                                    <> " - session s7 leads it now, not session s9, which ended: nothing was unlocked"
                               , ["archive again, to end the session that leads it now"]
                               )
                           , before'
                           )

        it
            "logs and unlocks nothing once another session takes chief's run over before the lock"
            $ \world -> do
                agent <- finishedAgent world
                chief <- maybe (fail "no run id") pure . parseRunId =<< runOf world
                before' <- (,) <$> loggedEventsIn world agentNotes <*> locksOf world

                code <- inWorld world (takenOverFirst chief (Shell.main (ended agent)))

                after' <- (,) <$> loggedEventsIn world agentNotes <*> locksOf world
                (code, after') `shouldBe` (ExitFailure 2, before')

        for_
            [ ("how it ended without the session", ["--ended", "gone"])
            , ("the session without how it ended", ["--session", "s9"])
            , ("an empty session", ["--ended", "gone", "--session", ""])
            ]
            $ \(what, options) -> it ("refuses " <> what <> ", logging nothing") $ \world -> do
                agent <- finishedAgent world
                before' <- loggedEventsIn world agentNotes

                ran <- state world (archive agent <> options)

                after' <- loggedEventsIn world agentNotes
                (ran.code, after') `shouldBe` (2, before')

        for_
            [ ("gone", " was already gone")
            , ("interrupted", " ended")
            , ("terminated", " ended")
            ]
            $ \(how, said) -> it ("logs the end once over two runs and unlocks: " <> Text.unpack how) $ \world -> do
                agent <- finishedAgent world
                before' <- loggedEventsIn world agentNotes

                out <- traverse (succeeded <=< state world) (replicate 2 (endedBy how agent))

                after' <- loggedEventsIn world agentNotes
                locks <- locksOf world
                (out, drop (length before') after', locks)
                    `shouldBe` ( replicate 2 ["archived " <> agent <> " engineer, finished: session s9" <> said]
                               , ["session_ended"]
                               , Map.empty
                               )

        for_
            [
                ( "a lock with another reason"
                , \world -> locked world (Just "mine")
                , "chief did not lock it, its lock says: mine"
                )
            ,
                ( "a lock with no reason"
                , (`locked` Nothing)
                , "chief did not lock it, and its lock gives no reason"
                )
            ,
                ( "chief's lock while another agent it launched uses the worktree"
                , \world -> void (succeeded =<< state world (launch "s8"))
                , "session s8 was launched there and has started no run"
                )
            ,
                ( "chief's lock on local changes"
                , \world -> putFile world "/agent/new.txt" "x"
                , "it holds work that is nowhere else: it holds files: ?? /agent/new.txt"
                )
            ]
            $ \(what, change, why) -> it ("keeps and names " <> what) $ \world -> do
                agent <- finishedAgent world
                () <- change world
                before' <- locksOf world

                out <- succeeded =<< state world (ended agent)

                after' <- locksOf world
                (out, after')
                    `shouldBe` (
                                   [ "archived "
                                        <> agent
                                        <> " engineer, finished: session s9 was already gone; worktree /agent stays locked: "
                                        <> why
                                   ]
                               , before'
                               )

        it "keeps chief's lock while a later run of another agent goes on there" $ \world -> do
            agent <- finishedAgent world
            _ <- succeeded =<< state world (launch "s8")
            later' <- inSession world "s8" $ do
                _ <- boundHere world "s8" "/s8-first"
                records world finishing
                boundHere world "s8" "/s8-later"

            out <- succeeded =<< state world (ended agent)

            locks <- locksOf world
            (out, Map.size locks) `shouldBe` ([keptFor agent later' "s8"], 1)

        it
            "keeps chief's lock while an agent launched there leads a run placed elsewhere"
            $ \world -> do
                agent <- finishedAgent world
                _ <- succeeded =<< state world (launch "s8")
                addWorktree world "/s8-run"
                elsewhere <- inSession world "s8" $ do
                    _ <- boundHere world "s8" "/s8-first"
                    records world finishing
                    atWorktree world "/s8-run"
                    boundHere world "s8" "/s8-later"

                out <- succeeded =<< state world (ended agent)

                locks <- locksOf world
                (out, Map.size locks) `shouldBe` ([keptFor agent elsewhere "s8"], 1)

        it "keeps chief's lock while a run another session took over goes on there" $ \world -> do
            agent <- finishedAgent world
            taken <- asAgent world (boundHere world "s9" "/s9-later")
            inSession world "s7" (takenOverBy world "s7" Null taken)

            out <- succeeded =<< state world (ended agent)

            locks <- locksOf world
            (out, Map.size locks) `shouldBe` ([keptFor agent taken "s7"], 1)

        it "unlocks once the run of another agent there is over" $ \world -> do
            agent <- finishedAgent world
            _ <- succeeded =<< state world (launch "s8")
            inSession
                world
                "s8"
                (boundHere world "s8" "/s8-first" *> records world finishing)

            out <- succeeded =<< state world (ended agent)

            locks <- locksOf world
            (out, locks)
                `shouldBe` ( ["archived " <> agent <> " engineer, finished: session s9 was already gone"]
                           , Map.empty
                           )

        it
            "unlocks where chief launched the run's first session, once a later one led it"
            $ \world -> do
                agent <- relayedAgent world

                out <- succeeded =<< state world (endedAs "s7" "gone" agent)

                locks <- locksOf world
                (out, locks)
                    `shouldBe` ( ["archived " <> agent <> " engineer, finished: session s7 was already gone"]
                               , Map.empty
                               )

        it "names where chief launched the run's first session, when it stays locked" $ \world -> do
            agent <- relayedAgent world
            putFile world "/agent/new.txt" "x"
            before' <- locksOf world

            out <- succeeded =<< state world (endedAs "s7" "gone" agent)

            locks <- locksOf world
            (out, locks)
                `shouldBe` (
                               [ "archived "
                                    <> agent
                                    <> " engineer, finished: session s7 was already gone; worktree /agent stays locked: it holds work that is nowhere else: it holds files: ?? /agent/new.txt"
                               ]
                           , before'
                           )

    describe "a child another session leads, below a run that is over"
        $ for_
            [
                ( "--ended"
                , ended
                , \agent -> "archived " <> agent <> " engineer, finished: session s9 was already gone; "
                )
            , ("--dead", const sweep, \agent -> "closed " <> agent <> ": it was over; ")
            ]
        $ \(name, settling, said) -> it ("keeps its worktree locked and is named: " <> name) $ \world -> do
            agent <- agentOf world []
            addWorktree world childWorktree
            lockedAlso world childWorktree
            child <- inSession world "u" $ do
                child <- untaskedChild world agent
                child <$ takenOverBy world "u" Null child
            agentRecords world finishing
            quietFor 25 world

            out <- succeeded =<< state world (settling agent)

            out `shouldBe` [said agent <> staysFor childWorktree child "u"]
            locksOf world >>= (`shouldBe` [childWorktree]) . Map.keys

    describe "--dead" $ do
        it "closes an open run by chief's own word, and says what it leaves" $ \world -> do
            agent <- agentOf world []
            agentRecords world []
            void . asAgent world $ succeeded =<< state world ("ask" : picking)
            void . asAgent world $ succeeded =<< state world ["forward", agent <> ":4"]
            quietFor 25 world
            closing <- state world sweep
            (closing.code, closing.out, closing.err)
                `shouldBe` (0, ["closed " <> agent <> ": question R4 unanswered", reviveFix], [])
            locksOf world >>= (`shouldBe` Map.empty)
            -- Stamped with the dead session, the stop would undo that session's end.
            written <- loggedIn world agentNotes
            [ (line.session, line.event)
              | line <- drop (length written - 2) written
              ]
                `shouldSatisfy` \case
                    [ (Just (SessionId "s9"), Observed (SessionEnded EndedByChiefsClose Nothing))
                        , (Just (SessionId "s1"), Stopped stop)
                        ] ->
                            stop.reason == ClosedByChief
                    _ -> False

        it "closes nothing the second time" $ \world -> do
            _ <- agentOf world []
            quietFor 25 world
            _ <- succeeded =<< state world sweep
            before' <- loggedIn world agentNotes
            quietFor 25 world
            again <- succeeded =<< state world sweep
            again `shouldBe` ["no run to close, 0 dead for less than 24 h"]
            loggedIn world agentNotes >>= (`shouldBe` before')

        it "finishes a sweep cut short once the session's end was logged" $ \world -> do
            agent <- agentOf world []
            quietFor 25 world
            editLogIn
                world
                agentNotes
                (appendEvent (Observed (SessionEnded EndedByChiefsClose Nothing)))
            before' <- loggedIn world agentNotes
            done <- succeeded =<< state world sweep
            done `shouldBe` ["closed " <> agent, reviveFix]
            locksOf world >>= (`shouldBe` Map.empty)
            written <- drop (length before') <$> loggedIn world agentNotes
            map (.event) written `shouldSatisfy` \case
                [Stopped stop] -> stop.reason == ClosedByChief
                _ -> False

        it "closes the others when one fails, and says which" $ \world -> do
            failing <- agentOf world []
            other <- otherAgent world
            quietFor 25 world
            storeDownFor world agentNotes
            swept <- state world sweep
            (swept.code, swept.out) `shouldBe` (1, ["closed " <> other, reviveFix])
            swept.err `shouldSatisfy` \case
                [failed, fix] ->
                    ("failed " <> failing <> ": ") `Text.isPrefixOf` failed
                        && fix == "fix: run chief archive --dead again: it closes those left"
                _ -> False

        it "finishes a sweep killed before it unlocked a finished run's worktree" $ \world -> do
            agent <- finishedAgent world
            quietFor 25 world
            _ <- ranProgram world (killedAtLockOf agentWorktree (Shell.main sweep))

            done <- succeeded =<< state world sweep

            done `shouldBe` ["closed " <> agent <> ": it was over"]
            locksOf world >>= (`shouldBe` Map.empty)

        it "says what it closed before it goes on, so a sweep cut short has said it" $ \world -> do
            agent <- agentOf world []
            _ <- otherAgent world
            quietFor 25 world

            killed <- ranProgram world (killedAtLockOf otherWorktree (Shell.main sweep))

            (killed.code, killed.out) `shouldBe` (143, ["closed " <> agent])

        it "leaves a run resumed while the sweep looks at its worktree" $ \world -> do
            agent <- agentOf world []
            quietFor 25 world
            before' <- locksOf world

            (swept, written) <-
                sweptAsResumed world agentNotes agent (\case LocalWork _ -> True; _ -> False)

            swept `shouldBe` [leftAlone agent]
            written `shouldSatisfy` \case
                [SessionStarted _] -> True
                _ -> False
            locksOf world >>= (`shouldBe` before')

        it "stops no run resumed while the sweep unlocks its worktree" $ \world -> do
            agent <- agentOf world []
            quietFor 25 world

            (swept, written) <-
                sweptAsResumed
                    world
                    agentNotes
                    agent
                    (\case WorktreeUnlock _ _ -> True; _ -> False)

            swept `shouldBe` [leftAlone agent]
            written `shouldSatisfy` \case
                [SessionStarted _] -> True
                _ -> False

        it
            "closes a quiet run and leaves a younger one of its session locked and unended"
            $ \world -> do
                agent <- agentOf world []
                quietFor 24 world
                younger <- otherAgentOf world "s9"
                lockedAlso world otherWorktree
                quietFor 2 world
                before' <- loggedIn world otherNotes
                locks <- locksOf world

                swept <- succeeded =<< state world sweep

                swept
                    `shouldBe` [ "closed " <> agent <> ": " <> staysFor agentWorktree younger "s9"
                               , reviveFix
                               ]
                loggedIn world otherNotes >>= (`shouldBe` before')
                locksOf world >>= (`shouldBe` locks)

                quietFor 22 world
                last' <- succeeded =<< state world sweep
                last' `shouldBe` ["closed " <> younger, reviveFix]
                locksOf world >>= (`shouldBe` Map.empty)

        it
            "leaves the worktree a closed run shares with a younger one of its session locked"
            $ \world -> do
                agent <- finishedAgent world
                quietFor 24 world
                younger <- asAgent world (boundHere world "s9" "/s9-later")
                quietFor 2 world
                before' <- loggedIn world "/s9-later"
                locks <- locksOf world

                swept <- succeeded =<< state world sweep

                swept
                    `shouldBe` [ "closed "
                                    <> agent
                                    <> ": it was over; "
                                    <> staysFor agentWorktree younger "s9"
                               ]
                again <- succeeded =<< state world sweep
                again `shouldBe` ["no run to close, 1 dead for less than 24 h"]
                loggedIn world "/s9-later" >>= (`shouldBe` before')
                locksOf world >>= (`shouldBe` locks)

        it
            "leaves the worktree of another run's child locked, whose session led the run it closes"
            $ \world -> do
                root <- otherAgentOf world "u"
                parent <- agentOf world []
                addWorktree world childWorktree
                lockedAlso world childWorktree
                _ <- succeeded =<< state world (launchAt childWorktree "u")
                child <- inSession world "u" $ do
                    child <- untaskedChild world parent
                    child <$ takenOverBy world "u" Null child
                quietFor 24 world
                addWorktree world "/three"
                younger <-
                    inSession world "s9" (atWorktree world "/three" *> boundHere world "s9" "/r2")
                quietFor 1 world
                before' <- traverse (loggedIn world) ["/child", "/r2"]
                locks <- locksOf world

                swept <- succeeded =<< state world sweep

                swept
                    `shouldBe` [ "closed " <> root <> ": " <> staysFor childWorktree child "u"
                               , "closed "
                                    <> parent
                                    <> ": "
                                    <> staysFor agentWorktree younger "s9"
                                    <> "; "
                                    <> staysFor childWorktree child "u"
                               , reviveFix
                               ]
                traverse (loggedIn world) ["/child", "/r2"] >>= (`shouldBe` before')
                locksOf world >>= (`shouldBe` locks)

        it "leaves a run whose child went on while the sweep looks at its worktree" $ \world -> do
            agent <- agentOf world []
            addWorktree world childWorktree
            child <- asAgent world $ do
                child <- untaskedChild world agent
                child <$ takenOverBy world "s9" Null child
            quietFor 25 world
            locks <- locksOf world

            (swept, written) <-
                sweptAsResumed world agentNotes child (\case LocalWork _ -> True; _ -> False)

            (swept, written) `shouldBe` ([leftAlone agent], [])
            locksOf world >>= (`shouldBe` locks)

        it "closes every dead run of a session, each in its own log" $ \world -> do
            agent <- agentOf world []
            other <- otherAgentOf world "s9"
            quietFor 25 world

            swept <- succeeded =<< state world sweep

            swept
                `shouldBe` [ "closed " <> agent <> ": " <> staysFor agentWorktree other "s9"
                           , "closed " <> other
                           , reviveFix
                           ]
            locksOf world >>= (`shouldBe` Map.empty)
            for_ [agentNotes, otherNotes] $ \notes' -> do
                written <- loggedIn world notes'
                drop (length written - 2) (map (.event) written) `shouldSatisfy` \case
                    [Observed (SessionEnded EndedByChiefsClose Nothing), Stopped _] -> True
                    _ -> False
            again <- succeeded =<< state world sweep
            again `shouldBe` ["no run to close, 0 dead for less than 24 h"]

        it
            "unlocks what a session's runs shared, though a closed one left a child unfinished"
            $ \world -> do
                agent <- agentOf world []
                _ <- asAgent world (untaskedChild world agent)
                other <- otherAgentOf world "s9"
                quietFor 25 world

                swept <- succeeded =<< state world sweep

                drop 1 swept `shouldBe` ["closed " <> other, reviveFix]
                locksOf world >>= (`shouldBe` Map.empty)

        it "names an open PR, and a relayed answer its agent did not use yet" $ \world -> do
            agent <- agentOf world []
            asked <- asAgent world (readied world *> askedToUser world)
            _ <- succeeded =<< state world ["answer", asked <> " 3", "--said", "3"]
            gitHubSays world "OPEN" (headOf 0)
            quietFor 25 world
            done <- succeeded =<< state world sweep
            done
                `shouldBe` [ "closed "
                                <> agent
                                <> ": answer to "
                                <> codeFor "R" asked
                                <> " not used yet; open PR "
                                <> prUrl
                           , reviveFix
                           ]

        it "still names an unused answer once the run was closed and revived" $ \world -> do
            agent <- agentOf world []
            asked <- asAgent world (askedToUser world)
            _ <- succeeded =<< state world ["answer", asked <> " 3", "--said", "3"]
            quietFor 25 world
            closed <- succeeded =<< state world sweep

            _ <- succeeded =<< state world ["chief", "start", "revive", agent]

            opened <- state world ["chief", "open"]
            filter ("unmoved\t" `Text.isPrefixOf`) opened.out
                `shouldBe` [Text.intercalate "\t" ["unmoved", asked, agent, "s9"]]
            quietFor 25 world
            closedAgain <- succeeded =<< state world sweep
            [closed, closedAgain]
                `shouldBe` replicate
                    2
                    [ "closed " <> agent <> ": answer to " <> codeFor "R" asked <> " not used yet"
                    , reviveFix
                    ]

        it "closes a finished run by its session's end alone" $ \world -> do
            agent <- finishedAgent world
            quietFor 25 world
            before' <- loggedIn world agentNotes

            done <- succeeded =<< state world sweep

            done `shouldBe` ["closed " <> agent <> ": it was over"]
            written <- drop (length before') <$> loggedIn world agentNotes
            map (.event) written
                `shouldBe` [Observed (SessionEnded EndedByChiefsClose Nothing)]

        it "closes a review with no word of a revive, which refuses one" $ \world -> do
            agent <- agentOf world ["--flow", "review", "--pr", prUrl]
            quietFor 25 world

            done <- succeeded =<< state world sweep

            done `shouldBe` ["closed " <> agent]

        it "closes a run whose worktree is gone" $ \world -> do
            agent <- agentOf world []
            removeWorktree world agentWorktree
            quietFor 25 world
            done <- succeeded =<< state world sweep
            done `shouldBe` ["closed " <> agent, reviveFix]

        it "keeps the lock of a worktree that holds work, and deletes nothing" $ \world -> do
            agent <- agentOf world []
            reaching Unpushed world
            quietFor 25 world
            done <- succeeded =<< state world sweep
            Text.concat done
                `shouldSatisfy` Text.isPrefixOf ("closed " <> agent <> ": worktree /agent stays locked: ")
            locksOf world >>= (`shouldBe` [agentWorktree]) . Map.keys

        it "names the work a closed run's child holds, and the child's worktree" $ \world -> do
            agent <- agentOf world []
            addWorktree world childWorktree
            _ <- asAgent world (untaskedChild world agent)
            putFile world "/child-work/new.txt" "x"
            quietFor 25 world

            swept <- succeeded =<< state world sweep

            swept
                `shouldBe` [ "closed "
                                <> agent
                                <> ": worktree /child-work: it holds work that is nowhere else: it holds files: ?? /child-work/new.txt"
                           , reviveFix
                           ]
            locksOf world >>= (`shouldBe` Map.empty)

        for_
            [ ("nobody", unlocked, [])
            ,
                ( "another"
                , (`locked` Just "mine")
                , ["worktree /agent stays locked: chief did not lock it, its lock says: mine"]
                )
            ]
            $ \(holder, relock, lockSaid) -> it ("names the work in a worktree locked by " <> holder) $ \world -> do
                agent <- agentOf world []
                () <- relock world
                putFile world "/agent/new.txt" "x"
                before' <- locksOf world
                quietFor 25 world
                done <- succeeded =<< state world sweep
                done
                    `shouldBe` [ "closed "
                                    <> agent
                                    <> ": "
                                    <> Text.intercalate
                                        "; "
                                        ( lockSaid
                                            <> [ "worktree /agent: it holds work that is nowhere else: it holds files: ?? /agent/new.txt"
                                               ]
                                        )
                               , reviveFix
                               ]
                locksOf world >>= (`shouldBe` before')

        it "leaves a run quiet for less than a day" $ \world -> do
            _ <- agentOf world []
            before' <- loggedIn world agentNotes
            quietFor 23 world

            swept <- succeeded =<< state world sweep

            swept `shouldBe` ["no run to close, 1 dead for less than 24 h"]
            loggedIn world agentNotes >>= (`shouldBe` before')

        it "leaves a quiet run whose session runs" $ \world -> do
            _ <- agentOf world []
            before' <- loggedIn world agentNotes
            quietFor 25 world
            besideChief
                world
                [LineageGen.live "s9" Resting]

            swept <- succeeded =<< state world sweep

            swept `shouldBe` ["no run to close, 0 dead for less than 24 h"]
            loggedIn world agentNotes >>= (`shouldBe` before')

        it "leaves a quiet run chief revived, before its new session binds it" $ \world -> do
            agent <- agentOf world []
            quietFor 25 world
            _ <- succeeded =<< state world ["chief", "start", "revive", agent]
            swept <- succeeded =<< state world sweep
            swept `shouldBe` ["no run to close, 1 dead for less than 24 h"]

        it "closes nothing when a run is named beside it" $ \world -> do
            agent <- agentOf world []
            before' <- loggedIn world agentNotes
            quietFor 25 world

            beside <- state world (sweep <> [agent])

            (beside.code, beside.out) `shouldBe` (2, [])
            loggedIn world agentNotes >>= (`shouldBe` before')

        it "closes nothing when a session cannot be judged" $ \world -> do
            _ <- agentOf world []
            before' <- loggedIn world agentNotes
            quietFor 25 world
            modifyIORef'
                world
                (\w -> w {live = Partial "session s4: its file is no JSON" []})

            unjudged <- state world sweep

            (unjudged.code, unjudged.out) `shouldBe` (2, [])
            Text.concat unjudged.err
                `shouldSatisfy` \err -> all (`Text.isInfixOf` err) ["session s4", "fix: "]
            loggedIn world agentNotes >>= (`shouldBe` before')

-- | The line that keeps the agent's worktree locked for this run of this session.
keptFor :: Text -> Text -> Text -> Text
keptFor agent user session =
    "archived "
        <> agent
        <> " engineer, finished: session s9 was already gone; "
        <> staysFor agentWorktree user session

-- | This worktree stays locked for a run of this session.
staysFor :: FilePath -> Text -> Text -> Text
staysFor place user session =
    "worktree "
        <> Text.pack place
        <> " stays locked: run "
        <> user
        <> " goes on, led by session "
        <> session

sweep :: [Text]
sweep = ["chief", "archive", "--dead"]

leftAlone :: Text -> Text
leftAlone run =
    "left "
        <> run
        <> ": it or a run below it went on since this sweep began"

reviveFix :: Text
reviveFix = "fix: to bring one back: chief start revive <run>"

{- | What a sweep prints, and what it leaves new in the log in these notes, when
the session that leads this run resumes it as git is asked this.
-}
sweptAsResumed ::
    IORef World ->
    FilePath ->
    Text ->
    (forall m a. Git m a -> Bool) ->
    IO ([Text], [Event])
sweptAsResumed world dir resumed asked = do
    run <- maybe (fail "no run id") pure (parseRunId resumed)
    before' <- loggedIn world dir
    now <- (.clock) <$> readIORef world
    swept <-
        succeeded
            =<< ranProgram world (asGitIsAsked asked (resumedAt now run) (Shell.main sweep))
    written <- drop (length before') <$> loggedIn world dir
    pure (swept, map (.event) written)

-- | The process killed as git is asked for the lock of this worktree.
killedAtLockOf :: (Git :> es) => FilePath -> Eff es ExitCode -> Eff es ExitCode
killedAtLockOf place program =
    asGitIsAsked
        (\case LockAt path -> path == place; _ -> False)
        (throwIO ThreadKilled)
        program
        `catch` \(_ :: AsyncException) -> pure (ExitFailure 143)

-- | So many hours later, only chief's session runs.
quietFor :: NominalDiffTime -> IORef World -> IO ()
quietFor hours world = later world (hours * 60 * 60) *> besideChief world []

-- | Session s1 leads as chief at @/work@, of a repository with an origin.
fleetWorld :: IO (IORef World)
fleetWorld = do
    world <- newWorld
    withOrigin world "https://github.com/o/r.git"
    world <$ chiefOf world

archive, ended :: Text -> [Text]
archive agent = ["chief", "archive", agent]
ended = endedBy "gone"

-- | Session s9 ended so.
endedBy :: Text -> Text -> [Text]
endedBy = endedAs "s9"

-- | This session ended so.
endedAs :: Text -> Text -> Text -> [Text]
endedAs session how agent = archive agent <> ["--ended", how, "--session", session]

byHand :: Text
byHand = "ask the user to end the session by hand"

-- | A question of a kind the run must rule on or forward itself.
picking :: [Text]
picking = ["--kind", "Pick", "which", "lib?"]

-- | The JSON a passing call prints.
passOf :: IORef World -> Text -> IO (Maybe Value)
passOf world agent =
    decodeStrictText . Text.concat <$> (succeeded =<< state world (archive agent))

-- | The pass of session s9: who refuses while it lives, and whether what its text asks still counts.
passJson :: Value -> Bool -> Maybe Value
passJson live unfinished =
    Just
        ( object
            [ "session" .= String "s9"
            , "harness" .= String "claude-code"
            , "transcript" .= transcriptFile
            , "unfinished" .= unfinished
            , "refuse_if_live" .= live
            ]
        )

-- | GitHub gives 'prUrl' this state and head.
gitHubSays :: IORef World -> Text -> Sha -> IO ()
gitHubSays world pr (Sha at) = modifyIORef' world $ \w ->
    w
        { graphql =
            [
                ( prStateQuery (PrAddress (Repo "o" "r") 1)
                , object
                    [ "data"
                        .= object
                            [ "repository"
                                .= object ["pullRequest" .= object ["state" .= pr, "headRefOid" .= at]]
                            ]
                    ]
                )
            ]
        }

reaching :: Reach -> IORef World -> IO ()
reaching reach world = modifyIORef' world (\w -> w {reaches = Map.singleton agentWorktree reach})

successor :: Launch
successor = Launch (Successor (titled "a") (titled "b") (titled "c")) 1

-- | The id of the run started in these notes.
ranIn :: IORef World -> FilePath -> IO Text
ranIn world dir =
    loggedIn world dir >>= \case
        first : _ -> pure (runIdText first.run)
        [] -> fail ("no run in " <> dir)

{- | A run started with these arguments in 'agentWorktree', locked by chief, by
session s9, which chief launched there and which leads it; its id.
-}
agentOf :: IORef World -> [Text] -> IO Text
agentOf world argv = do
    addWorktree world agentWorktree
    launchedLocked world
    asAgent world $ do
        agent <- startedIn world (["--notes", Text.pack agentNotes] <> argv)
        agent <$ takenOverBy world "s9" Null agent

-- | 'otherAgentOf' a session of its own.
otherAgent :: IORef World -> IO Text
otherAgent world = otherAgentOf world "s7"

-- | A second run, which this session leads in 'otherWorktree'; its id.
otherAgentOf :: IORef World -> Text -> IO Text
otherAgentOf world session = do
    addWorktree world otherWorktree
    inSession
        world
        (Text.unpack session)
        (atWorktree world otherWorktree *> boundHere world session (Text.pack otherNotes))

-- | Session s9 launched by chief in 'agentWorktree', which chief locked for it.
launchedLocked :: IORef World -> IO ()
launchedLocked world = do
    locked world (Just "chief")
    void (succeeded =<< state world (launch "s9"))

{- | A finished engineer's run placed in a worktree of its own: session s9, which
chief launched in 'agentWorktree', began it, and session s7 took it over; its id.
-}
relayedAgent :: IORef World -> IO Text
relayedAgent world = do
    addWorktree world agentWorktree
    launchedLocked world
    addWorktree world "/run"
    agent <-
        asAgent world (atWorktree world "/run" *> boundHere world "s9" "/run-notes")
    agent
        <$ inSession
            world
            "s7"
            ( atWorktree world "/run"
                *> takenOverBy world "s7" Null agent
                *> records world finishing
            )

-- | An architect's run at the spawn of the engineer it wrote a prompt for.
atPromptSpawn :: IORef World -> IO ()
atPromptSpawn world =
    traverse_
        (succeeded <=< state world)
        [ ["record", "fuel.set", "balanced"]
        , ["record", "architect.prompt"]
        , ["record", "prompt_kind.engineer"]
        , ["record", "prompt_how.spawn"]
        , ["record", "spawn/brief.written", "/notes/prompt-store.md"]
        ]

-- | An engineer's run that ended with no PR.
finishedAgent :: IORef World -> IO Text
finishedAgent world = do
    agent <- agentOf world []
    agent <$ agentRecords world finishing

-- | A run's way out of its flow: an engineer's once its Fuel is set.
finishing :: [[Text]]
finishing =
    [["override", "gaps", "the", "test", "ends", "here"], ["record", "gaps.done"]]

-- | The agent's run stopped short of its end.
stoppedIn :: IORef World -> IO ()
stoppedIn world =
    asAgent
        world
        (void (succeeded =<< state world ["stop", "failed", "no", "access"]))

{- | The commands the pass of this run gives, in order, for an agent of it that is
gone.
-}
repairsOf :: IORef World -> Text -> IO [Text]
repairsOf world agent = do
    said <- Text.concat <$> (succeeded =<< state world (archive agent))
    case decodeStrictText said >>= Map.lookup ("refuse_if_live" :: Text) of
        Just (String live) ->
            pure
                . Text.splitOn ", then "
                . fst
                . Text.breakOn ". Then archive again"
                . snd
                $ Text.breakOn "state " (snd (Text.breakOn "agent is gone" live))
        found -> fail ("nobody at work: " <> show found)

-- | An engineer's run that ended with 'prUrl' ready.
agentWithPr :: IORef World -> IO Text
agentWithPr world = do
    agent <- agentOf world []
    agent <$ asAgent world (handsOver world)

-- | An engineer's run that stopped with 'prUrl' made and not handed over.
agentWithDraft :: IORef World -> IO Text
agentWithDraft world = do
    agent <- agentOf world []
    agentRecords world [["artifact", prUrl, "--kind", "pr", "--tier", "useful"]]
    agent <$ stoppedIn world

-- | The agent's child on a task recorded as gone in the agent's run.
recordedGone :: IORef World -> Text -> IO ()
recordedGone world child =
    void (succeeded =<< state world ["record", "gone", child, "no", "answer"])

-- | The line that tells of the agent's one child voided in the agent's run.
spawnVoided :: IORef World -> Text -> IO ()
spawnVoided world _ = do
    rows <- loggedIn world agentNotes
    case [line.seq | line <- rows, Spawned _ <- [line.event]] of
        [told] ->
            void
                ( succeeded
                    =<< state world ["void", Text.pack (show told), "logged", "in", "error"]
                )
        found -> fail ("not one child: " <> show found)

agentRecords :: IORef World -> [[Text]] -> IO ()
agentRecords world = asAgent world . records world

-- | These calls on the run here, once its Fuel is set.
records :: IORef World -> [[Text]] -> IO ()
records world calls =
    traverse_
        (succeeded <=< state world)
        (["record", "fuel.set", "balanced"] : calls)

-- | A run started here in these notes, which this session leads; its id.
boundHere :: IORef World -> Text -> Text -> IO Text
boundHere world session notes' = do
    run <- startedIn world ["--notes", notes']
    run <$ takenOverBy world session Null run

asAgent :: IORef World -> IO a -> IO a
asAgent world = inSession world "s9"

-- | These calls as this session makes them in the agent's worktree; later ones are chief's again.
inSession :: IORef World -> String -> IO a -> IO a
inSession world session calls = do
    exported world "STATE_SESSION" session
    atWorktree world agentWorktree
    done <- calls
    atWorktree world "/work"
    done <$ sessionExported world

launch :: Text -> [Text]
launch = launchAt agentWorktree

launchAt :: FilePath -> Text -> [Text]
launchAt place session =
    [ "chief"
    , "launched"
    , "--repo"
    , "o/r"
    , "--worktree"
    , Text.pack place
    , "--branch"
    , "feat"
    , "--title"
    , "a task"
    , "--session"
    , session
    ]

agentWorktree, agentNotes, otherWorktree :: FilePath
agentWorktree = "/agent"
otherWorktree = "/two"
agentNotes = "/agent-notes"

-- | The agent's worktree locked, with this reason if one is given.
locked :: IORef World -> Maybe Text -> IO ()
locked world reason = modifyIORef' world $ \w ->
    w
        { checkouts =
            w.checkouts {locks = Map.singleton agentWorktree (LockReason <$> reason)}
        }

-- | Chief's lock on this worktree too.
lockedAlso :: IORef World -> FilePath -> IO ()
lockedAlso world place = modifyIORef' world $ \w ->
    w
        { checkouts =
            w.checkouts
                { locks = Map.insert place (Just (LockReason "chief")) w.checkouts.locks
                }
        }

unlocked :: IORef World -> IO ()
unlocked world = modifyIORef' world $ \w -> w {checkouts = w.checkouts {locks = Map.empty}}

locksOf :: IORef World -> IO (Map FilePath (Maybe LockReason))
locksOf world = (.locks) . (.checkouts) <$> readIORef world
