-- | @state answer --quote@ by chief over the doubles: its own answer, on proof.
module App.Shell.ProvenAnswerSpec (spec) where

import App.Testlib.ChiefWorld (deeds, modeWords, switchedOn)
import App.Testlib.World
import Control.Monad (void)
import Data.Aeson (Value (Null))
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef')
import Data.List.NonEmpty (nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromJust, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Engine.Graph.Step (StateName (..))
import Engine.Run.Stored.Event (EngineEvent (SpanEnded))
import Engine.Store.EventRow (EventRow (..))
import Engine.Store.Testlib.Doubles.Log (Access (Writable), withAccess)
import Facts.Notes.Api (NoteEvent (Instructed))
import Facts.Questions.Api (QuestionEvent (Answered, Asked))
import Facts.Questions.Data.Stored.Asking (Asker (ChildRun), Asking (..))
import Facts.Questions.Data.Stored.Decider (
    Decider (..),
    Proof (..),
    ProofSource (..),
 )
import Facts.Questions.Data.Stored.Question (
    Above (ParentRun),
    Kind (Pick),
    Question (..),
 )
import Facts.Review.Testlib.Fixtures (path)
import Numeric.Natural (Natural)
import Processes.Chief.Data.Stored.Event (
    AnswerBy (PlanPermission),
    AnswerGiven (by),
 )
import Processes.Chief.Data.Stored.Event qualified as ChiefEvent (
    Deed (Answered),
 )
import Processes.Chief.Effects.Sessions (SessionState (Idle))
import Run.Event (Envelope (..), Event (OfEngine, OfNote, OfQuestion))
import Run.Testlib.EventGen (answeredHere)
import Shared.Stored.Artifact (sha256Of)
import Shared.Stored.FilePath (lineFrom)
import Shared.Stored.Id (SessionId (..), parseRunId)
import Shared.Stored.PlanFile (PlanFile (..))
import Shared.Stored.QId (QId (..), parseQId)
import Shared.Stored.Quote (Quote (..))
import Shared.Stored.Reply (Reply (Chose))
import Shared.Stored.StepArtifact (Branch (..), parseNonBlank, parseRepo)
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled (absolutePath, oneLine)
import Test.Hspec (
    Spec,
    before,
    describe,
    it,
    shouldBe,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "chief's own answer on proof over the doubles" $ before newWorld $ do
    for_ ["Pick", "Design", "Scope"] $ \kind ->
        it ("records a " <> Text.unpack kind <> " answer on the user's own words") $ \world -> do
            qid <- launchedAsking world kind
            opined world qid ("READY " <> qid <> " A\nThe rule says so.\n")

            ran <- state world (onUsersWords qid)

            source <- InstructedLine <$> lastSeq world isInstructed
            proof <- proofOf world source "sqlite"
            shouldSucceedCleanly ran
            ran.out `shouldSatisfy` any (Text.isInfixOf userRule)
            answersIn world otherNotes `shouldReturn` [(Chose "A", ByProof proof)]

    it "records an answer on a line of a file at origin's main, wherever HEAD is" $ \world -> do
        qid <- launchedAsking world "Design"
        agreedOn world qid

        ran <- state world (onFile qid)

        proof <-
            proofOf
                world
                ( RepoFile
                    (fromJust (parseRepo "acme/widget"))
                    (headOf 5)
                    (path "docs/rules.md")
                    (fromJust (lineFrom 2))
                )
                "use sqlite"
        shouldSucceedCleanly ran
        ran.out `shouldSatisfy` any (Text.isInfixOf "We use sqlite, always.")
        answersIn world otherNotes `shouldReturn` [(Chose "A", ByProof proof)]

    it
        "logs nothing for the same command again, though the proof is no longer there"
        $ \world -> do
            qid <- launchedAsking world "Design"
            agreedOn world qid
            succeeds world (onFile qid)
            mainHolds world "All gone.\n"
            before' <- rowsOfBoth world

            again <- state world (onFile qid)

            after' <- rowsOfBoth world
            (again.code, after' == before') `shouldBe` (0, True)
            again.out `shouldSatisfy` any (Text.isPrefixOf "recorded already: ")

    it "gives the child that asked the same decider" $ \world -> do
        qid <- askedByChild world
        agreedOn world qid

        ran <- state world (onUsersWords qid)

        root <- answersIn world otherNotes
        (ran.code, map fst root) `shouldBe` (0, [Chose "A"])
        answersIn world midNotes `shouldReturn` root

    it "finishes, by the same command, a walk down that a crash cut short" $ \world -> do
        qid <- askedByChild world
        agreedOn world qid
        storeDownFor world midNotes
        cut <- state world (onUsersWords qid)
        cutShort <- (,) <$> answersIn world otherNotes <*> answersIn world midNotes
        modifyIORef' world (\w -> w {runs = withAccess Writable w.runs})

        again <- state world (onUsersWords qid)

        root <- answersIn world otherNotes
        (cut.code, again.code, length (fst cutShort), snd cutShort)
            `shouldBe` (0, 0, 1, [])
        root `shouldBe` fst cutShort
        answersIn world midNotes `shouldReturn` root

    for_ ["Confirm", "Security", "Stuck"] $
        \kind ->
            it ("refuses a question of kind " <> Text.unpack kind) $ \world -> do
                qid <- launchedAsking world kind
                agreedOn world qid
                refusesKind world kind (byUsersWords qid)

    describe "a plan's confirm" $ do
        for_ ["engineer", "10x"] $ \flow ->
            it
                ( "is recorded on the user's permission, with the plan file as it is then, for a run of "
                    <> Text.unpack flow
                )
                $ \world -> do
                    qid <- confirmingPlanOf world flow
                    putFile world planFile "the plan, edited since"

                    ran <- state world (onPermission qid)

                    shouldSucceedCleanly ran
                    ran.out `shouldSatisfy` any (Text.isInfixOf userPermission)
                    recordedOnPermission world $
                        flip
                            PermittedPlan
                            (PlanFile (absolutePath planFile) (sha256Of "the plan, edited since"))

        it "is recorded without its plan where the file cannot be read" $ \world -> do
            qid <- confirmingPlan world
            removeFile world planFile
            succeeds world (onPermission qid)
            recordedOnPermission world InstructedLine

        it "is recorded without a plan where its run registered none" $ \world -> do
            qid <- confirming world
            succeeds world (onPermission qid)
            recordedOnPermission world InstructedLine

        it
            "is logged by chief with the plan, printed the same by a rerun that logs nothing"
            $ \world -> do
                qid <- confirmingPlan world
                takenOverBy world "s2" Null (Text.takeWhile (/= ':') qid)
                modifyIORef' world $ \w -> w {sessions = [(SessionId "s2", Idle)]}
                let answering = "chief" : onPermission qid

                ran <- state world answering
                before' <- rowsOfBoth world
                again <- state world answering

                after' <- rowsOfBoth world
                shouldSucceedCleanly ran
                for_ ["address: uds:/s2", "text:", "plan: /other/plan.md"] $ \line ->
                    ran.out `shouldSatisfy` elem line
                givers <-
                    mapMaybe (\case ChiefEvent.Answered given -> Just given.by; _ -> Nothing)
                        <$> deeds world
                givers `shouldBe` [PlanPermission planRead]
                (again.code, filter ("plan: " `Text.isPrefixOf`) again.out, after' == before')
                    `shouldBe` (0, ["plan: /other/plan.md"], True)

        it
            "is offered by the watch where a permission covers it, the same after an edit of the plan"
            $ \world -> do
                qid <- confirmingPlan world

                first' <- state world ["chief", "watch"]
                putFile world planFile "the plan, edited since"
                second <- state world ["chief", "watch"]

                first'.out `shouldSatisfy` elem "  plan: /other/plan.md"
                take 1 first'.out
                    `shouldSatisfy` any
                        ( Text.isInfixOf
                            ( "if a permission covers it: chief answer '"
                                <> qid
                                <> " <option>' --quote '<line>', else show the user"
                            )
                        )
                second.out `shouldBe` first'.out

        for_ unpermitted $ \(name, why, given, claim) ->
            it ("is refused " <> name) $ \world -> do
                qid <- confirmingPlan world
                agreedOn world qid
                given world
                refusesAll world why ((qid <> " A") : claim)

        it "gives way to the user's own words" $ \world -> do
            qid <- confirmingPlan world
            succeeds world (onPermission qid)

            ran <- state world ["answer", qid <> " B", "--said", "B, not that plan"]

            shouldSucceedCleanly ran
            map fst <$> answersIn world otherNotes `shouldReturn` [Chose "A", Chose "B"]

    describe "on the autonomous mode's line" $ do
        for_ waiting $ \(name, whyOff, asked) -> do
            it ("answers " <> name) $ \world -> do
                qid <- asked world
                line <- switchedOn world

                ran <- state world ("answer" : byMode qid)

                shouldSucceedCleanly ran
                answers <- answersIn world otherNotes
                [(reply, instructedAt proof) | (reply, ByProof proof) <- answers]
                    `shouldBe` [(Chose "A", Just line)]

            it ("does not answer " <> name <> " once the mode is off") $ \world -> do
                qid <- asked world
                _ <- switchedOn world
                switchedOff world

                refusesAll world whyOff (byMode qid)

        it "hands a question in triage up before it answers it" $ \world -> do
            qid <- askedInTriage world
            inTriage <- loggedEventsIn world otherNotes
            _ <- switchedOn world

            succeeds world ("answer" : byMode qid)

            loggedEventsIn world otherNotes `gainedSince` inTriage
                `shouldReturn` ["forwarded", "answered"]

        it "answers no closed question" $ \world -> do
            qid <- launchedAsking world "Design"
            succeeds world ["answer", qid <> " B", "--said", "B"]
            _ <- switchedOn world
            refusesAll world "it waits for no answer: its run holds \"B\"" (byMode qid)

    describe "what ends chief's answers on the mode" $ do
        it "is off, after which chief's run goes on" $ \world -> do
            _ <- chiefOf world
            _ <- switchedOn world

            ran <- state world (switching "off" ["I'm back"])

            shouldSucceedCleanly ran
            ran.out
                `shouldBe` [ "autonomous mode is off: questions go to the user again, and the work goes on"
                           ]
            succeeds world ["chief", "check"]

        it "is a rule in place of the mode's line" $ \world -> do
            qid <- launchedAsking world "Security"
            _ <- toldToStopActingAlone world

            refusesKind world "Security" (byMode qid)

        it "is a rule that a refused on names, with the command that ends it" $ \world -> do
            _ <- chiefOf world
            rule <- toldToStopActingAlone world

            refused <- refusal world "" (switching "on" ["--replaces", "99", "go on"])
            snd refused
                `shouldSatisfy` elem
                    ( "chief autonomous on --replaces "
                        <> tshow rule
                        <> " 'go on'  # ends the rule \"stop acting alone\""
                    )

        it "is no longer that rule once the mode replaces it" $ \world -> do
            qid <- launchedAsking world "Security"
            rule <- toldToStopActingAlone world

            ran <- state world (switching "on" ["--replaces", tshow rule, modeWords])

            shouldSucceedCleanly ran
            ran.out `shouldSatisfy` (not . any (Text.isInfixOf "stop acting alone"))
            succeeds world ("answer" : byMode qid)

        it "is the stop of chief's run" $ \world -> do
            qid <- launchedAsking world "Design"
            _ <- switchedOn world
            succeeds world ["stop", "blocked", "enough"]

            refusesAll world "it stopped: blocked enough" (byMode qid)

    it "logs nothing for the mode's switch run twice" $ \world -> do
        _ <- chiefOf world
        _ <- switchedOn world
        before' <- rowsOfBoth world

        again <- state world (switching "on" [modeWords])

        after' <- rowsOfBoth world
        (again.code, after' == before') `shouldBe` (0, True)

    it "refuses a question its run raised to security" $ \world -> do
        _ <- launchedAsking world "Design"
        qid <- inChild world $ do
            fact <- askedQId world ["--kind", "Fact", "which", "store?"]
            fact <$ called world ["forward", fact, "--raise", "security"]
        _ <- byOthersAgent world ["forward", qid]
        agreedOn world qid
        refusesKind world "Security" (byUsersWords qid)

    it "refuses a question a run below raised to security and then closed" $ \world -> do
        QId root _ <- asQId <$> launchedAsking world "Design"
        qid <- inChild world (askedQId world ["--kind", "Pick", "which", "store?"])
        editLogIn world otherNotes (heardAsPick (asQId qid))
        _ <- byOthersAgent world ["forward", qid]
        _ <-
            asChildAgent world $
                called world ["forward", qid, "--raise", "security"]
        editLogIn
            world
            midNotes
            (appendEvent (answeredHere (asQId qid) (Chose "B") (ParentRun root)))
        agreedOn world qid
        refusesKind world "Security" (byUsersWords qid)

    it "refuses a user's kind without reading the file, as while origin is down" $ \world -> do
        qid <- launchedAsking world "Security"
        agreedOn world qid
        modifyIORef' world (\w -> w {originBranches = []})
        refusesKind world "Security" (byFile qid)

    it "refuses a file for a run that names no repo" $ \world -> do
        mainHolds world rulesOnMain
        qid <- askingFromOther world "Design"
        launched world
        withOrigin world widgetUrl
        agreedOn world qid
        refusesAll world "its run names no repo, so no file can prove it" (byFile qid)

    it "refuses a Fact, which only a child run holds" $ \world -> do
        _ <- launchedAsking world "Design"
        qid <- inChild world (askedQId world ["--kind", "Fact", "which", "store?"])
        agreedOn world qid
        refusesAll world "it was not handed up to the user" (byUsersWords qid)

    it "refuses a question of a run chief did not start" $ \world -> do
        qid <- askingUnlaunched world "Design"
        agreedOn world qid
        refusesAll
            world
            "its run was not started by an agent chief launched"
            (byUsersWords qid)

    for_ opinions $ \(name, why, opine) ->
        it ("refuses " <> name) $ \world -> do
            qid <- launchedAsking world "Design"
            opine world qid
            refusesAll world why (byUsersWords qid)

    it
        "refuses while an opinion's closing message disagrees, though a later one agrees"
        $ \world -> do
            qid <- launchedAsking world "Design"
            closedSaying world "o0" qid ("UNSURE " <> qid <> "\n")
            agreedOn world qid
            refusesAll world disagrees (byUsersWords qid)

    it "goes by the hand-back that replaced an opinion's closing message" $ \world -> do
        qid <- launchedAsking world "Design"
        closedSaying world "o1" qid "Let me hand back.\n"
        hookSucceeds
            world
            "handback"
            (handedBackBy "second-opinion" "o1" ("READY " <> qid <> " A\n"))

        ran <- state world (onUsersWords qid)

        shouldSucceedCleanly ran

    it
        "takes the user's own answer though chief piped in an opinion that asks the question"
        $ \world -> do
            qid <- launchedAsking world "Design"
            _ <-
                succeeded
                    =<< stateIn
                        world
                        (encodeUtf8 ("NEEDS_DECISION Design " <> qid <> ": which store?\n"))
                        ["handback", "second-opinion"]

            ran <- state world ["answer", qid <> " B", "--said", "B"]

            shouldSucceedCleanly ran
            map fst <$> answersIn world otherNotes `shouldReturn` [Chose "B"]

    for_ quotes $ \(name, why, given, claim) ->
        it ("refuses " <> name) $ \world -> do
            qid <- launchedAsking world "Design"
            agreedOn world qid
            given world
            refusesAll world why ((qid <> " A") : claim)

    for_ closed $ \(name, why, given) ->
        it ("refuses a question " <> name) $ \world -> do
            qid <- launchedAsking world "Design"
            agreedOn world qid
            given world qid
            refusesAll world why (byUsersWords qid)

    for_
        [
            ( "origin does not answer"
            , \w -> w {originBranches = []}
            )
        ,
            ( "main's tip does not fetch"
            , \w -> w {originTips = [(Branch "main", headOf 7)]}
            )
        ]
        $ \(name, down) ->
            it ("is an outage when " <> name <> ", and logs nothing") $ \world -> do
                qid <- launchedAsking world "Design"
                agreedOn world qid
                modifyIORef' world down
                before' <- rowsOfBoth world

                ran <- state world (onFile qid)

                after' <- rowsOfBoth world
                (ran.code, ran.out, after' == before') `shouldBe` (1, [], True)
                ran.err `shouldSatisfy` any (Text.isInfixOf "origin's main could not be read")
  where
    -- Each question of the run chief launched, or of its child, that waits for an
    -- answer, and why chief gives it none once the mode is off.
    waiting =
        [
            ( "the confirm of a 10x's plan"
            , "holds it as Confirm, a kind only the user answers"
            , (`confirmingPlanOf` "10x")
            )
        , ("a Design question", noOpinion, (`launchedAsking` "Design"))
        ,
            ( "a parked question"
            , "it is parked: no answer yet, on purpose"
            , \world -> do
                qid <- launchedAsking world "Design"
                qid <$ byOthersAgent world ["answer", qid, "--park", "after the release"]
            )
        ,
            ( "a question its agent has not handed up yet"
            , "its agent has yet to rule on it or forward it to the user"
            , askedInTriage
            )
        , ("a child's question", noOpinion, askedByChild)
        ]

    opinions =
        [ ("with no opinion", noOpinion, \_ _ -> pure ())
        ,
            ( "an opinion that names another question's text"
            , noOpinion
            , \world qid ->
                opinedOn
                    world
                    ("Question " <> qid <> ": which cache?\n")
                    ("READY " <> qid <> " A\n")
            )
        ,
            ( "an UNSURE opinion"
            , disagrees
            , \world qid -> opined world qid ("UNSURE " <> qid <> "\n")
            )
        ,
            ( "an opinion for another option"
            , disagrees
            , \world qid -> opined world qid ("READY " <> qid <> " B\n")
            )
        ,
            ( "an opinion whose line 1 is malformed"
            , disagrees
            , \world qid -> opined world qid ("I would pick A.\nREADY " <> qid <> " A\n")
            )
        ]
    noOpinion = "no second-opinion agent has handed back on it"
    disagrees = "a second opinion does not agree, its line 1: "

    unpermitted =
        [
            ( "on a rule, though it is the user's"
            , "holds it as Confirm, a kind only the user answers"
            , \_ -> pure ()
            , ["--quote", "sqlite"]
            )
        ,
            ( "on a file, as while origin is down"
            , "holds it as Confirm, a kind only the user answers"
            , \world -> modifyIORef' world (\w -> w {originBranches = []})
            , ["--quote", "use sqlite", "--file", "docs/rules.md"]
            )
        ]

    quotes =
        [
            ( "a quote the user never said"
            , "among the user's own words in chief's run"
            , \_ -> pure ()
            , ["--quote", "postgres"]
            )
        ,
            ( "a quote only in the launched run's goal"
            , "among the user's own words in chief's run"
            , \world -> do
                atWorktree world "/other"
                succeeds world ["record", "instructed", "goal", "ship the parser"]
                atWorktree world "/work"
            , ["--quote", "ship the parser"]
            )
        ,
            ( "a quote only in the opinion's brief"
            , "among the user's own words in chief's run"
            , \_ -> pure ()
            , ["--quote", "Judge it alone"]
            )
        ,
            ( "a quote not in its file"
            , "in docs/rules.md on origin's main"
            , \_ -> pure ()
            , ["--quote", "postgres", "--file", "docs/rules.md"]
            )
        ,
            ( "a quote only in a local commit"
            , "in docs/rules.md on origin's main"
            , \_ -> pure ()
            , ["--quote", "local only", "--file", "docs/rules.md"]
            )
        ,
            ( "a quote of a file main lacks"
            , "in docs/none.md on origin's main"
            , \_ -> pure ()
            , ["--quote", "use sqlite", "--file", "docs/none.md"]
            )
        ,
            ( "a file in another repo's worktree"
            , "is not its run's repo, acme/widget"
            , (`withOrigin` "https://github.com/acme/gadget")
            , ["--quote", "use sqlite", "--file", "docs/rules.md"]
            )
        ,
            ( "a file when the run's worktree is gone"
            , "its run's worktree is gone: /other"
            , (`removeWorktree` "/other")
            , ["--quote", "use sqlite", "--file", "docs/rules.md"]
            )
        ]

    closed =
        [
            ( "its agent parked"
            , "it is parked: no answer yet, on purpose"
            , \world qid -> void (byOthersAgent world ["answer", qid, "--park", "after the release"])
            )
        ,
            ( "the user answered"
            , "it waits for no answer: its run holds \"B\""
            , \world qid -> succeeds world ["answer", qid <> " B", "--said", "B"]
            )
        ]

userRule :: Text
userRule = "sqlite for every store, always"

onUsersWords, onFile :: Text -> [Text]
onUsersWords qid = "answer" : byUsersWords qid
onFile qid = "answer" : byFile qid

-- | The words after @answer@ in 'onUsersWords' and 'onFile', as 'refusesAll' takes them.
byUsersWords, byFile :: Text -> [Text]
byUsersWords qid = [qid <> " A", "--quote", "sqlite"]
byFile qid = [qid <> " A", "--quote", "use sqlite", "--file", "docs/rules.md"]

{- | Chief leads @/work@ and logged the user's rule. The agent it launched, of
session @s2@, asks the user a question of this kind from @/other@. Its qid.
-}
launchedAsking :: IORef World -> Text -> IO Text
launchedAsking world kind = do
    qid <- askingUnlaunched world kind
    qid <$ launched world

-- | 'launchedAsking', but chief logged no launch of the session.
askingUnlaunched :: IORef World -> Text -> IO Text
askingUnlaunched world kind = do
    withOrigin world widgetUrl
    mainHolds world rulesOnMain
    askingFromOther world kind

-- | 'askingUnlaunched', in a repo of the origin the world has by now, if any.
askingFromOther :: IORef World -> Text -> IO Text
askingFromOther world = askingAfter world "engineer" (pure ())

-- | 'askingFromOther', in a run of this flow, once it did this.
askingAfter :: IORef World -> Text -> IO () -> Text -> IO Text
askingAfter world flow prepared kind = do
    chiefSaysRule world
    exported world "STATE_SESSION" "s2"
    qid <- inRunWith world ["--flow", flow] "/other" otherNotes . const $ do
        prepared
        askedQId world ["--kind", kind, "--to", "user", "which", "store?"]
    qid <$ sessionExported world

{- | 'launchedAsking', the question the confirm of a plan its run registered.
Chief logged the user's permission.
-}
confirmingPlan :: IORef World -> IO Text
confirmingPlan world = confirmingPlanOf world "engineer"

-- | 'confirmingPlan', in a run of this flow.
confirmingPlanOf :: IORef World -> Text -> IO Text
confirmingPlanOf world flow = confirmingAfter world flow $ do
    putFile world planFile "the plan"
    succeeds world ["override", "plan", "the", "test", "starts", "here"]
    succeeds world ["record", "plan.done", Text.pack planFile]

-- | 'confirmingPlan', but its run registered no plan.
confirming :: IORef World -> IO Text
confirming world = confirmingAfter world "engineer" (pure ())

-- | The launched run of this flow does this, then asks at its confirm.
confirmingAfter :: IORef World -> Text -> IO () -> IO Text
confirmingAfter world flow planned = do
    withOrigin world widgetUrl
    mainHolds world rulesOnMain
    qid <- askingAfter world flow (planned >> atConfirm) "Confirm"
    succeeds world ["record", "instructed", "permission", userPermission]
    qid <$ launched world
  where
    atConfirm =
        succeeds world ["override", "confirm", "the", "test", "asks", "here"]

planFile :: FilePath
planFile = "/other/plan.md"

userPermission :: Text
userPermission = "You may confirm small plans yourself."

onPermission :: Text -> [Text]
onPermission qid = ["answer", qid <> " A", "--quote", "small plans"]

switching :: Text -> [Text] -> [Text]
switching turn = (["chief", "autonomous", turn] <>)

switchedOff :: IORef World -> IO ()
switchedOff world = succeeds world (switching "off" ["I'm back"])

byMode :: Text -> [Text]
byMode qid = [qid <> " A", "--quote", "autonomous mode"]

-- | The user's rule "stop acting alone" replaced the mode's line: the rule's seq.
toldToStopActingAlone :: IORef World -> IO Natural
toldToStopActingAlone world = do
    mode <- switchedOn world
    succeeds
        world
        ["record", "instructed", "rule", "stop acting alone", "--replaces", tshow mode]
    lastSeq world isInstructed

-- | The line of chief's run the proof stands on.
instructedAt :: Proof -> Maybe Natural
instructedAt proof = case proof.foundIn of
    InstructedLine at -> Just at
    PermittedPlan at _ -> Just at
    RepoFile {} -> Nothing

-- | The launched run holds one answer: chief's, on the user's permission alone, from this source at its seq.
recordedOnPermission :: IORef World -> (Natural -> ProofSource) -> IO ()
recordedOnPermission world source = do
    at <- lastSeq world isInstructed
    proof <- proofWith world (source at) "small plans" Nothing
    answersIn world otherNotes `shouldReturn` [(Chose "A", ByProof proof)]

-- | The plan as 'confirmingPlan' registers it.
planRead :: PlanFile
planRead = PlanFile (absolutePath planFile) (sha256Of "the plan")

widgetUrl, rulesOnMain :: Text
widgetUrl = "https://github.com/acme/widget"
rulesOnMain = "# Rules\nWe use sqlite, always.\n"

chiefSaysRule :: IORef World -> IO ()
chiefSaysRule world = do
    _ <- chiefOf world
    succeeds world ["record", "instructed", "rule", userRule]

launched :: IORef World -> IO ()
launched world =
    succeeds world (replacing "--session" "s2" (launchOf "the parser"))

-- | Origin's main holds this rules file. The repo's own HEAD, ahead of it, holds another.
mainHolds :: IORef World -> Text -> IO ()
mainHolds world text = modifyIORef' world $ \w ->
    w
        { originTips = [(Branch "main", headOf 5)]
        , committed =
            [ ((headOf 5, "docs/rules.md"), text)
            , ((headOf 0, "docs/rules.md"), "local only\n")
            ]
        }

-- | A Design question a child of the launched run asked, which that run forwarded to the user.
askedByChild :: IORef World -> IO Text
askedByChild world = do
    _ <- launchedAsking world "Design"
    qid <- inChild world (askedQId world ["--kind", "Design", "which", "store?"])
    qid <$ byOthersAgent world ["forward", qid]

-- | A Pick the launched run asked itself, which it has not handed up: its log ends with the ask.
askedInTriage :: IORef World -> IO Text
askedInTriage world = do
    _ <- launchedAsking world "Design"
    qid <-
        byOthersSession world "/other" $
            askedQId world ["--kind", "Pick", "which", "cache?"]
    last <$> loggedEventsIn world otherNotes `shouldReturn` "asked"
    pure qid

-- | The launched run heard its child's question as a Pick, as a hand-back typed so logs it.
heardAsPick :: QId -> [EventRow] -> [EventRow]
heardAsPick qid@(QId child _) =
    appendEvent
        ( OfQuestion
            (Asked (Asking question (StateName "context") (ChildRun child)) mempty)
        )
  where
    question = Question qid Pick (oneLine "which store?")

asQId :: Text -> QId
asQId = fromJust . parseQId

-- | These calls in a run the launched run starts as its child; later calls are chief's again.
inChild :: IORef World -> IO a -> IO a
inChild world calls = do
    root <-
        maybe (fail "no launched run") (pure . (.runId) . NonEmpty.head) . nonEmpty
            =<< logRowsIn world otherNotes
    addWorktree world midWorktree
    asChildAgent world $
        startedIn world ["--notes", Text.pack midNotes, "--parent", root] >> calls

-- | These calls in the child run 'inChild' started, by the launched run's session.
asChildAgent :: IORef World -> IO a -> IO a
asChildAgent world = byOthersSession world midWorktree

-- | A second opinion on the question agrees with the pick these tests give, A.
agreedOn :: IORef World -> Text -> IO ()
agreedOn world qid = opined world qid ("READY " <> qid <> " A\n")

-- | A second opinion chief asked on the question, as asked, hands back this.
opined :: IORef World -> Text -> Text -> IO ()
opined world qid = opinedOn world (opinionPrompt qid)

-- | This second-opinion agent, asked on the question, stops with this closing message and no hand-back.
closedSaying :: IORef World -> Text -> Text -> Text -> IO ()
closedSaying world agent qid message = do
    spawnedAndBound world "second-opinion" agent (opinionPrompt qid)
    hookSucceeds world "stop" (agentStopSaying "second-opinion" agent message)

opinionPrompt :: Text -> Text
opinionPrompt qid = "Question " <> qid <> ": which store?\nJudge it alone.\n"

-- | A second opinion spawned with this prompt hands back this.
opinedOn :: IORef World -> Text -> Text -> IO ()
opinedOn world = reportedBy world "second-opinion" "o1"

-- | The proof of this quote from this source, by the opinion chief's run logged last.
proofOf :: IORef World -> ProofSource -> Text -> IO Proof
proofOf world foundIn quote = do
    opinion <- lastSeq world isEnd
    proofWith world foundIn quote (Just opinion)
  where
    isEnd = \case
        OfEngine SpanEnded {} -> True
        _ -> False

proofWith :: IORef World -> ProofSource -> Text -> Maybe Natural -> IO Proof
proofWith world foundIn quote opinion = do
    chief <- fromJust . parseRunId <$> runOf world
    pure (Proof chief foundIn (Quote (fromJust (parseNonBlank quote))) opinion)

isInstructed :: Event -> Bool
isInstructed = \case
    OfNote Instructed {} -> True
    _ -> False

-- | The seq of the last line of chief's run that holds such an event.
lastSeq :: IORef World -> (Event -> Bool) -> IO Natural
lastSeq world holds =
    logged world >>= \run -> case [line.seq | line <- run, holds line.event] of
        [] -> fail "no such line in chief's run"
        seqs -> pure (last seqs)

-- | The answers the run of these notes logged, and who decided each.
answersIn :: IORef World -> FilePath -> IO [(Reply, Decider)]
answersIn world dir = do
    run <- loggedIn world dir
    pure
        [ (reply, decider)
        | Envelope {event = OfQuestion (Answered _ reply _ decider)} <- run
        ]

-- | The answer is refused because the run holds its question as this kind ('refusesAll').
refusesKind :: IORef World -> Text -> [Text] -> IO ()
refusesKind world kind =
    refusesAll world ("holds it as " <> kind <> ", a kind only the user answers")
