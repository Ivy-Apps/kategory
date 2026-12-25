-- | @state answer --quote@ by chief over the doubles: its own answer, on proof.
module State.Cli.Shell.ProvenAnswerSpec (spec) where

import Control.Monad (void)
import Data.Aeson (Value (Null))
import Data.Entity.Event (EventRow (..))
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef')
import Data.List.NonEmpty (nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromJust, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Doubles.Log (Access (Writable), withAccess)
import Effects.Sessions (SessionState (Idle))
import Numeric.Natural (Natural)
import State.Artifact (sha256Of, sha256Text)
import State.Cli.Shell.ChiefWorld (deeds)
import State.Cli.Shell.World
import State.Review.Finding (lineFrom)
import State.Review.Fixtures (path)
import State.Review.Verification (Quote (..))
import State.Run.Ask (
    Above (ParentRun),
    Kind (Pick),
    QId (..),
    Question (..),
    Reply (Chose),
    parseQId,
 )
import State.Run.ChiefEvent (
    AnswerBy (PlanPermission),
    AnswerGiven (by),
    PlanFile (..),
 )
import State.Run.ChiefEvent qualified as ChiefEvent (Deed (Answered))
import State.Run.Event (
    Asker (ChildRun),
    Asking (..),
    Branch (..),
    Decider (..),
    Envelope (..),
    Event (Answered, Asked, Instructed, SpanEnded),
    Proof (..),
    ProofSource (..),
    SessionId (..),
    StateName (..),
    parseRunId,
 )
import State.Run.EventGen (absolutePath, answeredHere, oneLine)
import State.Step.Artifact (parseNonBlank, parseRepo)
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
            (ran.code, ran.err) `shouldBe` (0, [])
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
        (ran.code, ran.err) `shouldBe` (0, [])
        ran.out `shouldSatisfy` any (Text.isInfixOf "We use sqlite, always.")
        answersIn world otherNotes `shouldReturn` [(Chose "A", ByProof proof)]

    it
        "logs nothing for the same command again, though the proof is no longer there"
        $ \world -> do
            qid <- launchedAsking world "Design"
            agreedOn world qid
            _ <- succeeded =<< state world (onFile qid)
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
                refusesAll
                    world
                    ("holds it as " <> kind <> ", a kind only the user answers")
                    (byUsersWords qid)

    describe "a plan's confirm" $ do
        it
            "is recorded on the user's permission, with the plan file as chief read it"
            $ \world -> do
                qid <- confirmingPlan world
                agreedOn world qid

                ran <- state world (onPermission qid)

                source <-
                    flip PermittedPlan planRead
                        <$> lastSeq world isInstructed
                proof <- proofOf world source "small plans"
                (ran.code, ran.err) `shouldBe` (0, [])
                ran.out `shouldSatisfy` any (Text.isInfixOf userPermission)
                answersIn world otherNotes `shouldReturn` [(Chose "A", ByProof proof)]

        it "is refused once the plan changed after chief read it, naming how to go on" $ \world -> do
            qid <- confirmingPlan world
            agreedOn world qid
            putFile world planFile "the plan, edited since"

            refusesAll
                world
                ( Text.unlines
                    [ "fix: read the plan again: /other/plan.md"
                    , "fix: get a new second opinion on it"
                    , "fix: run the same command with --plan-sha256 "
                        <> sha256Text (sha256Of "the plan, edited since")
                    ]
                )
                (byPermission qid)

        it
            "is logged by chief with the plan, printed the same by a rerun that logs nothing"
            $ \world -> do
                qid <- confirmingPlan world
                agreedOn world qid
                takenOverBy world "s2" Null (Text.takeWhile (/= ':') qid)
                modifyIORef' world $ \w -> w {sessions = [(SessionId "s2", Idle)]}
                let answering = "chief" : onPermission qid

                ran <- state world answering
                before' <- rowsOfBoth world
                again <- state world answering

                after' <- rowsOfBoth world
                (ran.code, ran.err) `shouldBe` (0, [])
                for_ ["address: uds:/s2", "text:", "plan: /other/plan.md"] $ \line ->
                    ran.out `shouldSatisfy` elem line
                givers <-
                    mapMaybe (\case ChiefEvent.Answered given -> Just given.by; _ -> Nothing)
                        <$> deeds world
                givers `shouldBe` [PlanPermission planRead]
                (again.code, filter ("plan: " `Text.isPrefixOf`) again.out, after' == before')
                    `shouldBe` (0, ["plan: /other/plan.md"], True)

        it
            "is offered by the watch with the digest of the plan as it is then, on the same item"
            $ \world -> do
                qid <- confirmingPlan world

                first' <- state world ["chief", "watch"]
                putFile world planFile "the plan, edited since"
                second <- state world ["chief", "watch"]

                for_ [(first', "the plan"), (second, "the plan, edited since")] $
                    \(ran, text) -> do
                        let digest = sha256Text (sha256Of text)
                        ran.out `shouldSatisfy` elem "  plan: /other/plan.md"
                        ran.out `shouldSatisfy` elem ("  plan sha256: " <> digest)
                        take 1 ran.out
                            `shouldSatisfy` any
                                ( Text.isInfixOf
                                    ( "chief answer '"
                                        <> qid
                                        <> " <option>' --quote '<line>' --plan-sha256 "
                                        <> digest
                                    )
                                )
                let itemsIn ran = filter ("item " `Text.isPrefixOf`) ran.out
                itemsIn second `shouldBe` itemsIn first'

        for_ unpermitted $ \(name, why, given, claim) ->
            it ("is refused " <> name) $ \world -> do
                qid <- confirmingPlan world
                agreedOn world qid
                given world
                refusesAll world why ((qid <> " A") : claim)

        it "is refused where its run registered no plan" $ \world -> do
            qid <- confirming world
            agreedOn world qid
            refusesAll world "its run registered no plan" (byPermission qid)

        it "gives way to the user's own words" $ \world -> do
            qid <- confirmingPlan world
            agreedOn world qid
            _ <- succeeded =<< state world (onPermission qid)

            ran <- state world ["answer", qid <> " B", "--said", "B, not that plan"]

            (ran.code, ran.err) `shouldBe` (0, [])
            map fst <$> answersIn world otherNotes `shouldReturn` [Chose "A", Chose "B"]

    it "refuses a question its run raised to security" $ \world -> do
        _ <- launchedAsking world "Design"
        qid <- inChild world $ do
            fact <- askedQId world ["--kind", "Fact", "which", "store?"]
            fact <$ (succeeded =<< state world ["forward", fact, "--raise", "security"])
        _ <- byOthersAgent world ["forward", qid]
        agreedOn world qid
        refusesAll
            world
            "holds it as Security, a kind only the user answers"
            (byUsersWords qid)

    it "refuses a question a run below raised to security and then closed" $ \world -> do
        QId root _ <- asQId <$> launchedAsking world "Design"
        qid <- inChild world (askedQId world ["--kind", "Pick", "which", "store?"])
        editLogIn world otherNotes (heardAsPick (asQId qid))
        _ <- byOthersAgent world ["forward", qid]
        _ <-
            asChildAgent world $
                succeeded =<< state world ["forward", qid, "--raise", "security"]
        editLogIn
            world
            midNotes
            (appendEvent (answeredHere (asQId qid) (Chose "B") (ParentRun root)))
        agreedOn world qid
        refusesAll
            world
            "holds it as Security, a kind only the user answers"
            (byUsersWords qid)

    it "refuses a user's kind without reading the file, as while origin is down" $ \world -> do
        qid <- launchedAsking world "Security"
        agreedOn world qid
        modifyIORef' world (\w -> w {originBranches = []})
        refusesAll
            world
            "holds it as Security, a kind only the user answers"
            (byFile qid)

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
        _ <-
            succeeded
                =<< hook
                    world
                    "handback"
                    (handedBackBy "second-opinion" "o1" ("READY " <> qid <> " A\n"))

        ran <- state world (onUsersWords qid)

        (ran.code, ran.err) `shouldBe` (0, [])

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

            (ran.code, ran.err) `shouldBe` (0, [])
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
            , "no line of a permission of the user's in force holds the quote \"sqlite\""
            , \_ -> pure ()
            , ["--quote", "sqlite"]
            )
        ,
            ( "on a file, as while origin is down"
            , "a plan's confirm takes no --file"
            , \world -> modifyIORef' world (\w -> w {originBranches = []})
            , ["--quote", "use sqlite", "--file", "docs/rules.md"]
            )
        ,
            ( "while the plan file cannot be read"
            , "its plan file cannot be read: /other/plan.md"
            , (`removeFile` planFile)
            , ["--quote", "small plans"]
            )
        ,
            ( "with no digest of the plan chief read"
            , "it confirms a plan, and no --plan-sha256 says which text of it you read"
            , \_ -> pure ()
            , ["--quote", "small plans"]
            )
        ]

    quotes =
        [
            ( "a plan's digest, as it confirms none"
            , "it confirms no plan, so --plan-sha256 does not fit it"
            , \_ -> pure ()
            , ["--quote", "sqlite", "--plan-sha256", sha256Text (sha256Of "the plan")]
            )
        ,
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
                _ <-
                    succeeded =<< state world ["record", "instructed", "goal", "ship the parser"]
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
            , \world qid -> void (succeeded =<< state world ["answer", qid <> " B", "--said", "B"])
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
askingFromOther world = askingAfter world (pure ())

-- | 'askingFromOther', once the asking run did this.
askingAfter :: IORef World -> IO () -> Text -> IO Text
askingAfter world prepared kind = do
    chiefSaysRule world
    exported world "STATE_SESSION" "s2"
    qid <- inOtherRun world $ do
        prepared
        askedQId world ["--kind", kind, "--to", "user", "which", "store?"]
    qid <$ sessionExported world

{- | 'launchedAsking', the question the confirm of a plan its run registered.
Chief logged the user's permission.
-}
confirmingPlan :: IORef World -> IO Text
confirmingPlan world = confirmingAfter world $ do
    putFile world planFile "the plan"
    _ <-
        succeeded =<< state world ["override", "plan", "the", "test", "starts", "here"]
    void (succeeded =<< state world ["record", "plan.done", Text.pack planFile])

-- | 'confirmingPlan', but its run registered no plan.
confirming :: IORef World -> IO Text
confirming world = confirmingAfter world (pure ())

-- | The launched run does this, then asks at its confirm.
confirmingAfter :: IORef World -> IO () -> IO Text
confirmingAfter world planned = do
    withOrigin world widgetUrl
    mainHolds world rulesOnMain
    qid <- askingAfter world (planned >> atConfirm) "Confirm"
    _ <-
        succeeded =<< state world ["record", "instructed", "permission", userPermission]
    qid <$ launched world
  where
    atConfirm =
        void
            (succeeded =<< state world ["override", "confirm", "the", "test", "asks", "here"])

planFile :: FilePath
planFile = "/other/plan.md"

userPermission :: Text
userPermission = "You may confirm small plans yourself."

onPermission, byPermission :: Text -> [Text]
onPermission qid = "answer" : byPermission qid
byPermission qid =
    [ qid <> " A"
    , "--quote"
    , "small plans"
    , "--plan-sha256"
    , sha256Text planRead.sha256
    ]

-- | The plan as 'confirmingPlan' registers it.
planRead :: PlanFile
planRead = PlanFile (absolutePath planFile) (sha256Of "the plan")

widgetUrl, rulesOnMain :: Text
widgetUrl = "https://github.com/acme/widget"
rulesOnMain = "# Rules\nWe use sqlite, always.\n"

chiefSaysRule :: IORef World -> IO ()
chiefSaysRule world = do
    _ <- chiefOf world
    _ <- succeeded =<< state world ["record", "instructed", "rule", userRule]
    pure ()

launched :: IORef World -> IO ()
launched world =
    void
        (succeeded =<< state world (replacing "--session" "s2" (launchOf "the parser")))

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

-- | The launched run heard its child's question as a Pick, as a hand-back typed so logs it.
heardAsPick :: QId -> [EventRow] -> [EventRow]
heardAsPick qid@(QId child _) =
    appendEvent
        (Asked (Asking question (StateName "context") (ChildRun child)) mempty)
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
    _ <-
        succeeded =<< hook world "stop" (agentStopSaying "second-opinion" agent message)
    pure ()

opinionPrompt :: Text -> Text
opinionPrompt qid = "Question " <> qid <> ": which store?\nJudge it alone.\n"

-- | A second opinion spawned with this prompt hands back this.
opinedOn :: IORef World -> Text -> Text -> IO ()
opinedOn world = reportedBy world "second-opinion" "o1"

-- | The proof of this quote from this source, by the opinion chief's run logged last.
proofOf :: IORef World -> ProofSource -> Text -> IO Proof
proofOf world foundIn quote = do
    chief <- fromJust . parseRunId <$> runOf world
    opinion <- lastSeq world isEnd
    pure (Proof chief foundIn (Quote (fromJust (parseNonBlank quote))) opinion)
  where
    isEnd = \case
        SpanEnded {} -> True
        _ -> False

isInstructed :: Event -> Bool
isInstructed = \case
    Instructed {} -> True
    _ -> False

-- | The seq of the last line of chief's run that holds such an event.
lastSeq :: IORef World -> (Event -> Bool) -> IO Natural
lastSeq world holds =
    logged world >>= \run -> case [line.seq | line <- run, holds line.event] of
        [] -> fail "no such line in chief's run"
        seqs -> pure (last seqs)

-- | The answers the run of these notes logged, and who decided each.
answersIn :: IORef World -> FilePath -> IO [(Reply, Decider)]
answersIn world dir =
    ( \run -> [(reply, decider) | Envelope {event = Answered _ reply _ decider} <- run]
    )
        <$> loggedIn world dir
