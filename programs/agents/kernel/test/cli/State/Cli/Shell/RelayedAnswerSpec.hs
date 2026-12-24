-- | @state answer@ by chief over the doubles: the user's words, in the runs that asked.
module State.Cli.Shell.RelayedAnswerSpec (spec) where

import Data.Aeson (Value (Null))
import Data.Entity.Event (EventRow (..))
import Data.Foldable (for_)
import Data.IORef (IORef)
import Data.Maybe (fromJust)
import Data.Text (Text)
import Data.Text qualified as Text
import State.Cli.Shell.World
import State.Review.Verification (Quote (..))
import State.Run.Ask (Above (TheUser), Reply (..), parseQId)
import State.Run.Event (
    Decider (..),
    Envelope (..),
    Event (Answered),
    Proof (..),
    ProofSource (InstructedLine),
    parseRunId,
    runIdText,
 )
import State.Step.Artifact (parseNonBlank)
import Test.Hspec (
    Spec,
    before,
    describe,
    it,
    shouldBe,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "chief's relayed answer over the doubles" $ before newWorld $ do
    it "answers two runs' questions by their codes, each in its own run" $ \world -> do
        (fleet, other) <- asked world

        answered <-
            state
                world
                ["answer", codeOf fleet <> " A, " <> codeOf other <> " 3", "--said", "A and 3"]

        own <- loggedEvents world
        others <- loggedEventsIn world otherNotes
        (answered.code, last own, last others) `shouldBe` (0, "answered", "answered")
        map (Text.isPrefixOf "answered: ") answered.out `shouldBe` [True, True]

    it "says a same answer again is recorded already, and logs nothing" $ \world -> do
        (_, other) <- asked world
        let answer = state world ["answer", other <> " 3", "--said", "3"]
        _ <- answer
        before' <- everyLog world

        again <- answer

        after' <- everyLog world
        (again.code, after') `shouldBe` (0, before')
        again.out `shouldSatisfy` all (Text.isPrefixOf "recorded already: ")

    for_ [("another option", "B"), ("the same option", "A")] $ \(name, reply) ->
        it ("replaces chief's own answer with the user's, " <> name) $ \world -> do
            (_, other) <- asked world
            chiefsOwn world other
            before' <- loggedEventsIn world otherNotes

            answered <-
                state world ["answer", codeOf other <> " " <> reply, "--said", reply]

            after' <- loggedEventsIn world otherNotes
            (answered.code, drop (length before') after')
                `shouldBe` (0, ["voided", "answered"])

    it "logs the user's later words beside the user's answer, which stands" $ \world -> do
        (_, other) <- asked world
        _ <- state world ["answer", other <> " A", "--said", "A"]

        later' <- state world ["answer", codeOf other <> " B", "--said", "B"]

        events <- loggedEventsIn world otherNotes
        (later'.code, last events) `shouldBe` (0, "instructed")
        later'.out
            `shouldSatisfy` any (Text.isInfixOf "beside the answer \"A\", which stands")

    it "takes --other as one answer, never split" $ \world -> do
        (fleet, other) <- asked world

        answered <-
            state
                world
                [ "answer"
                , other
                , "--other"
                , "both, " <> codeOf fleet <> " too"
                , "--said"
                , "both"
                ]

        own <- loggedEvents world
        others <- loggedEventsIn world otherNotes
        (answered.code, last others) `shouldBe` (0, "answered")
        own `shouldSatisfy` notElem "answered"

    it "records the other answers when one run is over, and says which is not" $ \world -> do
        (fleet, other) <- asked world
        _ <- state world ["answer", other <> " A", "--said", "A"]
        _ <- stoppedOther world
        before' <- loggedEventsIn world otherNotes

        ran <-
            state world ["answer", other <> " B, " <> fleet <> " C", "--said", "B, C"]

        own <- loggedEvents world
        after' <- loggedEventsIn world otherNotes
        (ran.code, last own, after') `shouldBe` (2, "answered", before')
        map (Text.isPrefixOf ("answered: " <> fleet)) ran.out `shouldBe` [True]
        ran.err `shouldSatisfy` any (Text.isInfixOf (other <> " is NOT recorded"))
        ran.err `shouldSatisfy` any (Text.isInfixOf "--reopen")

    it
        "exits 1 when the store fails at a middle answer, and lands the ones around it"
        $ \world -> do
            (fleet, other) <- asked world
            second <- askedQId world ["--kind", "Scope", "--to", "user", "which", "scope?"]
            storeDownFor world otherNotes
            before' <- loggedEventsIn world otherNotes

            ran <-
                state
                    world
                    [ "answer"
                    , fleet <> " A, " <> other <> " B, " <> second <> " C"
                    , "--said"
                    , "A, B, C"
                    ]

            own <- loggedEvents world
            after' <- loggedEventsIn world otherNotes
            (ran.code, reverse (take 2 (reverse own)), after')
                `shouldBe` (1, ["answered", "answered"], before')
            zipWith Text.isInfixOf [fleet, second] ran.out `shouldBe` [True, True]
            ran.err `shouldSatisfy` any (Text.isInfixOf (other <> " is NOT recorded"))

    it
        "logs the user's words beside chief's own answer when a ruling rests on it, and shows them"
        $ \world -> do
            (_, other) <- asked world
            chiefsOwn world other
            restingOnChiefs world

            ran <- state world ["answer", other <> " B", "--said", "take B"]

            events <- loggedEventsIn world otherNotes
            atWorktree world "/other"
            shown <- succeeded =<< state world ["show"]
            (ran.code, last events, filter (== "voided") events)
                `shouldBe` (0, "instructed", [])
            ran.out
                `shouldSatisfy` any (Text.isInfixOf "beside the answer \"A\", which stands")
            shown
                `shouldSatisfy` any (Text.isInfixOf "the user also said, through chief: \"B\" (\"take B\")")

    for_
        [ ("no words of the user's", \_ other -> [codeOf other <> " A"])
        , ("--park", \_ other -> [codeOf other, "--park", "later", "--said", "later"])
        , ("--by", \_ other -> [codeOf other <> " A", "--by", "user", "--said", "A"])
        , ("no question first", \_ _ -> ["A", "--said", "A"])
        ,
            ( "an unknown code beside a good one"
            , \_ other -> [codeOf other <> " A, X999 B", "--said", "A"]
            )
        ,
            ( "a question twice"
            , \_ other -> [codeOf other <> " A, " <> other <> " B", "--said", "A"]
            )
        ,
            ( "a code inside an answer"
            , \fleet other -> [codeOf other <> " A and " <> codeOf fleet <> " 3", "--said", "A"]
            )
        ]
        $ \(name, argv) ->
            it ("refuses " <> name <> ", and writes in no run") $ \world -> do
                (fleet, other) <- asked world
                refusesAll world (argv fleet other)

    it "refuses a session that is not chief, and writes in no run" $ \world -> do
        (_, other) <- asked world
        exported world "STATE_SESSION" "s9"
        refusesAll world [other <> " A", "--said", "A"]

    it "refuses when chief's fleet run does not read, and writes in no run" $ \world -> do
        (_, other) <- asked world
        editLog world appendUnread
        refusesAll world [other <> " A", "--said", "A"]

    it "refuses a question still in triage" $ \world -> do
        _ <- chiefOf world
        qid <-
            askedQId world ["--kind", "Design", "--from", "implementer", "which", "store?"]
        refusesAll world [qid <> " A", "--said", "A"]

    it "refuses a code two questions share, naming both, and takes the full qid" $ \world -> do
        (fleet, other) <- sharingCode world
        before' <- everyLog world

        (why, fixes) <- refusal world "" ["answer", codeOf fleet <> " A", "--said", "A"]
        after' <- everyLog world
        answered <- state world ["answer", other <> " A", "--said", "A"]

        [Text.isInfixOf qid why | qid <- [fleet, other]] `shouldBe` [True, True]
        [any (Text.isInfixOf qid) fixes | qid <- [fleet, other]] `shouldBe` [True, True]
        (after', answered.code) `shouldBe` (before', 0)

    it
        "refuses a child's question its parent has yet to rule on, and takes it once forwarded"
        $ \world -> do
            chiefElsewhere world
            parent <- tenXAtFanOut world
            _ <- childRun world parent "/child" "t1"
            qid <- askedQId world ["--kind", "Design", "which", "store?"]
            exported world "STATE_SESSION" "s1"
            before' <- rowsOfBoth world

            (why, _) <- refusal world "" ["answer", qid <> " A", "--said", "A"]
            after' <- rowsOfBoth world
            atWorktree world "/work"
            _ <- succeeded =<< state world ["forward", qid]
            answered <- state world ["answer", qid <> " A", "--said", "A"]

            own <- loggedEvents world
            why `shouldSatisfy` Text.isInfixOf "its agent has yet to rule on it"
            (after' == before', answered.code) `shouldBe` (True, 0)
            filter (== "answered") own `shouldBe` ["answered"]

    it "refuses a code while a run does not read, and takes the full qid" $ \world -> do
        (fleet, _) <- asked world
        editLogIn world otherNotes appendUnread

        (_, fixes) <- refusal world "" ["answer", codeOf fleet <> " A", "--said", "A"]
        answered <- state world ["answer", fleet <> " A", "--said", "A"]

        map (Text.isInfixOf fleet) fixes `shouldBe` [True]
        answered.code `shouldBe` 0

-- | A question to the user in chief's fleet run, and one in a run another session leads.
asked :: IORef World -> IO (Text, Text)
asked world = do
    _ <- chiefOf world
    fleet <- askedQId world question
    other <- inOtherRun world $ do
        qid <- askedQId world question
        started <- take 1 <$> loggedIn world otherNotes
        for_ started $ \line -> takenOverBy world "s2" Null (runIdText line.run)
        pure qid
    pure (fleet, other)
  where
    question = ["--kind", "Design", "--to", "user", "which", "store?"]

-- | A second question in chief's run and in the other: both have the same number.
sharingCode :: IORef World -> IO (Text, Text)
sharingCode world = do
    _ <- asked world
    fleet <- askedQId world question
    atWorktree world "/other"
    other <- askedQId world question
    atWorktree world "/work"
    codeOf fleet `shouldBe` codeOf other
    pure (fleet, other)
  where
    question = ["--kind", "Scope", "--to", "user", "which", "scope?"]

-- | Chief's fleet run in a worktree of its own, so another run can start at @/work@.
chiefElsewhere :: IORef World -> IO ()
chiefElsewhere world = do
    atWorktree world "/other"
    fleet <- startedIn world ["--flow", "fleet", "--notes", Text.pack otherNotes]
    takenOverBy world "s1" Null fleet
    atWorktree world "/work"

-- | A ruling in the other run based on its last line, chief's own answer.
restingOnChiefs :: IORef World -> IO ()
restingOnChiefs world = do
    atWorktree world "/other"
    row <- last <$> logRowsIn world otherNotes
    qid <-
        askedQId world ["--kind", "Fact", "--from", "implementer", "which", "driver?"]
    ruled <-
        state
            world
            [ "rule"
            , qid
            , "--answer"
            , "the store's own"
            , "--why"
            , "it follows"
            , "--cost"
            , "none"
            , "--basis"
            , row.runId <> ":" <> Text.pack (show row.seq)
            ]
    (ruled.code, ruled.err) `shouldBe` (0, [])
    atWorktree world "/work"

-- | The other run stopped from its own worktree.
stoppedOther :: IORef World -> IO ()
stoppedOther world = do
    atWorktree world "/other"
    stopped <- state world ["stop", "replan", "no", "way", "on"]
    stopped.code `shouldBe` 0
    atWorktree world "/work"

-- | The code of a question whose run knows no repo.
codeOf :: Text -> Text
codeOf qid = "X" <> Text.drop 1 (Text.dropWhile (/= ':') qid)

everyLog :: IORef World -> IO ([Text], [Text])
everyLog world = (,) <$> loggedEvents world <*> loggedEventsIn world otherNotes

refusesAll :: IORef World -> [Text] -> IO ()
refusesAll world argv = do
    before' <- rowsOfBoth world
    ran <- state world ("answer" : argv)
    after' <- rowsOfBoth world
    (ran.code, ran.out, after' == before') `shouldBe` (2, [], True)

rowsOfBoth :: IORef World -> IO ([EventRow], [EventRow])
rowsOfBoth world = (,) <$> logRows world <*> logRowsIn world otherNotes

-- | Chief's own answer A with its proof: no command writes one yet.
chiefsOwn :: IORef World -> Text -> IO ()
chiefsOwn world qid =
    editLogIn world otherNotes . appendEvent $
        Answered (fromJust (parseQId qid)) (Chose "A") TheUser (ByProof proof)
  where
    proof =
        Proof
            { chief = fromJust (parseRunId "0e0e0e0e")
            , foundIn = InstructedLine 3
            , quote = Quote (fromJust (parseNonBlank "sqlite, always"))
            , opinion = 4
            }
