-- | @state answer@ by chief over the doubles: the user's words, in the runs that asked.
module State.Cli.Shell.RelayedAnswerSpec (spec) where

import Data.Aeson (Value (Null))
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
import Test.Hspec (Spec, before, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "chief's relayed answer over the doubles" $ before newWorld $ do
    it "answers two runs' questions by their codes, each in its own run" $ \world -> do
        (fleet, other) <- asked world

        answered <-
            state world ["answer", codeOf fleet <> " A, " <> codeOf other <> " 3", "--said", "A and 3"]

        own <- loggedEvents world
        others <- loggedEventsIn world otherNotes
        (answered.code, last own, last others) `shouldBe` (0, "answered", "answered")
        map (Text.isPrefixOf "answered: ") (Text.lines answered.out) `shouldBe` [True, True]

    it "says a same answer again is recorded already, and logs nothing" $ \world -> do
        (_, other) <- asked world
        let answer = state world ["answer", other <> " 3", "--said", "3"]
        _ <- answer
        before' <- everyLog world

        again <- answer

        after' <- everyLog world
        (again.code, after') `shouldBe` (0, before')
        again.out `shouldSatisfy` Text.isPrefixOf "recorded already: "

    for_ [("another option", "B"), ("the same option", "A")] $ \(name, reply) ->
        it ("replaces chief's own answer with the user's, " <> name) $ \world -> do
            (_, other) <- asked world
            chiefsOwn world other
            before' <- loggedEventsIn world otherNotes

            answered <- state world ["answer", codeOf other <> " " <> reply, "--said", reply]

            after' <- loggedEventsIn world otherNotes
            (answered.code, drop (length before') after') `shouldBe` (0, ["voided", "answered"])

    it "logs the user's later words beside the user's answer, which stands" $ \world -> do
        (_, other) <- asked world
        _ <- state world ["answer", other <> " A", "--said", "A"]

        later' <- state world ["answer", codeOf other <> " B", "--said", "B"]

        events <- loggedEventsIn world otherNotes
        (later'.code, last events) `shouldBe` (0, "instructed")
        later'.out `shouldSatisfy` Text.isInfixOf "beside the answer \"A\", which stands"

    it "takes --other as one answer, never split" $ \world -> do
        (fleet, other) <- asked world

        answered <-
            state world ["answer", other, "--other", "both, " <> codeOf fleet <> " too", "--said", "both"]

        own <- loggedEvents world
        others <- loggedEventsIn world otherNotes
        (answered.code, last others) `shouldBe` (0, "answered")
        own `shouldSatisfy` notElem "answered"

    it "records the other answers when one run is over, and says which is not" $ \world -> do
        (fleet, other) <- asked world
        _ <- state world ["answer", other <> " A", "--said", "A"]
        _ <- stoppedOther world
        before' <- loggedEventsIn world otherNotes

        ran <- state world ["answer", other <> " B, " <> fleet <> " C", "--said", "B, C"]

        own <- loggedEvents world
        after' <- loggedEventsIn world otherNotes
        (ran.code, last own, after') `shouldBe` (2, "answered", before')
        ran.out `shouldSatisfy` Text.isPrefixOf "answered: "
        ran.err `shouldSatisfy` Text.isInfixOf (other <> " is NOT recorded")
        ran.err `shouldSatisfy` Text.isInfixOf "--reopen"

    for_
        [ ("no words of the user's", \_ other -> [codeOf other <> " A"])
        , ("--park", \_ other -> [codeOf other, "--park", "later", "--said", "later"])
        , ("--by", \_ other -> [codeOf other <> " A", "--by", "user", "--said", "A"])
        , ("no question first", \_ _ -> ["A", "--said", "A"])
        , ("an unknown code beside a good one", \_ other -> [codeOf other <> " A, X999 B", "--said", "A"])
        , ("a question twice", \_ other -> [codeOf other <> " A, " <> other <> " B", "--said", "A"])
        , ("a code inside an answer", \fleet other -> [codeOf other <> " A and " <> codeOf fleet <> " 3", "--said", "A"])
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
        qid <- askedQId world ["--kind", "Design", "--from", "implementer", "which", "store?"]
        refusesAll world [qid <> " A", "--said", "A"]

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
        run <- runIdText . (.run) . head <$> loggedIn world otherNotes
        takenOverBy world "s2" Null run
        pure qid
    pure (fleet, other)
  where
    question = ["--kind", "Design", "--to", "user", "which", "store?"]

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
    before' <- everyRow world
    ran <- state world ("answer" : argv)
    after' <- everyRow world
    (ran.code, ran.out, after' == before') `shouldBe` (2, "", True)
  where
    everyRow w = (,) <$> logRows w <*> logRowsIn w otherNotes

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
