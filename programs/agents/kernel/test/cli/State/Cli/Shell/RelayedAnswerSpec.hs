-- | @state answer@ by chief over the doubles: the user's words, in the runs that asked.
module State.Cli.Shell.RelayedAnswerSpec (spec) where

import Control.Monad ((<=<))
import Data.Aeson (Value (Null))
import Data.Entity.Event (EventRow (..))
import Data.Foldable (for_)
import Data.IORef (IORef)
import Data.List.NonEmpty (nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import State.Cli.Shell.World
import State.Protocol.RelayedAnswer (Decided (..), newestDecided)
import State.Run.Ask (Above (..), Reply (..), parseQId)
import State.Run.Event (
    Decider (..),
    Envelope (..),
    Event (Answered),
    ProofSource (InstructedLine),
    Start (..),
    parseRunId,
    parseVerbatim,
    runFlowName,
 )
import State.Run.EventGen (provenBy)
import State.Run.Fold (replay, runStart)
import State.Run.RunGen (flowGraph)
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
            chiefsOwn world otherNotes TheUser other
            before' <- loggedEventsIn world otherNotes

            answered <-
                state world ["answer", codeOf other <> " " <> reply, "--said", reply]

            after' <- loggedEventsIn world otherNotes
            (answered.code, drop (length before') after')
                `shouldBe` (0, ["voided", "answered"])
            answered.out
                `shouldSatisfy` any (Text.isInfixOf ", replacing chief's own answer")

    it "logs the user's later words beside the user's answer, which stands" $ \world -> do
        (_, other) <- asked world
        _ <- state world ["answer", other <> " A", "--said", "A"]

        later' <- state world ["answer", codeOf other <> " B", "--said", "B"]

        events <- loggedEventsIn world otherNotes
        (later'.code, last events) `shouldBe` (0, "instructed")
        later'.out
            `shouldSatisfy` any (Text.isInfixOf "beside the answer \"A\", which stands")

    it "answers a question reopened by hand, and its older words are a rule no more" $ \world -> do
        (_, other) <- asked world
        reopenedAfter world other (pure ())

        ran <- state world ["answer", other <> " C", "--said", "C"]

        resumed <- byOthersAgent world ["resume"]
        (ran.code, map (Text.isPrefixOf "answered: ") ran.out) `shouldBe` (0, [True])
        ran.out
            `shouldSatisfy` (not . any (Text.isInfixOf "replacing chief's own answer"))
        resumed `shouldSatisfy` (not . any (Text.isInfixOf "older words"))

    it "answers a question reopened by hand when a ruling rests on the older words" $ \world -> do
        (_, other) <- asked world
        reopenedAfter world other (restingOnLast world "/other" otherNotes)
        before' <- loggedEventsIn world otherNotes

        ran <- state world ["answer", other <> " C", "--said", "newer words"]

        after' <- loggedEventsIn world otherNotes
        shown <- byOthersAgent world ["show"]
        (ran.code, drop (length before') after')
            `shouldBe` (0, ["instructed", "answered"])
        length (filter (Text.isInfixOf "newer words") shown) `shouldBe` 1
        shown `shouldSatisfy` (not . any (Text.isInfixOf "older words"))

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
        stoppedAt world "/other"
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
        "names the revive for a later answer to a run chief closed, which then takes it"
        $ \world -> do
            (_, other) <- asked world
            _ <- state world ["answer", other <> " A", "--said", "A"]
            closedByChiefIn world otherNotes
            let revive = ["chief", "start", "revive", Text.takeWhile (/= ':') other]
                answer = state world ["answer", other <> " B", "--said", "B"]

            ran <- answer

            (ran.code, filter (Text.isPrefixOf "fix: ") ran.err)
                `shouldBe` ( 2
                           ,
                               [ "fix: "
                                    <> Text.unwords revive
                                    <> "  # it opens the run again; then run the same state answer again"
                               ]
                           )
            _ <- succeeded =<< state world revive
            again <- answer
            (again.code, map (Text.isPrefixOf "told the agent: ") again.out)
                `shouldBe` (0, [True])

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
            chiefsOwn world otherNotes TheUser other
            restingOnLast world "/other" otherNotes
            atWorktree world "/work"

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
        [
            ( "no words of the user's"
            , "an answer by code is relayed by chief, and carries the user's own words"
            , \_ other -> [codeOf other <> " A"]
            )
        ,
            ( "--park"
            , "only the run that asked parks its question"
            , \_ other -> [codeOf other, "--park", "later", "--said", "later"]
            )
        ,
            ( "--by"
            , "an answer through chief is the user's"
            , \_ other -> [codeOf other <> " A", "--by", "user", "--said", "A"]
            )
        ,
            ( "no question first"
            , "it starts with no question's code"
            , \_ _ -> ["A", "--said", "A"]
            )
        ,
            ( "an unknown code beside a good one"
            , "question X999 - no question open or answered through chief has this code"
            , \_ other -> [codeOf other <> " A, X999 B", "--said", "A"]
            )
        ,
            ( "a question twice"
            , "it is answered twice here"
            , \_ other -> [codeOf other <> " A, " <> other <> " B", "--said", "A"]
            )
        ,
            ( "a code inside an answer"
            , "its answer names another question"
            , \fleet other -> [codeOf other <> " A and " <> codeOf fleet <> " 3", "--said", "A"]
            )
        ]
        $ \(name, why, argv) ->
            it ("refuses " <> name <> ", and writes in no run") $ \world -> do
                (fleet, other) <- asked world
                refusesAll world why (argv fleet other)

    it "refuses a session that is not chief, and writes in no run" $ \world -> do
        (_, other) <- asked world
        exported world "STATE_SESSION" "s9"
        refusesAll
            world
            "it started or took over no fleet run"
            [other <> " A", "--said", "A"]

    it "refuses when chief's fleet run does not read, and writes in no run" $ \world -> do
        (_, other) <- asked world
        editLog world appendUnread
        refusesAll
            world
            "has an event this state cannot read"
            [other <> " A", "--said", "A"]

    it "refuses a question still in triage" $ \world -> do
        _ <- chiefOf world
        qid <-
            askedQId world ["--kind", "Design", "--from", "implementer", "which", "store?"]
        refusesAll
            world
            "its agent has yet to rule on it or forward it to the user"
            [qid <> " A", "--said", "A"]

    it "refuses a question of a run its caller started, and leaves that run's log" $ \world -> do
        chiefElsewhere world
        _ <- startedIn world ["--child"]
        qid <- askedToUser world
        sessionExported world
        refusesAll
            world
            "the questions of its run go to whoever started it, not to the user"
            [qid <> " A", "--said", "A"]

    for_
        [ ("a code", "R2", "question R2 - no question")
        ,
            ( "a full qid"
            , "port:80"
            , "question port:80 - no run this kernel reads holds it"
            )
        ]
        $ \(name, word, reason) ->
            it ("offers --other when the words after a comma only look like " <> name) $ \world -> do
                (_, other) <- asked world
                let words' = "use S3, " <> word <> " is new"

                (why, fixes) <-
                    refusal world "" ["answer", codeOf other <> " " <> words', "--said", words']
                answered <-
                    state world ["answer", codeOf other, "--other", words', "--said", words']

                why `shouldSatisfy` Text.isInfixOf reason
                fixes
                    `shouldSatisfy` any
                        ( Text.isPrefixOf
                            ("state answer " <> codeOf other <> " --other \"<answer>\" --said ")
                        )
                answered.code `shouldBe` 0

    it "names the full qid when a ruling closed the code's question, and takes it" $ \world -> do
        _ <- asked world
        ruling <- askedQId world ["--kind", "Pick", "which", "lib?"]
        ruled <-
            state
                world
                ["rule", ruling, "--answer", "A", "--why", "it follows", "--cost", "none"]

        (_, fixes) <- refusal world "" ["answer", codeOf ruling <> " B", "--said", "B"]
        answered <- state world ["answer", ruling <> " B", "--said", "B"]

        (ruled.code, ruled.err, answered.code) `shouldBe` (0, [], 0)
        answered.out `shouldSatisfy` any (Text.isSuffixOf ", as the question is closed")
        fixes
            `shouldSatisfy` any (Text.isPrefixOf "state answer \"<qid> <answer>\" --said ")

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
            sessionExported world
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

    it "takes a code while another run does not read, even one that shares it" $ \world -> do
        (fleet, _) <- sharingCode world
        editLogIn world otherNotes appendUnread

        answered <- state world ["answer", codeOf fleet <> " A", "--said", "A"]

        own <- loggedEvents world
        (answered.code, answered.err, last own) `shouldBe` (0, [], "answered")

    it "refuses an unknown code with no word of a run that does not read" $ \world -> do
        _ <- asked world
        editLogIn world otherNotes appendUnread

        (why, _) <- refusal world "" ["answer", "X999 A", "--said", "A"]

        why
            `shouldSatisfy` Text.isSuffixOf
                "question X999 - no question open or answered through chief has this code"

    for_ [("fan-out", threeLevels), ("direct", directLevels)] $ \(name, levels) ->
        it ("replaces chief's own answer in every " <> name <> " child below") $ \world -> do
            qid <- chiefsAllTheWayDown levels world

            ran <- state world ["answer", qid <> " B", "--said", "B"]

            (ran.code, length ran.out, ran.err) `shouldBe` (0, 1, [])
            newestBelow world `shouldReturn` replicate 3 (usersOwn "B")
            below <- traverse (loggedEventsIn world) [midNotes, grandNotes]
            map (reverse . take 2 . reverse) below
                `shouldBe` replicate 2 ["voided", "answered"]

    it "gives the children the user's reply where the root could only log the words" $ \world -> do
        qid <- chiefsAllTheWayDown threeLevels world
        restingOnLast world "/work" notes

        ran <- state world ["answer", qid <> " B", "--said", "B"]

        logs <- traverse (loggedEventsIn world) [notes, midNotes, grandNotes]
        (ran.code, map last logs) `shouldBe` (0, ["instructed", "answered", "answered"])
        newestBelow world `shouldReturn` replicate 3 (usersOwn "B")

    it "writes below what an earlier relay left out, and nothing where it landed" $ \world -> do
        ((_, _, grand), qid) <- askedFromBelow directLevels world
        editLogIn world grandNotes appendUnread
        let answer = state world ["answer", qid <> " B", "--said", "B"]

        failed <- answer
        landed <- traverse (loggedEventsIn world) [notes, midNotes]
        editLogIn world grandNotes lessUnread
        again <- answer

        after' <- traverse (loggedEventsIn world) [notes, midNotes]
        (failed.code, failed.err, again.code, after') `shouldBe` (0, [], 0, landed)
        failed.out `shouldSatisfy` any (Text.isPrefixOf ("child " <> grand <> ": "))
        map (Text.isPrefixOf "recorded already: ") again.out `shouldBe` [True]
        newestBelow world `shouldReturn` replicate 3 (usersOwn "B")

    it "tells an outage below, and that the same command again mends it" $ \world -> do
        ((_, mid, _), qid) <- askedFromBelow threeLevels world
        storeDownFor world midNotes

        ran <- state world ["answer", qid <> " B", "--said", "B"]

        (ran.code, ran.err) `shouldBe` (0, [])
        drop 1 ran.out `shouldSatisfy` \case
            [why, fix] ->
                ("child " <> mid <> ": the answer is NOT recorded there: ")
                    `Text.isPrefixOf` why
                    && "run the same state answer again" `Text.isInfixOf` fix
            _ -> False
        newestBelow world `shouldReturn` [usersOwn "B", Nothing, Nothing]

    it "tells a refusal below with what the child holds, naming no fix" $ \world -> do
        ((_, _, grand), qid) <- askedFromBelow threeLevels world
        _ <- succeeded =<< state world ["answer", qid, "A"]
        stoppedAt world grandWorktree
        before' <- loggedEventsIn world grandNotes

        ran <- state world ["answer", qid <> " B", "--said", "B"]

        (ran.code, ran.err) `shouldBe` (0, [])
        loggedEventsIn world grandNotes `shouldReturn` before'
        map (Text.isPrefixOf ("child " <> grand <> ": ")) (drop 1 ran.out)
            `shouldBe` [True]
        drop 1 ran.out
            `shouldSatisfy` all (Text.isSuffixOf "its log holds the answer \"A\"")

    it "goes on below a child that refused it" $ \world -> do
        (_, qid) <- askedFromBelow threeLevels world
        _ <- succeeded =<< state world ["answer", qid, "A"]
        stoppedAt world midWorktree

        ran <- state world ["answer", qid <> " B", "--said", "B"]

        ran.code `shouldBe` 0
        newestBelow world
            `shouldReturn` [usersOwn "B", Just (Chose "A", InAgentSession), usersOwn "B"]

    it "writes the answer to the root's own question about a child in no child" $ \world -> do
        ((_, mid, _), _) <- askedFromBelow threeLevels world
        qid <- askedQId world ["--kind", "Design", "--from", mid, "which", "way?"]
        _ <- state world ["forward", qid]
        before' <- loggedEventsIn world midNotes

        ran <- state world ["answer", qid <> " B", "--said", "B"]

        (ran.code, length ran.out, ran.err) `shouldBe` (0, 1, [])
        loggedEventsIn world midNotes `shouldReturn` before'

    it "keeps who decided it when the root's own agent repeats it down" $ \world -> do
        (_, qid) <- askedFromBelow threeLevels world
        editLogIn world grandNotes appendUnread
        _ <- state world ["answer", qid <> " B", "--said", "B"]
        editLogIn world grandNotes lessUnread

        _ <- succeeded =<< state world ["answer", qid, "B"]

        newestBelow world `shouldReturn` replicate 3 (usersOwn "B")

-- | A question to the user in chief's fleet run, and one in a run another session leads.
asked :: IORef World -> IO (Text, Text)
asked world = do
    _ <- chiefOf world
    fleet <- askedToUser world
    other <- inOtherRun world $ do
        (run, qid) <- askedHere world
        qid <$ takenOverBy world "s2" Null run
    pure (fleet, other)

{- | The other run's question open again, its agent's answer voided, with words
of the user's relayed in between; this runs right after those words.
-}
reopenedAfter :: IORef World -> Text -> IO () -> IO ()
reopenedAfter world other afterWords = do
    _ <- byOthersAgent world ["answer", other, "A"]
    answeredAt <- last <$> logRowsIn world otherNotes
    _ <- state world ["answer", other <> " B", "--said", "older words"]
    afterWords
    _ <- byOthersAgent world ["void", Text.pack (show answeredAt.seq), "undone"]
    pure ()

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

-- | A ruling in this worktree's run of these notes based on its last line.
restingOnLast :: IORef World -> FilePath -> FilePath -> IO ()
restingOnLast world top dir = do
    atWorktree world top
    row <- last <$> logRowsIn world dir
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

{- | Chief elsewhere, and three runs in line, as this makes them: the lowest's
question went up to the user. The runs' ids, top first, and its qid.
-}
askedFromBelow ::
    (IORef World -> IO (Text, Text, Text)) ->
    IORef World ->
    IO ((Text, Text, Text), Text)
askedFromBelow levels world = do
    chiefElsewhere world
    runs <- levels world
    qid <- climbed world
    sessionExported world
    pure (runs, qid)

-- | 'askedFromBelow', chief's own answer A written into each run.
chiefsAllTheWayDown ::
    (IORef World -> IO (Text, Text, Text)) -> IORef World -> IO Text
chiefsAllTheWayDown levels world = do
    ((top, mid, _), qid) <- askedFromBelow levels world
    chiefsOwn world notes TheUser qid
    chiefsOwn world midNotes (ParentRun (fromJust (parseRunId top))) qid
    chiefsOwn world grandNotes (ParentRun (fromJust (parseRunId mid))) qid
    pure qid

-- | The newest reply the three runs hold to their one question, and who decided it, top first.
newestBelow :: IORef World -> IO [Maybe (Reply, Decider)]
newestBelow world = traverse newest [notes, midNotes, grandNotes]
  where
    newest dir = (newestIn <=< nonEmpty) <$> loggedIn world dir
    newestIn run = do
        start <- runStart (NonEmpty.head run).event
        state' <-
            either (const Nothing) Just (replay (flowGraph (runFlowName start.flow)) run)
        one <- listToMaybe (Map.elems (newestDecided state' run))
        pure (one.reply, one.decider)

usersOwn :: Text -> Maybe (Reply, Decider)
usersOwn reply = (Chose reply,) . UserSaid <$> parseVerbatim reply

stoppedAt :: IORef World -> FilePath -> IO ()
stoppedAt world top = do
    atWorktree world top
    stopped <- state world ["stop", "replan", "no", "way", "on"]
    stopped.code `shouldBe` 0
    atWorktree world "/work"

-- | The code of a question whose run knows no repo.
codeOf :: Text -> Text
codeOf = codeFor "X"

everyLog :: IORef World -> IO ([Text], [Text])
everyLog world = (,) <$> loggedEvents world <*> loggedEventsIn world otherNotes

{- | Chief's own answer A with its proof, from above the run of these notes. Logged
directly: the command needs a launch and an opinion, which these tests are not about.
-}
chiefsOwn :: IORef World -> FilePath -> Above -> Text -> IO ()
chiefsOwn world dir above qid =
    editLogIn world dir . appendEvent $
        Answered (fromJust (parseQId qid)) (Chose "A") above proof
  where
    proof = provenBy "sqlite, always" (InstructedLine 3)
