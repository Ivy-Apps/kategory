-- | Chief's acts on what a watch printed: each consumes its own item, and nothing when it is refused.
module State.Cli.Shell.ActSpec (spec) where

import Control.Monad ((<=<))
import Data.Aeson (Value (Null))
import Data.Foldable (for_, toList)
import Data.IORef (IORef, modifyIORef')
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (mapMaybe)
import Data.Text qualified as Text
import Data.Time (addUTCTime)
import Data.Traversable (for)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpose, passthrough)
import Effectful.Exception (throwIO)
import Effects.Log (Log (Locked))
import Effects.Sessions (SessionState (CannotTell, Dead, Idle))
import State.Cli.Shell qualified as Shell
import State.Cli.Shell.ChiefWorld
import State.Cli.Shell.World
import State.Protocol.LineageGen (live)
import State.Protocol.LiveSessions (Activity (Resting))
import State.Protocol.Pull (Outcome (Failed), Stage (InDraft))
import State.Protocol.PullGen (approvedSha, blocked, check)
import State.Run.Ask (Reply (Chose))
import State.Run.ChiefEvent (
    ActCase (..),
    AnswerBy (UsersWords),
    AnswerGiven (..),
    ChiefEvent (ItemsShown),
    Deed (Answered, Archived, Revived),
    ItemKey (..),
    Shown (..),
 )
import State.Run.ChiefEvent qualified as ChiefEvent (Deed (Merged))
import State.Run.Event (
    Envelope (..),
    Event (Chief),
    SessionId (..),
    Url (..),
    runIdText,
 )
import State.Run.Event qualified as Event (Event (Answered))
import State.Run.EventGen (oneLine, runId)
import State.Run.Id (Digest (..), EventRef (..))
import State.Run.RunGen (breakdownArgs, plainTask)
import Test.Hspec (
    Spec,
    before,
    describe,
    it,
    shouldBe,
    shouldContain,
    shouldNotSatisfy,
    shouldSatisfy,
 )

spec :: Spec
spec = before newWorld . describe "chief's acts" $ do
    it "wakes chief no more for an item that was seen" $ \world -> do
        handle <- printed world

        seen <- state world ["chief", "seen", handle]
        -- Past the two reads a minute apart that an item of GitHub's needs to show.
        again <- ranFor 300 world (Shell.main ["chief", "watch"])

        (seen.code, seen.out) `shouldBe` (0, ["seen " <> handle])
        again.out `shouldBe` []

    it "takes an item by the start of its handle" $ \world -> do
        handle <- printed world

        taken <- state world ["chief", "take", Text.take 6 handle]

        taken.out `shouldBe` ["taken " <> handle]
        acts world >>= (`shouldBe` [TakenCase])

    it "refuses an item no watch printed, naming those it did, and consumes none" $ \world -> do
        handle <- printed world

        refused' <- state world ["chief", "seen", handle, "zz"]

        refused'.code `shouldBe` 2
        refused'.err `shouldContain` ["fix: one of " <> handle]
        acts world >>= (`shouldBe` [])

    it
        "refuses a blank handle by the argument alone, for every command that takes one"
        $ \world -> do
            refusals <-
                traverse
                    (state world . ("chief" :))
                    [ ["seen", "ab00", ""]
                    , ["take", " "]
                    , ["round-started", ""]
                    , ["tell", "z9", "--item", "", "go on"]
                    , ["revived", "z9", "--session", "s7", "--item", ""]
                    , ["start", "revive", "z9", "--item", ""]
                    , ["start", "round", "--repo", "/work", "--pr", prUrl, "--item", ""]
                        <> ["--title", "t", "--brief", "z9:1", "--goal", "go"]
                    ]

            [(ran.code, take 1 ran.err) | ran <- refusals]
                `shouldBe` replicate
                    7
                    (2, ["state chief: the handle - an item's handle is one line, not blank"])

    it "refuses the start of two items' handles, naming both, and consumes none" $ \world -> do
        chief <- runId <$> handedOver world
        inWorld world $
            appendsIn
                chief
                ( const
                    [ Chief
                        ( ItemsShown
                            ( (\key -> Shown key [] Nothing Nothing) . ItemKey . Digest
                                <$> "ab00000000000000" :| ["ab10000000000000"]
                            )
                        )
                    ]
                )

        refused' <- state world ["chief", "take", "ab"]

        (refused'.code, refused'.out) `shouldBe` (2, [])
        refused'.err `shouldContain` ["fix: one of ab00000000000000, ab10000000000000"]
        acts world >>= (`shouldBe` [])

    it "tells a run: its address, the text, and the item as told" $ \world -> do
        handle <- printed world
        run' <- runIdText <$> otherRun world

        told <- state world ["chief", "tell", run', "--item", handle, "go\non"]

        (told.code, told.out) `shouldBe` (0, ["address: uds:/s2", "text:", "go", "on"])
        consumed world >>= (`shouldBe` [(ToldCase, [handle])])

    it "logs what each printed item was, and the run it is about" $ \world -> do
        handle <- printed world
        run' <- otherRun world

        shown <- map (.event) <$> logged world

        [ (one.item, take 1 one.about, one.run, one.pr)
          | Chief (ItemsShown items) <- shown
          , one <- toList items
          ]
            `shouldBe` [
                           ( ItemKey (Digest handle)
                           , ["pr_approved"]
                           , Just run'
                           , Just (Url "https://github.com/o/r/pull/1")
                           )
                       ]

    it "refuses to tell a run about another run's item, and consumes none" $ \world -> do
        _ <- printed world
        run' <- runIdText <$> otherRun world
        othersItem world

        told <- state world ["chief", "tell", run', "--item", "ab00", "go on"]

        (told.code, told.out) `shouldBe` (2, [])
        Text.unlines told.err `contains` "chief tell z9 --item ab00000000000000"
        acts world >>= (`shouldBe` [])

    it
        "tells nobody when the session is gone, and names a round for a run that is done"
        $ \world -> do
            handle <- printed world
            run' <- runIdText <$> otherRun world
            gone world

            told <- state world ["chief", "tell", run', "--item", handle, "go on"]

            (told.code, told.out) `shouldBe` (2, [])
            fixOf told.err
                `shouldBe` [ "fix: chief start round --help  # a round if its PR is open, else chief start new"
                           ]
            acts world >>= (`shouldBe` [])

    it "names the revive alone for an agent chief launched" $ \world -> do
        run' <- launchedAgent world []
        gone world

        told <- state world ["chief", "tell", run', "go on"]

        (told.code, fixOf told.err) `shouldBe` (2, ["fix: chief start revive " <> run'])

    it "names no revive for an agent it launched whose run is done or stopped" $ \_ -> do
        fixes <-
            traverse
                ( \ending -> do
                    world <- newWorld
                    run' <- launchedAgent world ending
                    gone world
                    Text.replace run' "<run>" . Text.unlines . fixOf . (.err)
                        <$> state world ["chief", "tell", run', "go on"]
                )
                [ [["override", "gaps", "it", "ends", "here"], ["record", "gaps.done"]]
                , [["stop", "failed", "no", "access"]]
                ]

        fixes
            `shouldBe` [ "fix: chief start round --help  # a round if its PR is open, else chief start new\n"
                       , "fix: state init --resume <run> --reopen \"<why>\"  # only the user reopens it: ask first\n"
                       ]

    it "refuses the acts of a session that is not chief" $ \world -> do
        handle <- printed world
        exported world "STATE_SESSION" "s3"

        seen <- state world ["chief", "seen", handle]

        seen.code `shouldBe` 2
        acts world >>= (`shouldBe` [])

    it "consumes the question it answered, and no other of the same run" $ \world -> do
        _ <- handedOverThen world []
        asker <- otherRun world
        inWorld world (asksTextIn "First?" asker *> asksTextIn "Second?" asker)
        woken <- state world ["chief", "watch"]
        [(code, handle), _] <-
            pure (zip (allAfter "  question " woken) (allAfter "item " woken))

        answered <- state world ["chief", "answer", code <> " A", "--said", "A"]

        answered.code `shouldBe` 0
        consumed world >>= (`shouldBe` [(AnsweredCase, [handle])]) . take 1

    it "calls a run's session gone after a /clear only once the new one is gone too" $ \_ -> do
        told <- for [Idle, CannotTell "why", Dead] $ \newest -> do
            world <- newWorld
            run' <- launchedAgent world []
            clearedTo world "s3"
            modifyIORef' world $ \w ->
                w {sessions = [(SessionId "s2", Dead), (SessionId "s3", newest)]}
            ran <- state world ["chief", "tell", run', "go on"]
            pure (ran.code, take 1 ran.out)

        told `shouldBe` [(0, ["address: uds:/s3"]), (1, []), (2, [])]

    it "tells the session that bound the run, not one opened beside it since" $ \_ -> do
        told <- for [Idle, CannotTell "why"] $ \bound -> do
            world <- newWorld
            run' <- launchedAgent world []
            -- Any start in its worktree that binds nothing, as a /clear does.
            clearedTo world "s3"
            modifyIORef' world $ \w ->
                w {sessions = [(SessionId "s2", bound), (SessionId "s3", Idle)]}
            ran <- state world ["chief", "tell", run', "go on"]
            pure (ran.code, take 1 ran.out)

        told `shouldBe` [(0, ["address: uds:/s2"]), (1, [])]

    it "stores an answer, consumes its question and prints what to send" $ \world -> do
        code <- asking' world

        answered <- state world ["chief", "answer", code <> " A", "--said", "A"]

        (answered.code, filter ("address: " `Text.isPrefixOf`) answered.out)
            `shouldBe` (0, ["address: uds:/s2"])
        acts world >>= (`shouldBe` [AnsweredCase, ToldCase])

    it "prints a command for an unused answer that sends what the answer sent" $ \world -> do
        code <- asking' world
        answered <- state world ["chief", "answer", code <> " A", "--said", "A"]
        besideChief world [live "s2" Resting]
        modifyIORef' world $ \w -> w {clock = addUTCTime 1200 w.clock}

        woken <- state world ["chief", "watch"]
        told <- case Text.splitOn "'"
            <$> mapMaybe
                (Text.stripPrefix "an agent did not use its answer: tell the agent again: ")
                woken.out of
            [[command, text, ""]] -> state world (Text.words command <> [text])
            lines' -> fail ("not one whole command: " <> show lines')

        told.code `shouldBe` 0
        told.out `shouldBe` dropWhile (not . Text.isPrefixOf "address: ") answered.out

    it "stores the answer of a dead session, and names the revive" $ \world -> do
        code <- asking' world
        gone world

        answered <- state world ["chief", "answer", code <> " A", "--said", "A"]

        answered.code `shouldBe` 0
        run' <- runIdText <$> otherRun world
        fixOf answered.out
            `shouldBe` [ "fix: chief start revive "
                            <> run'
                            <> "  # chief did not start it: show the user first, and run this on their word"
                       ]
        acts world >>= (`shouldBe` [AnsweredCase])

    it "tells a session it cannot reach nothing, and consumes no item" $ \world -> do
        handle <- printed world
        run' <- runIdText <$> otherRun world
        unreachable world

        told <- state world ["chief", "tell", run', "--item", handle, "go on"]

        (told.code, told.out) `shouldBe` (1, [])
        Text.unlines told.err `contains` "where it takes messages is not known"
        acts world >>= (`shouldBe` [])

    it "stores the answer of a session it cannot reach, its message not told" $ \world -> do
        code <- asking' world
        unreachable world

        answered <- state world ["chief", "answer", code <> " A", "--said", "A"]

        answered.code `shouldBe` 0
        Text.unlines answered.out `contains` "the answer is stored, but where run"
        Text.unlines answered.out `shouldNotSatisfy` Text.isInfixOf "<text>"
        acts world >>= (`shouldBe` [AnsweredCase])

    it "refuses to tell a run that another run's lead leads" $ \world -> do
        _ <- handedOver world
        exported world "STATE_SESSION" "s2"
        addWorktree world "/ten-x"
        atWorktree world "/ten-x"
        tenX <- startedIn world ["--flow", "10x", "--notes", "/ten-x-notes"]
        for_ (breakdownArgs [plainTask "t1" []]) (succeeded <=< state world)
        addWorktree world childWorktree
        child <- childRun world tenX "/child" "t1"
        atWorktree world "/work"
        sessionExported world

        told <- state world ["chief", "tell", child, "go on"]

        (told.code, told.out) `shouldBe` (2, [])
        Text.unlines told.err `contains` "no session of the user's leads it"
        acts world >>= (`shouldBe` [])

    it "consumes the PR a revive was for, with the lost session" $ \world -> do
        (run', handle) <- redWithNoSession world

        revived <-
            state world ["chief", "revived", run', "--session", "s7", "--item", handle]
        again <- watchedAWhile world

        (revived.code, revived.err) `shouldBe` (0, [])
        consumed world
            >>= (`shouldBe` [(RevivedCase, [handle])]) . map (fmap (filter (== handle)))
        again.out `shouldBe` []

    it "refuses a revive for another run's item, naming that run's" $ \world -> do
        (run', _) <- redWithNoSession world
        othersItem world

        refused' <- state world ["chief", "start", "revive", run', "--item", "ab00"]

        (refused'.code, refused'.out) `shouldBe` (2, [])
        fixOf refused'.err
            `shouldBe` ["fix: chief start revive z9 --item ab00000000000000"]

    it "names the item in the revive, when the session it would tell is gone" $ \world -> do
        (run', handle) <- redWithNoSession world

        told <- state world ["chief", "tell", run', "--item", handle, "go on"]

        Text.unlines (fixOf told.err)
            `contains` ("chief start revive " <> run' <> " --item " <> handle)

    it "hides the PR a round started for" $ \world -> do
        handle <- printed world

        started <- state world ["chief", "round-started", handle]
        again <- watchedAWhile world

        (started.code, started.out) `shouldBe` (0, ["round_started " <> handle])
        consumed world >>= (`shouldBe` [(RoundStartedCase, [handle])])
        again.out `shouldBe` []

    it "refuses a round for an item that is not about its PR" $ \world -> do
        _ <- printed world
        othersItem world

        refused' <-
            state world $
                ["chief", "start", "round", "--repo", "/work", "--pr", prUrl, "--item", "ab00"]
                    <> ["--title", "t", "--brief", "z9:1", "--goal", "go"]

        (refused'.code, refused'.out) `shouldBe` (2, [])
        Text.unlines refused'.err
            `contains` ("item ab00000000000000 - it is not about " <> prUrl)

    it "merges though the act cannot be logged, and says why" $ \world -> do
        _ <- printed world

        merged <- ranProgram world (unwritten (Shell.main ["chief", "merge", prUrl]))

        merged.code `shouldBe` 0
        Text.unlines merged.out `contains` ("merged " <> prUrl)
        Text.unlines merged.err `contains` "disk I/O error"
        acts world >>= (`shouldBe` [])

    it "consumes the approved PR it merged, as the watch showed it" $ \world -> do
        handle <- printed world

        merged <- state world ["chief", "merge", prUrl]

        (merged.code, merged.err) `shouldBe` (0, [])
        consumed world >>= (`shouldBe` [(MergedCase, [handle])])

    it "consumes nothing when the merge is refused" $ \world -> do
        _ <- printed world
        change world (onPull InDraft)

        refused' <- state world ["chief", "merge", prUrl]

        refused'.code `shouldBe` 2
        acts world >>= (`shouldBe` [])

    it "consumes the lost session of a revive, though the new one took the run over" $ \world -> do
        handle <- lostAfter 360 world
        run' <- runIdText <$> otherRun world
        takenOverBy world "s7" Null run'

        revived <- state world ["chief", "revived", run', "--session", "s7"]

        revived.code `shouldBe` 0
        consumed world >>= (`shouldBe` [(RevivedCase, [handle])])

    it "consumes each dead run it closed" $ \world -> do
        handle <- lostAfter 90000 world

        swept <- state world ["chief", "archive", "--dead"]

        (swept.code, swept.err) `shouldBe` (0, [])
        consumed world >>= (`shouldBe` [(ArchivedCase, [handle])])

    describe "logs the deed's own data" $ do
        for_
            [
                ( "tell"
                , \world -> do
                    _ <- printed world
                    run' <- otherRun world
                    pure (["tell", runIdText run', "go\non"], toldS2 run' "go\non")
                )
            ,
                ( "tell --item"
                , \world -> do
                    handle <- printed world
                    run' <- otherRun world
                    pure (["tell", runIdText run', "--item", handle, "go"], toldS2 run' "go")
                )
            ,
                ( "merge"
                , \world -> do
                    _ <- printed world
                    pure (["merge", prUrl], ChiefEvent.Merged (Url prUrl) approvedSha)
                )
            ,
                ( "revived"
                , \world -> do
                    (run', handle) <- redWithNoSession world
                    pure
                        ( ["revived", run', "--session", "s7", "--item", handle]
                        , Revived (runId run') (SessionId "s7")
                        )
                )
            ,
                ( "archive --dead"
                , \world -> do
                    _ <- lostAfter 90000 world
                    run' <- otherRun world
                    pure (["archive", "--dead"], Archived run' (SessionId "s2"))
                )
            ]
            $ \(command, given) -> it command $ \world -> do
                (args, deed) <- given world

                _ <- succeeded =<< state world ("chief" : args)

                deeds world >>= (`shouldBe` [deed])

        it "answer: its line in the run that asked, then the message it printed" $ \world -> do
            code <- asking' world
            asker <- otherRun world

            sent <-
                succeeded =<< state world ["chief", "answer", code <> " A", "--said", "A"]

            stored <- loggedIn world otherNotes
            did <- deeds world
            did
                `shouldBe` [ Answered
                                AnswerGiven
                                    { qid
                                    , question = oneLine "Which?"
                                    , reply = Chose "A"
                                    , line = EventRef asker row.seq
                                    , by = UsersWords
                                    }
                           | row <- stored
                           , Event.Answered qid _ _ _ <- [row.event]
                           ]
                    <> [toldS2 asker (Text.intercalate "\n" (drop 1 (dropWhile (/= "text:") sent)))]

    it "logs a message told twice once, and prints it both times" $ \world -> do
        _ <- printed world
        run' <- otherRun world
        let telling = ["chief", "tell", runIdText run', "go on"]

        once <- succeeded =<< state world telling
        again <- succeeded =<< state world telling

        again `shouldBe` once
        deeds world >>= (`shouldBe` [toldS2 run' "go on"])

    it "logs a message told again once the line that held it was voided" $ \world -> do
        _ <- printed world
        run' <- otherRun world
        let telling = ["chief", "tell", runIdText run', "go on"]
        _ <- succeeded =<< state world telling
        lastVoided world

        _ <- succeeded =<< state world telling

        deeds world >>= (`shouldBe` replicate 2 (toldS2 run' "go on"))

    it "wakes chief again for an item once the act that hid it was voided" $ \world -> do
        handle <- printed world
        _ <- succeeded =<< state world ["chief", "seen", handle]
        lastVoided world

        again <- watchedAWhile world

        allAfter "item " again `shouldBe` [handle]
  where
    -- The handle of the lost lead a watch printed, its log this many seconds old.
    lostAfter seconds world = do
        _ <- handedOverThen world []
        besideChief world []
        modifyIORef' world $ \w -> w {clock = addUTCTime seconds w.clock}
        firstAfter "item " =<< state world ["chief", "watch"]
    fixOf = filter ("fix: " `Text.isPrefixOf`)
    -- The run a launched session s2 started for itself, which did these after its Fuel was set.
    launchedAgent world calls = do
        _ <- chiefOf world
        inLaunchedRun world $ do
            own <- runIdText <$> otherRun world
            takenOverBy world "s2" Null own
            for_ (["record", "fuel.set", "max"] : calls) (succeeded <=< state world)
            pure own
    contains text part = text `shouldSatisfy` Text.isInfixOf part
    unreachable world =
        modifyIORef' world $ \w -> w {sessions = [(SessionId "s2", CannotTell "no answer")]}
    -- A watch printed an item about run z9.
    othersItem world = do
        chief <- runId <$> runOf world
        let one = Shown (ItemKey (Digest "ab00000000000000")) [] (Just (runId "z9")) Nothing
        inWorld world (appendsIn chief (const [Chief (ItemsShown (pure one))]))
    -- A run that goes on, its session gone, and the handle of its red PR a watch printed.
    redWithNoSession world = do
        _ <- handedOverThen world []
        change world (onOpen (blocked [check "ci-ok" Failed]))
        besideChief world []
        gone world
        run' <- runIdText <$> otherRun world
        woken <- state world ["chief", "watch"]
        headings woken.out `shouldBe` ["a check of a PR failed"]
        (run',) <$> firstAfter "item " woken
    -- The handle of the approved PR a watch printed.
    printed world = do
        _ <- handedOver world
        change world (onHead approvedSha)
        firstAfter "item " =<< state world ["chief", "watch"]
    -- The code of the question a watch printed.
    asking' world = do
        _ <- handedOverThen world []
        asker <- otherRun world
        inWorld world (asksIn asker)
        firstAfter "  question " =<< state world ["chief", "watch"]

gone :: IORef World -> IO ()
gone world = modifyIORef' world $ \w -> w {sessions = [(SessionId "s2", Dead)]}

-- | The disk fails each write to a log.
unwritten :: (Log :> es) => Eff es a -> Eff es a
unwritten = interpose $ \env -> \case
    Locked _ _ -> throwIO (userError "disk I/O error")
    other -> passthrough env other
