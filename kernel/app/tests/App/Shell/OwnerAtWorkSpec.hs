-- | Who holds an approved PR up: each run that holds it, by its session and its log.
module App.Shell.OwnerAtWorkSpec (spec) where

import App.Testlib.ChiefWorld
import App.Testlib.World
import Data.Aeson (Value (Null))
import Data.Bifunctor (first)
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Chief.Effects.Sessions (SessionState (..))
import Processes.Chief.Testlib.PullGen (approvedSha)
import Shared.Stored.Id (SessionId (..), runIdText)
import Shared.Testlib.TaskFixtures (breakdownArgs, plainTask)
import Test.Hspec (Spec, before, describe, it, shouldReturn)

spec :: Spec
spec = describe "an approved PR" $ before newWorld $ do
    for_
        [ ("the newer", [("s2", Idle), ("s3", AtWork "busy")])
        , ("the older", [("s2", AtWork "busy"), ("s3", Idle)])
        ]
        $ \(which, states) ->
            it
                ( "is not held by the busy session of "
                    <> which
                    <> " of two runs that handed it over"
                )
                $ \world -> do
                    _ <- handedOver world
                    alsoHandedOver world (takenOverBy world "s3" Null)
                    sessionsAre world states

                    standing world `shouldReturn` ("approved", "bbbbbbb")

    it "is held by the busy lead of a run that stopped with it only registered" $ \world -> do
        _ <- handedOver world
        takenOverBy world "s3" Null =<< startedAtThird world []
        succeeds world ["artifact", prUrl, "--kind", "pr", "--tier", "useful"]
        stopRun world
        atWorktree world "/work"
        sessionsAre world [("s2", Idle), ("s3", AtWork "busy")]

        standing world `shouldReturn` ("held", "someone is at work")

    it "is not held by the busy lead of a 10x that stopped with its task in CI" $ \world -> do
        _ <- handedOver world
        addWorktree world "/third"
        atWorktree world "/third"
        tenX <-
            tenXAtFanOutBy world ["--notes", Text.pack thirdNotes] [plainTask "t1" []]
        takenOverBy world "s3" Null tenX
        succeeds world ["record", "task", "t1", "ci", prUrl]
        stopRun world
        atWorktree world "/work"
        sessionsAre world [("s2", Idle), ("s3", AtWork "busy")]

        standing world `shouldReturn` ("approved", "bbbbbbb")

    it "is not held by the busy lead of a 10x, which serves its other tasks too" $ \world -> do
        _ <- handedOver world
        tenX <- startedAtThird world ["--flow", "10x"]
        takenOverBy world "s3" Null tenX
        _ <- untaskedChild world tenX
        handsOver world
        atWorktree world "/work"
        sessionsAre world [("s2", Idle), ("s3", AtWork "busy")]

        standing world `shouldReturn` ("approved", "bbbbbbb")

    it
        "is held by a 10x's child until its lead records it as gone, and again once it acts"
        $ \world -> do
            _ <- handedOver world
            tenX <- startedAtThird world ["--flow", "10x"]
            takenOverBy world "s3" Null tenX
            traverse_ (succeeds world) (breakdownArgs [plainTask "t1" []])
            child <- childRun world tenX "/child" "t1"
            -- Not 'readied': a task's child starts with its fuel set.
            succeeds world ["override", "ready", "to", "hand", "over"]
            succeeds world ["record", "ready.done", prUrl]
            atWorktree world "/work"
            sessionsAre world [("s2", Idle), ("s3", Idle)]
            standing world `shouldReturn` ("held", "someone is at work")

            later world 1
            atWorktree world "/third"
            succeeds world ["record", "gone", child, "no", "answer"]
            atWorktree world "/work"
            standing world `shouldReturn` ("approved", "bbbbbbb")

            later world 1
            atWorktree world childWorktree
            succeeds world ["note", "--tier", "useful", "--topic", "back", "still here"]
            atWorktree world "/work"
            standing world `shouldReturn` ("held", "someone is at work")

    it "is not held by a run that handed it over and no session took over" $ \world -> do
        _ <- handedOver world
        alsoHandedOver world (const (pure ()))

        standing world `shouldReturn` ("approved", "bbbbbbb")

    for_ [("the newer", thirdNotes), ("the older", otherNotes)] $ \(which, itsNotes) ->
        it ("is held by an open fixer of " <> which <> " of two idle runs that hold it") $ \world -> do
            _ <- handedOver world
            alsoHandedOver world (takenOverBy world "s3" Null)
            sessionsAre world [("s2", Idle), ("s3", Idle)]
            standing world `shouldReturn` ("approved", "bbbbbbb")

            editLogIn world itsNotes (appendSpan "ci-fixer")

            standing world `shouldReturn` ("held", "someone is at work")

    it "is held by an unreadable run below the older of two runs that hold it" $ \world -> do
        _ <- handedOver world
        unreadBelowOther world
        later world 10
        alsoHandedOver world (takenOverBy world "s3" Null)
        sessionsAre world [("s2", Idle), ("s3", Idle)]

        standing world `shouldReturn` ("held", "a run cannot be read")

    it "is held by an unreadable run below the one that holds it" $ \world -> do
        _ <- handedOver world
        unreadBelowOther world
        atWorktree world "/work"

        standing world `shouldReturn` ("held", "a run cannot be read")

    describe "with an agent launched on its branch that shows no run yet" $ do
        for_ standsBySession $ \(is, stands) ->
            it ("is " <> Text.unpack (fst stands) <> " while its session is " <> show is) $ \world -> do
                _ <- handedOver world
                launchedOnto world "o/r" "fix/a"
                sessionsAre world [("s2", Idle), ("s9", is)]

                standing world `shouldReturn` stands

        it "is held no more once that agent's run shows, whatever its session does" $ \world -> do
            _ <- handedOver world
            launchedOnto world "o/r" "fix/a"
            sessionsAre world [("s2", Idle), ("s9", AtWork "busy")]
            standing world `shouldReturn` ("held", "someone is at work")

            exported world "STATE_SESSION" "s9"
            _ <- startedAtThird world []
            exported world "STATE_SESSION" "s1"
            atWorktree world "/work"

            standing world `shouldReturn` ("approved", "bbbbbbb")

    for_ [("branch", "o/r", "fix/b"), ("repository", "o/other", "fix/a")] $ \(what, repo, branch) ->
        it ("is not held by an agent launched on another " <> what) $ \world -> do
            _ <- handedOver world
            launchedOnto world repo branch
            sessionsAre world [("s2", Idle), ("s9", AtWork "busy")]

            standing world `shouldReturn` ("approved", "bbbbbbb")

    describe "that a run which does not read names" $ do
        for_ standsBySession $ \(is, stands) ->
            it ("is " <> Text.unpack (fst stands) <> " while its session is " <> show is) $ \world -> do
                _ <- handedOver world
                alsoUnread world prUrl
                sessionsAre world [("s2", Idle), ("s3", is)]

                standing world `shouldReturn` stands

        it "is not held when the run names a PR whose number only starts with its own" $ \world -> do
            _ <- handedOver world
            alsoUnread world (prUrl <> "1")
            sessionsAre world [("s2", Idle), ("s3", AtWork "busy")]

            standing world `shouldReturn` ("approved", "bbbbbbb")

-- | How the PR stands, by the state of the one session that may be at work on it.
standsBySession :: [(SessionState, (Text, Text))]
standsBySession =
    [ (AtWork "busy", ("held", "someone is at work"))
    , (CannotTell "no answer", ("held", "a session cannot be read"))
    , (Idle, ("approved", "bbbbbbb"))
    , (Dead, ("approved", "bbbbbbb"))
    ]

-- | One more run, of session @s3@, registers this PR, then logs what this kernel does not read.
alsoUnread :: IORef World -> Text -> IO ()
alsoUnread world url = do
    exported world "STATE_SESSION" "s3"
    takenOverBy world "s3" Null =<< startedAtThird world []
    exported world "STATE_SESSION" "s1"
    succeeds world ["artifact", url, "--kind", "pr", "--tier", "useful"]
    editLogIn world thirdNotes appendUnread
    atWorktree world "/work"

-- | One more run, in a worktree of its own, hands the same PR over and finishes, once bound so.
alsoHandedOver :: IORef World -> (Text -> IO ()) -> IO ()
alsoHandedOver world bound = do
    bound =<< startedAtThird world []
    handsOver world
    atWorktree world "/work"

-- | One more run, started with these flags in a worktree of its own, where later calls run: its id.
startedAtThird :: IORef World -> [Text] -> IO Text
startedAtThird world flags = do
    addWorktree world "/third"
    atWorktree world "/third"
    startedIn world $ ["--notes", Text.pack thirdNotes] <> flags

thirdNotes :: FilePath
thirdNotes = "/third-notes"

-- | A child of the 'otherRun' hands the PR over too, then logs what this kernel does not read.
unreadBelowOther :: IORef World -> IO ()
unreadBelowOther world = do
    parent <- otherRun world
    _ <- untaskedChild world (runIdText parent)
    handsOver world
    editLogIn world "/child" appendUnread

sessionsAre :: IORef World -> [(Text, SessionState)] -> IO ()
sessionsAre world states =
    modifyIORef' world $ \w -> w {sessions = map (first SessionId) states}

{- | How the PR stands, and why, as a merge of its approved head reads it. In a
copy of the world: the merge changes nothing here.
-}
standing :: IORef World -> IO (Text, Text)
standing world = do
    copy <- newIORef =<< readIORef world
    change copy (onHead approvedSha)
    ran <- state copy ["chief", "merge", prUrl]
    case (ran.code, ran.out, Text.breakOn readsAs <$> ran.err) of
        (0, merged : _, _) -> pure ("approved", Text.take 7 (Text.takeWhileEnd (/= ' ') merged))
        (_, _, (_, found) : _)
            | (state', why) <- Text.breakOn ": " (Text.drop (Text.length readsAs) found)
            , not (Text.null found) ->
                pure (state', fst (Text.breakOn ", not as approved" (Text.drop 2 why)))
        _ -> fail ("neither merged nor held: " <> show (ran.out, ran.err))
  where
    readsAs = "it reads as "
