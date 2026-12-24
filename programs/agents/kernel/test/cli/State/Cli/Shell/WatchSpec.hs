-- | @state chief watch@ over the doubles: what ends it, when, and how.
module State.Cli.Shell.WatchSpec (spec, asksIn) where

import Control.Monad (replicateM, (<=<))
import Control.Monad qualified as Monad (when)
import Data.Aeson (Value (Null))
import Data.Foldable (for_)
import Data.IORef (IORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Doubles.GitHubPulls (GitHub (..))
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpose, passthrough)
import Effectful.Exception (throwIO)
import Effects.Clock (Clock (..), now)
import Effects.Console (Console (Out))
import Effects.Gh (RateLimit (..))
import Effects.Log (Log (Roots))
import Effects.Log qualified as RunLog
import Effects.Sessions (Sessions (Live))
import Numeric.Natural (Natural)
import State.Cli.Shell qualified as Shell
import State.Cli.Shell.ChiefWorld
import State.Cli.Shell.World
import State.Protocol.LineageGen qualified as LineageGen
import State.Protocol.LiveSessions (Activity (Working))
import State.Protocol.Pull hiding (PullState (..))
import State.Protocol.PullGen (agent, blocked, check)
import State.Run.Ask (Above (TheUser), Kind (Pick), QId (..), Reply (Chose))
import State.Run.ChiefEvent (Act (Seen), ChiefEvent (..))
import State.Run.Event (
    Asker (Itself),
    Decider (UserSaid),
    Envelope (..),
    Event (Chief, Forwarded),
    Source (Cli),
 )
import State.Run.Event qualified as Event (Event (Answered))
import State.Run.EventGen (asksWhich, verbatim)
import State.Run.Id (RunId, parseRunId)
import Test.Hspec (Spec, before, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "state chief watch over the doubles" $ before newWorld $ do
    it
        "prints an open question at once, whole, with its item, though GitHub is down"
        $ \world -> do
            _ <- chiefOf world
            (_, qid) <- inOtherRun world (askedHere world)
            change world (\hub -> hub {down = Just "HTTP 502"})

            (watched, took) <- timed world (state world ["chief", "watch"])

            (watched.code, took) `shouldBe` (0, 0)
            take 1 watched.out
                `shouldBe` [ "an agent asks a question: answer it if it is small and you have proof, else show the user"
                           ]
            filter (qid `Text.isInfixOf`) watched.out `shouldSatisfy` (not . null)

    it
        "prints the same bytes again until chief acts, and from the third time sends it to the user"
        $ \world -> do
            _ <- chiefOf world
            _ <- inOtherRun world (askedHere world)

            prints <- replicateM 3 ((.out) <$> state world ["chief", "watch"])

            case prints of
                [first', second, third] -> do
                    second `shouldBe` first'
                    take 1 third `shouldBe` ["an agent asks a question: show the user"]
                _ -> fail "not three prints"

    it "counts what GitHub tells once a second read, a minute later, tells it too" $ \world -> do
        _ <- handedOver world

        (watched, took) <- timed world (state world ["chief", "watch"])

        (watched.code, filter ("a PR" `Text.isPrefixOf`) watched.out)
            `shouldBe` (0, ["a PR is approved: merge it: chief merge " <> prUrl])
        took `shouldSatisfy` (\t -> t >= 60 && t <= 130)

    it "asks GitHub at most once a minute, and keeps what it told while it fails" $ \world -> do
        _ <- handedOver world
        plan
            world
            [(5, \hub -> hub {down = Just "HTTP 502"}), (300, \hub -> hub {down = Nothing})]

        (watched, _) <- timed world (state world ["chief", "watch"])

        readAt <- (.github.reads) <$> readIORef world
        watched.code `shouldBe` 0
        zipWith diffUTCTime readAt (drop 1 readAt) `shouldSatisfy` all (>= 60)

    for_
        [ ("GitHub answers", const id)
        , ("GitHub fails", \_ hub -> hub {down = Just "HTTP 502"})
        ,
            ( "GitHub's limit is spent"
            , \from hub -> hub {down = Just "limited", limit = RateLimit 0 (addUTCTime 5000 from)}
            )
        ]
        $ \(name, github) ->
            it
                ("prints a question asked while it watches within 30 seconds, while " <> name)
                $ \world -> do
                    _ <- workedOn world
                    asker <- otherRun world
                    start' <- (.clock) <$> readIORef world
                    change world (github start')

                    (watched, took) <-
                        timed world $
                            ranProgram
                                world
                                (during (addUTCTime 95 start') (asksIn asker) (Shell.main ["chief", "watch"]))

                    (watched.code, headings watched.out)
                        `shouldBe` (0, ["an agent asks a question"])
                    took `shouldSatisfy` (\t -> t >= 90 && t <= 120)

    it "asks GitHub nothing until its spent limit resets" $ \world -> do
        _ <- workedOn world
        start' <- (.clock) <$> readIORef world
        let reset = addUTCTime 1000 start'
        change world (\hub -> hub {down = Just "limited", limit = RateLimit 0 reset})
        plan
            world
            [(1000, \hub -> conflicted hub {down = Nothing, limit = RateLimit 5000 reset})]

        watched <- state world ["chief", "watch"]

        readAt <- readsOf world
        headings watched.out `shouldBe` ["a PR has a conflict"]
        map (>= reset) readAt `shouldBe` [False, True, True]

    it "waits 1, 2, 4, then 5 minutes after each failure in a row" $ \world -> do
        _ <- workedOn world
        change world (\hub -> hub {down = Just "HTTP 502"})
        plan world [(1000, \hub -> conflicted hub {down = Nothing})]

        watched <- state world ["chief", "watch"]

        readAt <- readsOf world
        headings watched.out `shouldBe` ["a PR has a conflict"]
        zipWith (flip diffUTCTime) readAt (drop 1 readAt)
            `shouldBe` [60, 120, 240, 300, 300, 60]

    it "asks for one repository a tick, and for each once a minute" $ \world -> do
        _ <- workedOn world
        addWorktree world "/third"
        atWorktree world "/third"
        third <- startedIn world ["--notes", "/third-notes"]
        takenOverBy world "s2" Null third
        for_
            [ ["record", "fuel.set", "max"]
            , ["override", "ready", "to", "hand", "over"]
            , ["record", "ready.done", "https://github.com/o/other/pull/2"]
            ]
            (succeeded <=< state world)
        atWorktree world "/work"

        watched <- state world ["chief", "watch"]

        readAt <- readsOf world
        headings watched.out `shouldBe` ["GitHub does not show a PR"]
        zipWith (flip diffUTCTime) readAt (drop 1 readAt) `shouldBe` [10, 50]

    it "wakes for no conflict that one read alone found" $ \world -> do
        _ <- workedOn world
        plan
            world
            [ (50, conflicted)
            , (100, onOpen (\o -> o {mergeability = Mergeable}))
            , (290, conflicted)
            ]

        (watched, took) <- timed world (state world ["chief", "watch"])

        (headings watched.out, took) `shouldBe` (["a PR has a conflict"], 370)

    it
        "prints an item again when it was killed after it logged the item, before the print"
        $ \world -> do
            _ <- chiefOf world
            _ <- inOtherRun world (askedHere world)

            killed <- ranProgram world (unheard (Shell.main ["chief", "watch"]))
            next <- state world ["chief", "watch"]
            third <- state world ["chief", "watch"]

            killed.out `shouldBe` []
            take 1 next.out
                `shouldBe` [ "an agent asks a question: answer it if it is small and you have proof, else show the user"
                           ]
            take 1 third.out `shouldBe` ["an agent asks a question: show the user"]

    describe "once another session took chief over" $ do
        it "ends as not chief at the next tick" $ \world -> do
            chief <- maybe (fail "no run id") pure . parseRunId =<< workedOn world
            start' <- (.clock) <$> readIORef world

            (watched, took) <-
                timed world $
                    ranProgram
                        world
                        ( during
                            (addUTCTime 95 start')
                            (takenOver "s3" chief)
                            (Shell.main ["chief", "watch"])
                        )

            (watched.code, watched.out, last watched.err, took)
                `shouldBe` (2, [], "watch: not chief", 100)

        it
            "prints and logs nothing, though a question is open and it was chief a moment before"
            $ \world -> do
                chief <- maybe (fail "no run id") pure . parseRunId =<< chiefOf world
                _ <- inOtherRun world (askedHere world)

                watched <-
                    ranProgram
                        world
                        (asSessionsAreRead (takenOver "s3" chief) (Shell.main ["chief", "watch"]))

                shown <- filter isShown . map (.event) <$> logged world
                (watched.code, watched.out, last watched.err, shown)
                    `shouldBe` (2, [], "watch: not chief", [])

    it "says the sessions cannot be read once that lasts 5 minutes" $ \world -> do
        _ <- handedOverThen world []

        (watched, took) <- timed world (state world ["chief", "watch"])

        (headings watched.out, took)
            `shouldBe` (["the sessions cannot all be read"], 300)

    it "says a check has no result an hour after the push" $ \world -> do
        _ <- workedOn world
        pushedAt <- addUTCTime (-3300) . (.clock) <$> readIORef world
        change
            world
            ( onOpen
                (\o -> (blocked [check "ci-ok" Unfinished] o) {pushes = [(agent, pushedAt)]})
            )

        (watched, took) <-
            timed world (ranFor 600 world (Shell.main ["chief", "watch"]))

        (headings watched.out, took)
            `shouldBe` (["a check of a PR has no result after an hour"], 300)

    it "wakes nobody for a question that is answered while it watches" $ \world -> do
        _ <- workedOn world
        asker <- otherRun world
        inWorld world (asksIn asker)
        open <- state world ["chief", "watch"]
        chief <- maybe (fail "no run id") pure . parseRunId =<< runOf world
        shown <-
            (\events -> [keys | Chief (ItemsShown keys) <- events]) . map (.event)
                <$> logged world
        inWorld world (for_ shown (appendsIn chief . const . pure . Chief . Acted Seen))
        start' <- (.clock) <$> readIORef world

        left <-
            ranFor 300 world $
                during (addUTCTime 95 start') (answersIn asker) (Shell.main ["chief", "watch"])

        headings open.out `shouldBe` ["an agent asks a question"]
        left.out `shouldBe` []

    it "ends with exit 1 when the store fails" $ \world -> do
        _ <- handedOver world

        watched <- ranProgram world (brokenStore (Shell.main ["chief", "watch"]))

        (watched.code, last watched.err) `shouldBe` (1, "watch: error")

    it "tells a session that is not chief so" $ \world -> do
        sessionExported world

        watched <- state world ["chief", "watch"]

        (watched.code, last watched.err) `shouldBe` (2, "watch: not chief")

    it "refuses an old digest, naming the new form" $ \world -> do
        refused <- refusal world "" ["chief", "watch", "94669a5bf6b95d8b"]
        fst refused
            `shouldSatisfy` ("a watch takes no digest any more" `Text.isInfixOf`)

-- | What the calls give, and how long they took on the world's clock.
timed :: IORef World -> IO a -> IO (a, NominalDiffTime)
timed world calls = do
    before' <- (.clock) <$> readIORef world
    done <- calls
    after' <- (.clock) <$> readIORef world
    pure (done, diffUTCTime after' before')

-- | The disk fails each list of the root runs.
brokenStore :: (Log :> es) => Eff es a -> Eff es a
brokenStore = interpose $ \env -> \case
    Roots -> throwIO (userError "disk I/O error")
    other -> passthrough env other

-- | What each item printed is.
headings :: [Text] -> [Text]
headings out =
    [ Text.takeWhile (/= ':') line
    | line <- out
    , not (Text.null line)
    , not (any (`Text.isPrefixOf` line) ["item ", "  "])
    ]

-- | 'handedOverThen', the run of @s2@ going on and its session at work: a PR held, that wakes nobody.
workedOn :: IORef World -> IO Text
workedOn world =
    handedOverThen world []
        <* besideChief world [LineageGen.live "s2" (Working "busy")]

conflicted :: GitHub -> GitHub
conflicted = onOpen (\o -> o {mergeability = Conflicted})

-- | When GitHub was asked, the first first.
readsOf :: IORef World -> IO [UTCTime]
readsOf world = reverse . (.github.reads) <$> readIORef world

isShown :: Event -> Bool
isShown = \case
    Chief (ItemsShown _) -> True
    _ -> False

-- | This is done just before the sleep that passes this time.
during :: (Clock :> es) => UTCTime -> Eff es () -> Eff es a -> Eff es a
during when' act = interpose $ \env -> \case
    Sleep wait -> do
        at' <- now
        Monad.when (at' < when' && when' <= addUTCTime wait at') act
        passthrough env (Sleep wait)
    other -> passthrough env other

-- | This is done each time the sessions are read, so after the runs are.
asSessionsAreRead :: (Sessions :> es) => Eff es () -> Eff es a -> Eff es a
asSessionsAreRead act = interpose $ \env -> \case
    Live -> act *> passthrough env Live
    other -> passthrough env other

-- | Killed as it prints: nobody reads what it says.
unheard :: (Console :> es) => Eff es a -> Eff es a
unheard = interpose $ \env -> \case
    Out _ -> pure ()
    other -> passthrough env other

asksIn, answersIn :: (Clock :> es, Log :> es) => RunId -> Eff es ()
asksIn asker = appendsIn asker $ \line ->
    let qid = QId asker line in [asksWhich qid Pick Itself, Forwarded qid TheUser]
answersIn asker = appendsIn asker $ \line ->
    [ Event.Answered
        (QId asker (line - 2))
        (Chose "A")
        TheUser
        (UserSaid (verbatim "K2 A"))
    ]

-- | The run logs these now, the first at the seq given.
appendsIn ::
    (Clock :> es, Log :> es) => RunId -> (Natural -> [Event]) -> Eff es ()
appendsIn run' events = do
    ts <- now
    RunLog.locked run' $ \before' ->
        ( [ lastOne {seq = at', ts, event, source = Cli}
          | lastOne <- take 1 (reverse (foldMap (.events) before'))
          , (at', event) <- zip [lastOne.seq + 1 ..] (events (lastOne.seq + 1))
          ]
        , ()
        )
