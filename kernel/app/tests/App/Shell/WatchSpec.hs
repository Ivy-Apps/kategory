-- | @state chief watch@ over the doubles: what ends it, when, and how.
module App.Shell.WatchSpec (spec) where

import App.Effects.Log (Log (LastPosition, Roots, RootsMovedSince))
import App.Effects.Log qualified as RunLog
import App.Shell qualified as Shell
import App.Shell.Program qualified as Program
import App.Testlib.ChiefWorld
import App.Testlib.Doubles.Log (interceptingLog)
import App.Testlib.World
import Control.Monad (replicateM, when)
import Data.Aeson (Value (Null))
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Effectful (Eff, (:>))
import Effectful.Exception (throwIO)
import Engine.Run.Stored.Event (EngineEvent (Started))
import Engine.Run.Stored.Event qualified as Event (Start (..))
import Engine.Run.Stored.Principal (Link (Direct), Parent (..), Principal (..))
import Engine.Store.Effects.Log (Position (..))
import Facts.Questions.Api (
    Above (TheUser),
    Asker (Itself),
    Decider (UserSaid),
    Kind (Pick),
    QuestionEvent (Forwarded),
 )
import Facts.Questions.Api qualified as Event (QuestionEvent (Answered))
import Facts.Roadmap.Api (
    ItemId,
    Obstacle (..),
    RoadmapEvent (DeployRequested, ItemDropped, ItemPrSet, PrSeen),
    Seen (SeenUnmerged),
    UnmergedPr (CanMerge, Cannot, Closed),
    Why (HasObstacle),
 )
import Facts.Roadmap.Api qualified as Seen (Seen (Merged))
import Facts.Roadmap.Testlib.Fixtures (
    added,
    building,
    endsAtMerge,
    lacksLower,
    lower,
    upper,
 )
import Hedgehog (Gen, annotateShow, cover, evalIO, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Chief.Api (
    Activity (Resting, Working),
    ChiefEvent (..),
    Listing (Partial, Whole),
    LiveSession (since),
    Mergeability (..),
    OpenFacts (..),
    Opinion (..),
    Outcome (..),
    RepoFacts (..),
    Reported (..),
    ReviewVerdict (..),
    Stage (..),
 )
import Processes.Chief.Effects.Sessions (
    SessionState (Dead, Idle),
    Sessions (Live),
 )
import Processes.Chief.Testlib.Doubles.Sessions (interceptingSessions)
import Processes.Chief.Testlib.GithubPulls (GitHub (..))
import Processes.Chief.Testlib.LineageGen qualified as LineageGen
import Processes.Chief.Testlib.PullGen (
    agent,
    approvable,
    approval,
    approver,
    blocked,
    check,
    headSha,
    pull,
    says,
 )
import Processes.Chief.Testlib.PullGen qualified as PullGen (at)
import Run.Event (Envelope (..), Event (Chief, OfEngine, OfQuestion, Roadmap))
import Run.Testlib.EventGen (asksWhich)
import Run.Testlib.LogLines (inSession, lineOf)
import Run.Testlib.LogLines qualified as LogLines (start)
import Shared.Effects.Clock (Clock, now)
import Shared.Effects.Console (Console (Out))
import Shared.Effects.Github (Gh (GraphQlQuery), RateLimit (..))
import Shared.Stored.Id (RunId, SessionId (..), runIdText)
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply (Chose))
import Shared.Stored.StepArtifact (Branch (..), Shape (OwnPr), shaText)
import Shared.Stored.Trigger (Trigger (ByInit))
import Shared.Testlib.Doubles.Console (interceptingConsole)
import Shared.Testlib.Doubles.Github (interceptingGh)
import Shared.Testlib.Spelled (runId, verbatim)
import System.Exit (ExitCode)
import Test.Hspec (
    Expectation,
    Spec,
    before,
    describe,
    it,
    shouldBe,
    shouldReturn,
    shouldSatisfy,
 )
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "state chief watch over the doubles" $ before newWorld $ do
    it
        "prints an open question at once, whole, with its item, though GitHub is down"
        $ \world -> do
            _ <- chiefOf world
            (_, qid) <- inLaunchedRun world (askedHere world)
            change world (\hub -> hub {down = Just "HTTP 502"})

            (watched, took) <- timedWatch world

            (watched.code, took) `shouldBe` (0, 0)
            watched.out `startsWith` toAnswer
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
                    third `startsWith` toShow
                _ -> fail "not three prints"

    it "counts what GitHub tells once a second read, a minute later, tells it too" $ \world -> do
        _ <- handedOver world

        (watched, took) <- timedWatch world

        (watched.code, filter ("a PR" `Text.isPrefixOf`) watched.out)
            `shouldBe` (0, ["a PR is approved: chief merge " <> prUrl])
        took `shouldSatisfy` (\t -> t >= 60 && t <= 130)

    it "asks GitHub at most once a minute, and keeps what it told while it fails" $ \world -> do
        _ <- rested world
        plan
            world
            [(5, \hub -> hub {down = Just "HTTP 502"}), (300, \hub -> hub {down = Nothing})]

        (watched, took) <- timedWatch world

        -- One read before the outage and one after it, at 480 seconds, tell of the PR.
        readAt <- readsOf world
        (headings watched.out, took) `shouldBe` (["a PR is approved"], 490)
        gapsBetween readAt `shouldSatisfy` all (>= 60)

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
                    start' <- clockOf world
                    change world (github start')

                    (watched, took) <-
                        timed world $
                            ranFor 300 world $
                                during (addUTCTime 95 start') (asksIn asker) (Shell.main ["chief", "watch"])

                    (watched.code, headings watched.out)
                        `shouldBe` (0, ["an agent asks a question"])
                    took `shouldSatisfy` (\t -> t >= 90 && t <= 120)

    it "asks GitHub nothing until its spent limit resets" $ \world -> do
        _ <- workedOn world
        start' <- clockOf world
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
        gapsBetween readAt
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
            (called world)
        atWorktree world "/work"

        watched <- state world ["chief", "watch"]

        readAt <- readsOf world
        headings watched.out `shouldBe` ["GitHub does not show a PR"]
        gapsBetween readAt `shouldBe` [10, 50]

    it "wakes for no conflict that one read alone found" $ \world -> do
        _ <- workedOn world
        plan
            world
            [ (50, conflicted)
            , (100, onOpen (\o -> o {mergeability = Mergeable}))
            , (290, conflicted)
            ]

        (watched, took) <- timedWatch world

        (headings watched.out, took) `shouldBe` (["a PR has a conflict"], 370)

    it
        "prints an item again when it was killed after it logged the item, before the print"
        $ \world -> do
            _ <- chiefOf world
            _ <- inLaunchedRun world (askedHere world)

            killed <- ranProgram world (unheard (Shell.main ["chief", "watch"]))
            next <- watchedAWhile world
            third <- watchedAWhile world

            killed.out `shouldBe` []
            next.out `startsWith` toAnswer
            third.out `startsWith` toShow

    describe "once another session took chief over" $ do
        it "ends as not chief at the next tick" $ \world -> do
            chief <- parsedRunId =<< workedOn world
            start' <- clockOf world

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
                chief <- parsedRunId =<< chiefOf world
                _ <- inOtherRun world (askedHere world)

                watched <-
                    ranProgram world $
                        asSessionsAreRead (takenOver "s3" chief) (Shell.main ["chief", "watch"])

                shown <- filter isShown . map (.event) <$> logged world
                (watched.code, watched.out, last watched.err, shown)
                    `shouldBe` (2, [], "watch: not chief", [])

    it "says the sessions cannot be read once that lasts 5 minutes" $ \world -> do
        _ <- stillFixed world

        (watched, took) <- timedWatch world

        (headings watched.out, took)
            `shouldBe` (["the sessions cannot all be read"], 300)

    it "wakes for no short failure to read the sessions, however long after another" $ \world -> do
        _ <- workedOn world
        start' <- clockOf world
        let from `to` until' = (addUTCTime from start', addUTCTime until' start')

        (watched, took) <-
            timed world $
                ranFor 600 world $
                    unlistedIn [0 `to` 60, 400 `to` 460] (Shell.main ["chief", "watch"])

        (watched.out, took) `shouldBe` ([], 600)

    it "says GitHub gives no answer once that lasts 30 minutes" $ \world -> do
        _ <- workedOn world
        change world (\hub -> hub {down = Just "HTTP 502"})

        (watched, took) <-
            timed world (ranFor 2400 world (Shell.main ["chief", "watch"]))

        (headings watched.out, took) `shouldBe` (["GitHub gives no answer"], 1800)

    it "offers to revive an agent chief launched once its session is gone" $ \world -> do
        _ <- chiefOf world
        approverSet world
        launchedS2 world
        addWorktree world "/other"
        run' <- byOthersSession world "/other" $ do
            started <- startedIn world ["--notes", Text.pack otherNotes]
            started <$ takenOverBy world "s2" Null started
        besideChief world []

        watched <- ranFor 600 world (Shell.main ["chief", "watch"])

        watched.out
            `startsWith` ("the session of an agent you started is gone: chief start revive " <> run')

    it "says a check has no result an hour after the push" $ \world -> do
        _ <- workedOn world
        pushedAt <- addUTCTime (-3300) <$> clockOf world
        change world . onOpen $ \o ->
            (blocked [check "ci-ok" Unfinished] o) {pushes = [(agent, pushedAt)]}

        (watched, took) <-
            timed world (ranFor 600 world (Shell.main ["chief", "watch"]))

        (headings watched.out, took)
            `shouldBe` (["a check of a PR has no result after 1 h"], 300)

    it "counts that hour from the start of a check run again long after the push" $ \world -> do
        _ <- workedOn world
        start' <- clockOf world
        let ago seconds = addUTCTime (-seconds) start'
            rerun = (check "ci-ok" Unfinished) {started = Just (ago 3300)}
        change world (onOpen (\o -> (blocked [rerun] o) {pushes = [(agent, ago 7200)]}))

        (watched, took) <-
            timed world (ranFor 600 world (Shell.main ["chief", "watch"]))

        (headings watched.out, took)
            `shouldBe` (["a check of a PR has no result after 1 h"], 300)

    it "wakes chief once for a quiet agent, and once more past 6 hours" $ \world -> do
        (_, watchedAt) <- quietAgent world

        woken <- traverse watchedAt [2000, 3000, 9000, 22000, 30000]

        map headings woken
            `shouldBe` [[], ["an agent went quiet"], [], ["an agent is quiet for 6 h"], []]

    it
        "wakes chief for one it told to go on only 6 hours after that, with the stop to send"
        $ \world -> do
            (quiet, watchedAt) <- quietAgent world
            first' <- watchedAt 3000
            succeeds world ["chief", "tell", runIdText quiet, "go on"]

            early <- watchedAt 22000
            due <- watchedAt 24700

            map headings [first', early] `shouldBe` [["an agent went quiet"], []]
            due `startsWith` "an agent is quiet for 6 h: find the cause, "
            take 1 due `shouldSatisfy` any ("or to stop it, " `Text.isInfixOf`)

    it "wakes nobody for a question that is answered while it watches" $ \world -> do
        _ <- workedOn world
        asker <- otherRun world
        inWorld world (asksIn asker)
        open <- state world ["chief", "watch"]
        sawAll world
        start' <- clockOf world

        left <-
            ranFor 300 world $
                during
                    (addUTCTime 95 start')
                    (answersItsOwn asker)
                    (Shell.main ["chief", "watch"])

        headings open.out `shouldBe` ["an agent asks a question"]
        left.out `shouldBe` []

    for_
        [ ("missing", Nothing, "not named")
        , ("empty", Just " \n", "not named")
        , ("malformed", Just "a/b\n", "not one login")
        , ("of two logins", Just "ana\nbob\n", "not one login")
        , ("the agents' own login", Just "Acme-Agent\n", "is the agents' own account")
        ]
        $ \(name, text, why) ->
            it ("says nobody can approve with an approver file that is " <> name) $ \world -> do
                _ <- rested world
                maybe (removeFile world approverFile) (putFile world approverFile) text

                watched <- watchedAWhile world

                headings watched.out `shouldBe` ["nobody is set to approve PRs"]
                filter ("  why: " `Text.isPrefixOf`) watched.out `shouldBe` ["  why: " <> why]

    it "wakes for a red default branch, which holds back no approved PR" $ \world -> do
        _ <- rested world
        change
            world
            (\hub -> hub {facts = hub.facts {mainChecks = [check "ci-ok" Failed]}})

        watched <- watchedAWhile world

        headings watched.out `shouldBe` ["a PR is approved", "the main branch is red"]

    for_
        [
            ( "a comment"
            , "the user wrote on a PR"
            , \o -> o {said = [says approver 200]}
            , []
            )
        ,
            ( "a request for changes"
            , "the user wrote on a PR"
            , \o -> o {opinions = [approval {verdict = WantsChanges}]}
            , []
            )
        ,
            ( "an approval and words an agent answered"
            , "a PR is approved"
            , \o -> o {said = [says agent 201, says approver 200]}
            , [says agent 301]
            )
        ]
        $ \(name, heading, wrote, reply) ->
            it ("wakes again for more words of the approver after " <> name <> " chief saw") $ \world -> do
                _ <- rested world
                change world (onOpen wrote)
                first' <- watchedAWhile world
                sawAll world
                plan
                    world
                    [(90, onOpen (\o -> o {said = reply <> [says approver 300] <> o.said}))]

                (second, took) <- timed world (watchedAWhile world)

                map (headings . (.out)) [first', second] `shouldBe` [[heading], [heading]]
                took `shouldSatisfy` (>= 90)

    it "wakes for no closed PR, and again once it is back" $ \world -> do
        _ <- workedOn world
        change world conflicted
        open <- watchedAWhile world
        change world (onPull ClosedUnmerged)
        plan world [(100, conflicted . onPull (UpForMerge approvable))]

        (back, took) <- timed world (watchedAWhile world)

        map (headings . (.out)) [open, back]
            `shouldBe` [["a PR has a conflict"], ["a PR has a conflict"]]
        took `shouldSatisfy` (>= 100)

    it "prints what a watch that reads every run at each tick prints" $ \_ -> hedgehog $ do
        moves <- forAll (Gen.list (Range.linear 1 8) genMove)
        cover
            20
            "a run begins while it watches"
            (any (\(tick, _, _, _) -> tick > 0) moves)
        cover 20 "a child run moves after its root was read" $
            or
                [ tick > before'
                | (tick, root, Just _, _) <- moves
                , (before', root', _, _) <- moves
                , root' == root
                ]
        cover 10 "a question stays open" (or [True | (_, _, _, Asks) <- moves])

        (cached, full) <- evalIO $ do
            world <- newWorld
            _ <- chiefOf world
            approverSet world
            modifyIORef' world $ \w ->
                w {live = Whole (LineageGen.running "/t" [LineageGen.live "s1" Resting])}
            other <- newIORef =<< readIORef world
            start' <- clockOf world
            (,)
                <$> ended world (amid start' moves (Shell.main ["chief", "watch"]))
                <*> ended other (amid start' moves (readingAll (Shell.main ["chief", "watch"])))

        cached === full
        let (code, printed, shown, _) = cached
        annotateShow printed
        (code, length shown) === (0, 1)

    describe "for the items of chief's roadmap" $ do
        it "wakes for the merge of an item's approved PR, though no run holds that PR" $ \world -> do
            onRoadmap world withPr (UpForMerge approvable)

            (watched, took) <- timedUpTo 2400 world

            (headings watched.out, took) `shouldBe` ([itemWaits], 70)
            watched.out `tells` ("next step: chief merge '" <> prUrl <> "'")
            seenOf world `shouldReturn` [SeenUnmerged CanMerge]

        it "gives an item's approved PR that a run holds no row of its own" $ \world -> do
            _ <- rested world
            roadmapLogs world withPr

            watched <- ranFor 600 world (Shell.main ["chief", "watch"])

            headings watched.out `shouldBe` [itemWaits]
            watched.out `tells` ("next step: chief merge '" <> prUrl <> "'")

        it "has an item built on once its engineer is gone, after two replies on its PR" $ \world -> do
            onRoadmap world withPr InDraft
            engineerGone world

            (watched, took) <- timedUpTo 600 world

            (headings watched.out, took) `shouldBe` ([itemWaits], 70)
            watched.out `tells` "start it again"

        it "has no item built on whose engineer made its PR ready and ended" $ \world -> do
            onRoadmap world withPr (UpForMerge approvable)
            engineerGone world

            (watched, took) <- timedUpTo 600 world

            (headings watched.out, took) `shouldBe` ([itemWaits], 70)
            watched.out `tells` ("next step: chief merge '" <> prUrl <> "'")

        for_
            [
                ( "merges first a PR its engineer made ready"
                , UpForMerge approvable
                , "next step: chief merge '"
                )
            , ("has an item built on whose PR is still a draft", InDraft, "start it again")
            ]
            $ \(name, stage, nextStep) ->
                it (name <> ", after two replies since its run ended") $ \world -> do
                    onRoadmap world withPr InDraft
                    inWorld world $ begins (SessionId "s2") s2Run (ByUser OwnPr)
                    plan world [(75, onPull stage)]
                    start' <- clockOf world

                    (watched, took) <-
                        timed world $
                            ranFor 600 world $
                                during
                                    (addUTCTime 85 start')
                                    (appendsIn s2Run (const [LineageGen.stopped]))
                                    (Shell.main ["chief", "watch"])

                    (headings watched.out, took) `shouldBe` ([itemWaits], 190)
                    watched.out `tells` nextStep

        it "says GitHub does not show an item's PR once a second reply says so" $ \world -> do
            onRoadmap world withPr notApproved
            change world (\hub -> hub {pulls = Map.empty})

            (watched, took) <- timedUpTo 600 world

            (headings watched.out, took) `shouldBe` (["GitHub does not show a PR"], 70)
            watched.out `tells` prUrl

        it "logs nothing of an item dropped while GitHub answers, and goes on" $ \world -> do
            onRoadmap world withPr notApproved
            chief <- parsedRunId =<< runOf world
            start' <- clockOf world

            (watched, took) <-
                timed world $
                    ranFor 300 world $
                        asGitHubAnswers
                            (addUTCTime 60 start')
                            (appendsIn chief (const (map Roadmap (closedAndDropped lower))))
                            (Shell.main ["chief", "watch"])

            (watched.out, took) `shouldBe` ([], 300)
            seenOf world `shouldReturn` [SeenUnmerged Closed]

        it "prints an approved PR outside the roadmap as it does with none" $ \world -> do
            _ <- rested world
            roadmapLogs world [added, building "s2" lower [], ItemPrSet lower (inRepo 2)]
            change world $ \hub ->
                hub {pulls = Map.insert 2 (pull notApproved) hub.pulls}

            watched <- ranFor 600 world (Shell.main ["chief", "watch"])

            headings watched.out `shouldBe` ["a PR is approved"]
            watched.out `tells` ("chief merge " <> prUrl)

        it "logs what a reply repeats once, and a change once more" $ \world -> do
            onRoadmap world withPr notApproved
            plan world [(400, conflicted)]

            watched <- ranFor 900 world (Shell.main ["chief", "watch"])

            watched.out `shouldBe` []
            seenOf world
                `shouldReturn` map (SeenUnmerged . Cannot . HasObstacle) [NotApproved, Conflicting]

        it "wakes to deploy an item once its PR is merged by hand" $ \world -> do
            onRoadmap world withPr notApproved
            plan world [(100, onPull (MergedAt (PullGen.at 0)))]

            watched <- ranFor 600 world (Shell.main ["chief", "watch"])

            headings watched.out `shouldBe` [itemWaits]
            watched.out `tells` "log it before you deploy"
            (last <$> seenOf world) `shouldReturn` Seen.Merged

        it "parks an item whose PR is closed, and wakes" $ \world -> do
            onRoadmap world withPr ClosedUnmerged

            watched <- ranFor 600 world (Shell.main ["chief", "watch"])

            headings watched.out `shouldBe` [itemWaits]
            watched.out `tells` "its pull request was closed without a merge"
            seenOf world `shouldReturn` [SeenUnmerged Closed]

        it "wakes for a deploy 30 minutes after it was asked for" $ \world -> do
            onRoadmap world (deployDue <> [DeployRequested lower]) notApproved

            (watched, took) <- timedUpTo 2400 world

            (headings watched.out, took) `shouldBe` ([itemWaits], 1800)
            watched.out `tells` "look at the result, never ask again"

        it "prints a ready item every 30 minutes, and never sends it to the user" $ \world -> do
            onRoadmap world [added] notApproved

            prints <- replicateM 4 (timedUpTo 2400 world)

            map snd prints `shouldBe` [0, 1800, 1800, 1800]
            for_ prints $ \(watched, _) -> do
                headings watched.out `shouldBe` [itemWaits]
                filter ("show the user" `Text.isInfixOf`) watched.out `shouldBe` []

        it "prints an item again within the 30 minutes once it stands otherwise" $ \world -> do
            onRoadmap world [added] notApproved
            _ <- timedUpTo 2400 world
            roadmapLogs world (drop 1 deployDue)

            (watched, took) <- timedUpTo 2400 world

            (headings watched.out, took) `shouldBe` ([itemWaits], 0)
            watched.out `tells` "log it before you deploy"

        it "logs that a stacked PR can merge once git tells it holds the lower head" $ \world -> do
            stackedOnMerged world
            modifyIORef' world $ \w ->
                w {mergeBases = [((headSha, Branch (shaText lowerHead)), lowerHead)]}

            watched <- ranFor 600 world (Shell.main ["chief", "watch"])

            watched.out `tells` ("next step: chief merge '" <> prUrl <> "'")
            (last <$> seenOf world) `shouldReturn` SeenUnmerged CanMerge

        it
            "wakes for a stacked PR that git tells lacks the lower head, its engineer gone"
            $ \world -> do
                stackedOnMerged world
                engineerGone world
                modifyIORef' world $ \w ->
                    w {mergeBases = [((headSha, Branch (shaText lowerHead)), headSha)]}

                watched <- ranFor 600 world (Shell.main ["chief", "watch"])

                headings watched.out `shouldBe` [itemWaits]
                watched.out `tells` "its branch lacks the final head of lower"
                seenOf world `shouldReturn` [Seen.Merged, SeenUnmerged lacksLower]

        it
            "says GitHub gives no answer, and logs no merge, while git cannot read the lower head"
            $ \world -> do
                stackedOnMerged world
                modifyIORef' world $ \w -> w {originShas = [headSha]}

                watched <- ranFor 2400 world (Shell.main ["chief", "watch"])

                headings watched.out `shouldBe` ["GitHub gives no answer"]
                watched.err `tells` shaText lowerHead
                seenOf world `shouldReturn` [Seen.Merged]

        it "reads no branch of an item dropped since, nor says that it cannot" $ \world -> do
            stackedOnMerged world
            modifyIORef' world $ \w -> w {originShas = [headSha]}
            chief <- parsedRunId =<< runOf world
            start' <- clockOf world

            (watched, took) <-
                timed world $
                    ranFor 2400 world $
                        during
                            (addUTCTime 95 start')
                            (appendsIn chief (const (map Roadmap (closedAndDropped upper))))
                            (Shell.main ["chief", "watch"])

            (watched.out, took) `shouldBe` ([], 2400)
            filter (shaText lowerHead `Text.isInfixOf`) watched.err
                `shouldSatisfy` ((== 1) . length)

        it "asks GitHub once a tick at most, for the runs' PRs and the items' in turn" $ \world -> do
            _ <- workedOn world
            roadmapLogs world withPr

            _ <- ranFor 300 world (Shell.main ["chief", "watch"])

            readAt <- readsOf world
            gapsBetween readAt `shouldBe` [10, 50, 10, 50, 10, 50, 10, 50, 10]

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
    before' <- clockOf world
    done <- calls
    after' <- clockOf world
    pure (done, diffUTCTime after' before')

-- | 'timed', of one @state chief watch@.
timedWatch :: IORef World -> IO (Ran, NominalDiffTime)
timedWatch world = timed world (state world ["chief", "watch"])

-- | 'timedWatch', ended after so many seconds with nothing to print.
timedUpTo :: NominalDiffTime -> IORef World -> IO (Ran, NominalDiffTime)
timedUpTo limit world =
    timed world (ranFor limit world (Shell.main ["chief", "watch"]))

-- | The time from each of these to the next.
gapsBetween :: [UTCTime] -> [NominalDiffTime]
gapsBetween times = zipWith (flip diffUTCTime) times (drop 1 times)

-- | The disk fails each list of the root runs.
brokenStore :: (Log :> es) => Eff es a -> Eff es a
brokenStore = interceptingLog $ \below -> \case
    Roots -> throwIO (userError "disk I/O error")
    other -> below other

-- | The first line printed starts so.
startsWith :: [Text] -> Text -> Expectation
startsWith out start' = map (Text.take (Text.length start')) (take 1 out) `shouldBe` [start']

-- | An open question, for chief to answer, then for the user. A golden holds the rest.
toAnswer, toShow :: Text
toAnswer =
    "an agent asks a question: if a permission covers it, or it is small and you have proof: chief answer '"
toShow = "an agent asks a question: show the user, then chief seen "

-- | 'handedOver', but the run of @s2@ goes on and has a fixer out: the PR is still in work.
stillFixed :: IORef World -> IO Text
stillFixed world =
    handedOverThen world [] <* editLogIn world otherNotes (appendSpan "ci-fixer")

-- | 'stillFixed', the session of @s2@ at work: a PR held, that wakes nobody.
workedOn :: IORef World -> IO Text
workedOn world =
    stillFixed world
        <* besideChief world [LineageGen.live "s2" (Working "busy")]

{- | An agent at rest from now on, its run, and what a watch prints this many
seconds later. Chief then marks what it printed as seen.
-}
quietAgent :: IORef World -> IO (RunId, NominalDiffTime -> IO [Text])
quietAgent world = do
    sessionExported world
    chief <- startedIn world ["--flow", "fleet"]
    takenOverBy world "s1" Null chief
    inOtherRun world $
        takenOverBy world "s2" Null . runIdText =<< otherRun world
    approverSet world
    restsSince <- clockOf world
    besideChief world [(LineageGen.live "s2" Resting) {since = Just restsSince}]
    modifyIORef' world $ \w -> w {sessions = [(SessionId "s2", Idle)]}
    quiet <- otherRun world
    let watchedAt wait = do
            modifyIORef' world $ \w -> w {clock = addUTCTime wait restsSince}
            ran <- watchedAWhile world
            ran.out <$ when (ran.out /= []) (sawAll world)
    pure (quiet, watchedAt)

-- | 'handedOver', only chief's session and that of @s2@ running, which rests.
rested :: IORef World -> IO Text
rested world =
    handedOver world <* besideChief world [LineageGen.live "s2" Resting]

{- | Chief's roadmap of these events, @s2@ at work on it with no run of its own,
and GitHub's one PR at this stage: no run holds it.
-}
onRoadmap :: IORef World -> [RoadmapEvent] -> Stage -> IO ()
onRoadmap world events stage = do
    _ <- chiefOf world
    approverSet world
    besideChief world [LineageGen.live "s2" (Working "busy")]
    roadmapLogs world events
    change world (\hub -> hub {pulls = Map.singleton 1 (pull stage)})

{- | 'onRoadmap', the one PR approved and of an item built on a lower one that is
merged and done. Origin serves both heads.
-}
stackedOnMerged :: IORef World -> IO ()
stackedOnMerged world = do
    withOrigin world "https://github.com/o/r.git"
    onRoadmap
        world
        (upperOnLower (inRepo 1) <> [endsAtMerge lower, lowerMerged])
        (UpForMerge approvable)
    modifyIORef' world $ \w -> w {originShas = [headSha, lowerHead]}

-- | The item with the one PR leaves the roadmap, as chief may once that is closed.
closedAndDropped :: ItemId -> [RoadmapEvent]
closedAndDropped item = [PrSeen item (inRepo 1) headSha (SeenUnmerged Closed), ItemDropped item]

-- | The session @s2@ is proven dead, and it opened no run.
engineerGone :: IORef World -> IO ()
engineerGone world = do
    besideChief world []
    modifyIORef' world $ \w -> w {sessions = [(SessionId "s2", Dead)]}

-- | A run @s2@ starts for itself.
s2Run :: RunId
s2Run = runId "r2"

-- | An item @s2@ builds with the one PR, then the same merged, its deploy still to come.
withPr, deployDue :: [RoadmapEvent]
withPr = [added, building "s2" lower [], ItemPrSet lower (inRepo 1)]
deployDue = withPr <> [PrSeen lower (inRepo 1) headSha Seen.Merged]

notApproved :: Stage
notApproved = UpForMerge approvable {opinions = []}

itemWaits :: Text
itemWaits = "a roadmap item waits for you"

-- | One of the lines printed holds this.
tells :: [Text] -> Text -> Expectation
tells out part = out `shouldSatisfy` any (part `Text.isInfixOf`)

-- | What chief's log says was seen of the items' PRs, the first first.
seenOf :: IORef World -> IO [Seen]
seenOf world = do
    events <- map (.event) <$> logged world
    pure [seen | Roadmap (PrSeen _ _ _ seen) <- events]

conflicted :: GitHub -> GitHub
conflicted = onOpen (\o -> o {mergeability = Conflicted})

-- | When GitHub was asked, the first first.
readsOf :: IORef World -> IO [UTCTime]
readsOf world = reverse . map fst . (.github.reads) <$> readIORef world

isShown :: Event -> Bool
isShown = \case
    Chief (ItemsShown _) -> True
    _ -> False

-- | This is done each time the sessions are read, so after the runs are.
asSessionsAreRead :: (Sessions :> es) => Eff es () -> Eff es a -> Eff es a
asSessionsAreRead act = interceptingSessions $ \below -> \case
    Live -> act *> below Live
    other -> below other

-- | This is done while GitHub answers each query from this time on.
asGitHubAnswers ::
    (Clock :> es, Gh :> es) => UTCTime -> Eff es () -> Eff es a -> Eff es a
asGitHubAnswers from act = interceptingGh $ \below -> \case
    GraphQlQuery query -> do
        at' <- now
        when (at' >= from) act
        below (GraphQlQuery query)
    other -> below other

-- | The sessions cannot all be read in these stretches, each up to its second time.
unlistedIn ::
    (Clock :> es, Sessions :> es) => [(UTCTime, UTCTime)] -> Eff es a -> Eff es a
unlistedIn stretches = interceptingSessions $ \below -> \case
    Live -> do
        at' <- now
        if any (\(from, until') -> from <= at' && at' < until') stretches
            then pure (Partial "a session file does not read" [])
            else below Live
    other -> below other

-- | Killed as it prints: nobody reads what it says.
unheard :: (Console :> es) => Eff es a -> Eff es a
unheard = interceptingConsole $ \below -> \case
    Out _ -> pure ()
    other -> below other

answersItsOwn :: (Clock :> es, Log :> es) => RunId -> Eff es ()
answersItsOwn asker = appendsIn asker $ \line ->
    [answeredA (QId asker (line - 2))]

answeredA :: QId -> Event
answeredA qid =
    OfQuestion
        (Event.Answered qid (Chose "A") TheUser (UserSaid (verbatim "K2 A")))

{- | At this tick, the root run of this name, or its child run of this one, logs
something. A run that is not there yet begins then, a child's root before it.
-}
type Move = (Natural, Text, Maybe Text, Does)

data Does = Notes | Asks | AsksAndHears
    deriving stock (Show)

genMove :: Gen Move
genMove =
    (,,,)
        <$> Gen.integral (Range.constant 0 40)
        <*> Gen.element ["r1", "r2"]
        <*> Gen.element [Nothing, Just "c1", Just "c2"]
        <*> Gen.frequency [(4, pure Notes), (1, pure Asks), (3, pure AsksAndHears)]

-- | The program, each move made just before the sleep of its tick.
amid :: (Clock :> es, Log :> es) => UTCTime -> [Move] -> Eff es a -> Eff es a
amid start' moves program = foldr duringTick program moves
  where
    gone = SessionId "gone"
    duringTick (tick, root, child, does) =
        during (addUTCTime (10 * fromIntegral tick + 5) start') $ do
            let rootRun = runId root
                childRun' = runId . (root <>) <$> child
            begins gone rootRun (ByUser OwnPr)
            for_
                childRun'
                (\child' -> begins gone child' (ByRole (Parent rootRun Direct) OwnPr minBound))
            let mover = fromMaybe rootRun childRun'
            appendsIn mover (logsAs does . QId mover)

-- | What a move logs, a question of its own under this id.
logsAs :: Does -> QId -> [Event]
logsAs does qid = case does of
    Notes -> [LineageGen.note]
    Asks -> asks
    AsksAndHears -> asks <> [answeredA qid]
  where
    asks = [asksWhich qid Pick Itself, OfQuestion (Forwarded qid TheUser)]

-- | A run starts now, in this session.
begins ::
    (Clock :> es, Log :> es) => SessionId -> RunId -> Principal -> Eff es ()
begins session run' principal = do
    ts <- now
    RunLog.locked run' $ \before' ->
        ( [ (inSession session (lineOf run' seq' event)) {ts}
          | null (foldMap (.events) before')
          , (seq', event) <-
                [ (1, OfEngine (Started LogLines.start {Event.principal = principal}))
                , (2, LineageGen.sessionBy (ByInit Nothing))
                ]
          ]
        , ()
        )

-- | How a watch ends: its code, what it prints and logs as shown, and after how long.
ended ::
    IORef World ->
    (forall es. (Program.Shell es) => Eff es ExitCode) ->
    IO (Int, [Text], [Event], NominalDiffTime)
ended world watch = do
    (watched, took) <- timed world (ranFor 1500 world watch)
    shown <- filter isShown . map (.event) <$> logged world
    pure (watched.code, watched.out <> watched.err, shown, took)

-- | Every root run counts as moved at each tick, though the store stands still.
readingAll :: (Clock :> es, Log :> es) => Eff es a -> Eff es a
readingAll = interceptingLog $ \below -> \case
    LastPosition -> do
        _ <- below LastPosition
        Just . Position . round . (`diffUTCTime` PullGen.at 0) <$> now
    RootsMovedSince _ -> below Roots
    other -> below other
