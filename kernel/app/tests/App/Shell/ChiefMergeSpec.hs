-- | @state chief merge@ over the doubles: what is merged, what is not, and what chief is told.
module App.Shell.ChiefMergeSpec (spec) where

import App.Shell qualified as Shell
import App.Testlib.ChiefWorld
import App.Testlib.World
import Data.Aeson (Value (Null))
import Data.Bifunctor (first)
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (unsnoc)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, (:>))
import Facts.Notes.Api (NoteEvent (Noted))
import Facts.Roadmap.Api (
    RoadmapEvent (DeployRequested, ItemDropped, ItemPrSet, PrSeen),
    Seen (SeenUnmerged),
    UnmergedPr (Closed),
 )
import Facts.Roadmap.Api qualified as Seen (Seen (Merged))
import Facts.Roadmap.Testlib.Fixtures (
    added,
    building,
    failed,
    lower,
    needsUser,
    upper,
 )
import Hedgehog (PropertyT, cover, evalIO, forAll, forAllWith, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Chief.Api (
    Block (..),
    Deed,
    Elsewhere (..),
    MergeAuthority (..),
    MergeFacts (Recorded),
    MergeMode (..),
    MergeRecord (..),
    Mergeability (..),
    MergedAs (..),
    OpenFacts (..),
    Opinion (..),
    Outcome (..),
    PullFacts (..),
    RepoFacts (..),
    ReviewVerdict (..),
    Said (..),
    Stage (..),
 )
import Processes.Chief.Api qualified as ChiefEvent (Deed (Merged))
import Processes.Chief.Effects.Sessions (SessionState (..))
import Processes.Chief.Testlib.GithubPulls (GitHub (..))
import Processes.Chief.Testlib.PullGen (
    approvable,
    approval,
    approvedSha,
    approver,
    at,
    blocked,
    check,
    genApprovable,
    mainSha,
    pull,
    repo,
    says,
 )
import Run.Event (
    Envelope (event, seq),
    Event (OfNote),
 )
import Shared.Effects.Clock (Clock, sleep)
import Shared.Effects.Git (DiffShape (..), Reapply (..))
import Shared.Effects.Github (Gh (..))
import Shared.Stored.Id (SessionId (..), runIdText)
import Shared.Stored.MergedTree (Merged (Clean), TreeId (..))
import Shared.Stored.MergedTree qualified as Tree
import Shared.Stored.StepArtifact (
    Branch (..),
    Sha (..),
    Url (..),
    shaText,
 )
import Shared.Testlib.Doubles.Git (Trees (..))
import Shared.Testlib.Doubles.Github (interceptingGh)
import Shared.Testlib.TaskFixtures (plainTask)
import System.Exit (ExitCode (..))
import Test.Hspec (
    Spec,
    before,
    beforeWith,
    describe,
    it,
    shouldBe,
    shouldReturn,
    shouldSatisfy,
 )
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "state chief merge over the doubles" $ before newWorld $ do
    it
        "merges an approved PR whose head is the approved commit"
        $ \world -> do
            approvedAsIs world

            ran <- merge world []

            (ran.code, take 1 ran.out, drop 1 ran.out)
                `shouldBe` (0, ["merged " <> prUrl <> " " <> shaText approvedSha], [])
            isMerged world `shouldReturn` True

    it "merges an approved PR while a check runs that GitHub does not require" $ \world -> do
        approvedAsIs world
        change world (\hub -> hub {facts = hub.facts {required = []}})
        change world (onOpen (\o -> o {checks = [check "check" Unfinished]}))

        mergeOutcome world [] `shouldReturn` (0, True)

    it "prints what the approver wrote at the approval or later" $ \world -> do
        approvedAsIs world
        change world . onOpen $ \o ->
            o
                { said =
                    [ Said (Just approver) (at 200) Nothing ["Ship it"]
                    , Said (Just repo.viewer) (at 201) Nothing ["Yes"]
                    ]
                }

        ran <- merge world []

        (ran.code, ran.out) `shouldSatisfy` \(code, out) -> code == 0 && "> Ship it" `elem` out

    it "is harmless the second time" $ \world -> do
        approvedAsIs world
        first' <- merge world []
        second' <- merge world []
        (first'.code, second'.code, second'.out) `shouldBe` (0, 0, first'.out)

    describe "a PR a run logged as merged" $ do
        it "is merged once GitHub says so too" $ \world -> do
            loggedMerged world
            change world (onPull (MergedAt (at 300)))

            ran <- merge world []

            (ran.code, take 1 ran.out)
                `shouldBe` (0, ["merged " <> prUrl <> " " <> shaText approvedSha])

        for_
            [ ("is open, though approved", 2, id)
            , ("is closed", 2, onPull ClosedUnmerged)
            , ("is not shown", 2, noPullShown)
            , ("is not told", 1, gitHubDown)
            ]
            $ \(name, code, shown) ->
                it ("is neither merged nor called so when it " <> name <> " on GitHub") $ \world -> do
                    loggedMerged world
                    change world shown
                    mergeOutcome world [] `shouldReturn` (code, False)

    -- The world is shared by the property's cases: each runs in copies of it.
    beforeWith approvedHere $ it "merges exactly what watch prints as approved, a changed head once judged" $ \world ->
        hedgehog (evalIO (readIORef world) >>= mergesAsWatched)

    describe "merges nothing" $ do
        for_
            [ ("with a red check", onOpen (blocked [check "ci-ok" Failed]))
            , ("whose required check runs", onOpen (blocked [check "ci-ok" Unfinished]))
            , ("in conflict", onOpen (gitHubSays Conflicted))
            , ("not approved", onOpen (\o -> o {opinions = []}))
            ,
                ( "with changes requested"
                , onOpen changesWanted
                )
            , ("in draft", onPull InDraft)
            , ("closed", onPull ClosedUnmerged)
            , ("into another branch", onPull (BasedOn (Branch "epic/x") OpenThere))
            , ("draft into another branch", onPull (BasedOn (Branch "epic/x") DraftThere))
            , ("over on another branch", onPull (BasedOn (Branch "epic/x") OverThere))
            , ("GitHub does not show", noPullShown)
            ]
            $ \(name, changed') -> it ("of a PR " <> name) $ \world -> do
                approvedAsIs world
                change world changed'
                mergeOutcome world [] `shouldReturn` (2, False)

        it "of a PR GitHub blocks, says why, and does not try" $ \world -> do
            approvedAsIs world
            change world (onOpen (gitHubSays (Barred ByRule)))

            ran <- merge world []

            ran.code `shouldBe` 2
            Text.unlines ran.err
                `shouldSatisfy` \err ->
                    "blocked: a rule of the repository" `Text.isInfixOf` err
                        && not ("gh said" `Text.isInfixOf` err)

        it "when GitHub does not answer" $ \world -> do
            approvedAsIs world
            change world gitHubDown
            mergeOutcome world [] `shouldReturn` (1, False)

        it "of a PR no run handed over" $ \world -> do
            approvedAsIs world
            ran <- state world ["chief", "merge", "https://github.com/o/r/pull/9"]
            ran.code `shouldBe` 2

        for_
            [ ("still works on", [["ci", prUrl]])
            , ("set aside", [["review", prUrl], ["parked", "later", "--pr", prUrl]])
            ]
            $ \(name, moves) -> it ("of an approved PR a run " <> name) $ \world -> do
                approvedAsIs world
                taskMoved world moves

                ran <- merge world []

                merged' <- isMerged world
                (ran.code, merged') `shouldBe` (2, False)
                ran `complainsOf` noRunHoldsIt

        it "of an approved PR while an agent launched on its branch shows no run yet" $ \world -> do
            approvedAsIs world
            launchedOnto world "o/r" "fix/a"
            modifyIORef' world $ \w ->
                w {sessions = (SessionId "s9", AtWork "busy") : w.sessions}
            mergeOutcome world [] `shouldReturn` (2, False)

        it "for a session that is not chief" $ \world -> do
            approvedAsIs world
            exported world "STATE_SESSION" "s2"
            mergeOutcome world [] `shouldReturn` (2, False)

        it "when the change cannot be read" $ \world -> do
            approvedAsIs world
            pushed world
            mergeOutcome world [] `shouldReturn` (1, False)

    describe "a PR nobody approved, with no approver file" $ do
        it "merges at the head GitHub shows, recorded as approved by nobody" $ \world -> do
            unapproved world

            ran <- merge world []

            (ran.code, ran.out)
                `shouldBe` (0, ["merged " <> prUrl <> " " <> shaText newHead])
            deeds world
                `shouldReturn` [ mergedAt
                                    newHead
                                    MergeRecord
                                        { authority = GitHubDecided
                                        , mergedAs = OutsideRoadmap
                                        , mode = WithUser
                                        }
                               ]

        it "is refused when another head was judged" $ \world -> do
            unapproved world
            mergeOutcome world ["--judged", shaText approvedSha, "fine"]
                `shouldReturn` (2, False)

        it "notes the word given for that head, though nothing changed since" $ \world -> do
            unapproved world

            ran <- merge world ["--judged", shaText newHead, "merge 12"]

            ran.code `shouldBe` 0
            notesOf world
                `shouldReturn` [ Text.unwords
                                    [prUrl, "judged at " <> shaText newHead <> ":", "merge 12"]
                               ]

        it "tells what GitHub said when that refuses the merge" $ \world -> do
            unapproved world
            ran <- ranProgram world (idleMerge (Shell.main (mergeCall [])))
            merged' <- isMerged world
            (ran.code, merged') `shouldBe` (1, False)
            ran `complainsOf` "gh said"

        beforeWith (\world -> world <$ unapproved world)
            . it
                "merges exactly when watch prints it as ready and GitHub takes it, never as approved"
            $ \world -> hedgehog $ do
                unapprovedWorld <- evalIO (readIORef world)
                (facts, open) <- forAll genApprovable
                (_, changed) <-
                    forAllWith (show . fst) (Gen.element (("nothing", id) : obstaclesOfPr))
                let given =
                        changed
                            unapprovedWorld
                                { github = onPull (UpForMerge open {opinions = []}) unapprovedWorld.github {facts}
                                }

                watched <- evalIO (newIORef given >>= watchedAWhile)
                merged <- evalIO $ do
                    there <- newIORef given
                    merge there [] *> isMerged there

                cover 15 "merged" merged
                cover 15 "not merged" (not merged)
                filter
                    (\line -> any (`Text.isPrefixOf` line) ["a PR is approved", "nobody is set"])
                    watched.out
                    === []
                let printed = any ("a PR is ready for review" `Text.isPrefixOf`) watched.out
                merged === (printed && any takenByGitHub given.github.pulls)

        for_
            [ ("is blank", \world -> putFile world approverFile "\n")
            , ("names two logins", \world -> putFile world approverFile "ana bob\n")
            , ("is a folder", \world -> putFile world (approverFile <> "/ana") "ana\n")
            ,
                ( "is named by nothing"
                , \world -> modifyIORef' world $ \w -> w {env = Map.delete "STATE_APPROVER_FILE" w.env}
                )
            ]
            $ \(name, broken) -> it ("is refused once that file " <> name) $ \world -> do
                unapproved world
                broken world
                mergeOutcome world [] `shouldReturn` (2, False)

    describe "a head pushed since the approval" $ do
        it "merges at once when it only took main in" $ \world -> do
            pushedAs world (Clean headTree)
            ran <- merge world []
            merged' <- isMerged world
            (ran.code, merged', ran.err) `shouldBe` (0, True, [])

        for_
            [ ("changed", Clean changedTree)
            , ("in conflict with main", Tree.Conflicted changedTree "f\n")
            ]
            $ \(name, tree) -> it ("is asked about when " <> name <> ", then merges once judged") $ \world -> do
                pushedAs world tree
                asked <- merge world []
                unmerged <- isMerged world
                (asked.code, unmerged) `shouldBe` (2, False)
                asked `complainsOf` " f | 1 +"

                judged <- merge world judgement
                again <- merge world judgement

                (judged.code, again.code) `shouldBe` (0, 0)
                notesOf world `shouldReturn` [judgedText]

        it
            "is asked about with each conflict git reports, though the diff may show none"
            $ \world -> do
                pushedAs world (Tree.Conflicted changedTree "gone.txt\n")
                asked <- merge world []
                asked `complainsOf` "gone.txt"

        it "notes no judgement of the very head that was approved" $ \world -> do
            approvedAsIs world
            mergeOutcome world ["--judged", shaText approvedSha, "fine"]
                `shouldReturn` (0, True)
            notesOf world `shouldReturn` []

        it "is refused when another head was judged" $ \world -> do
            pushedAs world (Clean changedTree)
            mergeOutcome world ["--judged", shaText (Sha (Text.replicate 40 "e")), "fine"]
                `shouldReturn` (2, False)

    describe "a PR of chief's roadmap, built on a lower one" $ do
        it
            "waits for the lower one, then merges on the same approval once its branch took that in"
            $ \world -> do
                stackedOnLower world
                early <- merge world []
                unmerged <- isMerged world

                tookLowerIn world
                landed <- mergeOutcome world []

                (early.code, unmerged, landed) `shouldBe` (2, False, (0, True))
                early `complainsOf` "it merges after lower, not merged yet"
                early `complainsOf` "fix: chief watch"

        it
            "is refused while its branch lacks the final head of a lower one merged by hand"
            $ \world -> do
                stackedOnLower world
                roadmapLogs world [lowerMerged]
                modifyIORef' world $ \w ->
                    w
                        { originShas = [approvedSha, lowerHead]
                        , mergeBases = [((approvedSha, Branch (shaText lowerHead)), mainSha)]
                        }

                ran <- merge world []

                merged' <- isMerged world
                (ran.code, merged') `shouldBe` (2, False)
                ran
                    `complainsOf` ("its branch lacks the final head of lower (" <> shaText lowerHead <> ")")
                ran `complainsOf` "fix: merge into its branch, never rebase"

        for_
            [ ("a head cannot be fetched", \w -> w {originShas = [approvedSha]})
            , ("no worktree of its repository stands", \w -> w {origin = Nothing})
            ]
            $ \(name, broken) -> it ("fails, never told to lack the head, when " <> name) $ \world -> do
                stackedOnLower world
                roadmapLogs world [lowerMerged]
                modifyIORef' world broken

                ran <- merge world []

                merged' <- isMerged world
                (ran.code, merged') `shouldBe` (1, False)
                ran `complainsOf` "what its branch holds could not be read"

    it "merges a PR outside chief's roadmap, whatever the roadmap holds" $ \world -> do
        approvedAsIs world
        roadmapLogs world (upperOnLower (inRepo 3))
        mergeOutcome world [] `shouldReturn` (0, True)

    describe "a PR that no run holds" $ do
        it "merges once an item of chief's roadmap has it, logged with that item" $ \world -> do
            unheld world ofLower

            mergeOutcome world [] `shouldReturn` (0, True)
            deeds world
                `shouldReturn` [ mergedAt
                                    approvedSha
                                    MergeRecord
                                        { authority = ApprovedAt approvedSha
                                        , mergedAs = AsItem lower
                                        , mode = WithUser
                                        }
                               ]

        for_
            [ ("a draft", onPull InDraft, "it reads as draft")
            , ("not approved", onOpen (\o -> o {opinions = []}), "it reads as ready")
            , ("red", onOpen (blocked [check "ci-ok" Failed]), "it reads as red")
            ]
            $ \(name, changed', why) -> it ("is refused while it is " <> name) $ \world -> do
                unheld world ofLower
                change world changed'
                refusedFor world [why]

        for_
            [ ("chief, for a step of the user", needsUser, "--user-did \"<answer>\"")
            , ("chief, as failed", failed, "--changed \"<why>\"")
            ,
                ( "its close, though GitHub shows it open again"
                , PrSeen lower (inRepo 1) approvedSha (SeenUnmerged Closed)
                , "--changed \"<why>\""
                )
            ]
            $ \(name, parked, flag) -> it ("is refused while its item is parked by " <> name) $ \world -> do
                unheld world (ofLower <> [parked])
                refusedFor
                    world
                    ["its roadmap item lower is parked", "fix: chief roadmap retry lower " <> flag]

        for_
            [ ("its item was dropped", ofLower <> [ItemDropped lower])
            , ("no item has it", upperOnLower (inRepo 3))
            ]
            $ \(name, events) -> it ("is refused as " <> name) $ \world -> do
                unheld world events
                refusedFor world [noRunHoldsIt]

        it "waits for the lower item, then for its final head" $ \world -> do
            unheld world (upperOnLower (inRepo 1))
            refusedFor world ["it merges after lower, not merged yet"]

            roadmapLogs world [lowerMerged]
            modifyIORef' world $ \w ->
                w
                    { originShas = [approvedSha, lowerHead]
                    , mergeBases = [((approvedSha, Branch (shaText lowerHead)), mainSha)]
                    }
            refusedFor world ["its branch lacks the final head of lower"]

        it "is refused while an agent launched on its branch shows no run yet" $ \world -> do
            unheld world ofLower
            launchedOnto world "o/r" "fix/a"
            modifyIORef' world $ \w -> w {sessions = [(SessionId "s9", AtWork "busy")]}
            refusedFor world ["someone is at work"]

        it "is refused while a run goes on whose child run does not read" $ \world -> do
            unheld world ofLower
            inOtherRun world $ do
                parent <- otherRun world
                _ <- untaskedChild world (runIdText parent)
                editLogIn world "/child" appendUnread
            refusedFor world ["which may have it, does not read"]

        it "is refused while a run that goes on has its branch open as an epic" $ \world -> do
            unheld world ofLower
            run <-
                inRunWith world ["--flow", "10x"] "/other" otherNotes $ \run ->
                    run
                        <$ succeeds
                            world
                            ["epic", "open", "a", "--repo", "o/r", "--branch", "fix/a"]
            refusedFor
                world
                [ "run " <> run <> " is not over and has its branch fix/a open as an epic"
                , "fix: chief watch"
                ]

        it "is refused while a root run that names it does not read, its session dead" $ \world -> do
            unheld world ofLower
            run <- unreadRunOfS2 world $ registersPr world
            sessionsAre world [("s2", Dead)]
            refusedAsUnread world run

        it "is refused while its item's run does not read, revived by a session at work" $ \world -> do
            unheld world ofLowerStarted
            run <- itemRunRevived world
            editLogIn world otherNotes appendUnread
            sessionsAre world [("s2", Dead), ("s3", AtWork "busy")]
            refusedAsUnread world run

        it "is refused while its item's run does not read, its starter at work" $ \world -> do
            unheld world ofLowerStarted
            run <- bySession world "s2" "/work" $ inRunAt world "/other" otherNotes pure
            editLogIn world otherNotes appendUnread
            sessionsAre world [("s2", AtWork "busy")]
            refusedAsUnread world run

        it "is refused while a run that does not read has its branch open as an epic" $ \world -> do
            unheld world ofLower
            run <-
                unreadRunOfS2 world $
                    succeeds world ["epic", "open", "a", "--repo", "o/r", "--branch", "fix/a"]
            refusedAsUnread world run

        it "merges past a root run that does not read, all that led it dead" $ \world -> do
            unheld world ofLower
            _ <-
                unreadRunOfS2 world $
                    takenOverBy world "s3" Null . runIdText =<< otherRun world
            sessionsAre world [("s2", Dead), ("s3", Dead)]
            mergeOutcome world [] `shouldReturn` (0, True)

        for_
            [ ("at work", AtWork "busy", "is at work")
            , ("nobody can tell of", CannotTell "gone", "may be at work: gone")
            , ("that is idle", Idle, "is idle")
            ]
            $ \(name, leading, why) ->
                it ("is refused while its item's run goes on, led by a session " <> name) $ \world -> do
                    unheld world ofLowerStarted
                    run <- itemRunRevived world
                    sessionsAre world [("s2", Dead), ("s3", leading)]
                    refusedFor
                        world
                        [ "run " <> run <> " of its roadmap item lower goes on"
                        , "session s3 leads it and " <> why
                        , "fix: chief merge " <> prUrl
                        , "once run " <> run <> " is over or session s3 has ended"
                        ]

        it "is refused while its item's session is at work on a second run" $ \world -> do
            unheld world ofLowerStarted
            second <- bySession world "s2" "/work" $ do
                inRunAt world "/first" "/first-notes" . const $
                    succeeds world ["stop", "failed", "no access"]
                inRunAt world "/other" otherNotes pure
            sessionsAre world [("s2", AtWork "busy")]
            refusedFor
                world
                [ "run " <> second <> " of its roadmap item lower goes on"
                , "session s2 leads it and is at work"
                , "once run " <> second <> " is over or session s2 has ended"
                ]

        it "merges while its item's run goes on, the session that leads it dead" $ \world -> do
            unheld world ofLowerStarted
            _ <- itemRunRevived world
            sessionsAre world [("s3", Dead)]
            mergeOutcome world [] `shouldReturn` (0, True)

        it "is refused while its item's run goes on, led on after a clear" $ \world -> do
            unheld world ofLowerStarted
            run <- itemRunRevived world
            clearedTo world "s5"
            sessionsAre world [("s2", Dead), ("s3", Dead), ("s5", AtWork "busy")]
            refusedFor
                world
                [ "run " <> run <> " of its roadmap item lower goes on"
                , "session s5 leads it and is at work"
                , "fix: chief merge " <> prUrl
                , "once run " <> run <> " is over or session s5 has ended"
                ]

        it "merges while its item's run goes on, dead before and after a clear" $ \world -> do
            unheld world ofLowerStarted
            _ <- itemRunRevived world
            clearedTo world "s5"
            sessionsAre world [("s3", Dead), ("s5", Dead)]
            mergeOutcome world [] `shouldReturn` (0, True)

        it "merges while its engineer's session is idle and opened no run" $ \world -> do
            unheld world ofLowerStarted
            modifyIORef' world $ \w -> w {sessions = [(SessionId "s2", Idle)]}
            mergeOutcome world [] `shouldReturn` (0, True)

        it "is refused while its item is parked as its starts ran out" $ \world -> do
            let starts = ["one", "two", "three"]
            unheld world (added : [building name lower [] | name <- starts] <> [prOfLower])
            for_ starts $ \name -> do
                exported world "STATE_SESSION" (Text.unpack name)
                inRunAt world ("/" <> Text.unpack name) ("/" <> Text.unpack name <> "-notes")
                    . const
                    $ succeeds world ["stop", "failed", "no access"]
            sessionExported world
            refusedFor
                world
                [ "its roadmap item lower is parked (failed: too many starts ended"
                , "fix: chief roadmap retry lower --changed \"<why>\""
                ]

        it
            "is told as merged once GitHub says so, though the deploy of its item is parked"
            $ \world -> do
                unheld
                    world
                    ( ofLower
                        <> [ PrSeen lower (inRepo 1) approvedSha Seen.Merged
                           , DeployRequested lower
                           , failed
                           ]
                    )
                change world (onPull (MergedAt (at 300)))

                ran <- merge world []

                (ran.code, ran.out)
                    `shouldBe` (0, ["merged " <> prUrl <> " " <> shaText approvedSha])

    describe "a PR whose agent still talks" $ do
        for_
            [ ("an architect whose engineer handed it over", busy, architectOver)
            , ("an architect that registered it, a researcher open", busy, architectItself)
            , ("an engineer that has it ready", busy, readyByEngineer)
            ,
                ( "an engineer that has it ready, its session unreadable"
                , CannotTell "no answer"
                , readyByEngineer
                )
            ]
            $ \(name, is, handsOverIn) -> it ("is approved and merges: " <> name) $ \world -> do
                unheld world []
                handsOverIn world
                sessionsAre world [("s2", is)]

                watched <- watchedAWhile world
                watched.out `shouldSatisfy` elem ("a PR is approved: chief merge " <> prUrl)
                mergeOutcome world [] `shouldReturn` (0, True)

    describe "a PR of an item that a run does hold" $ do
        for_
            [ ("at work on it", \world -> taskMoved world [["ci", prUrl]])
            ,
                ( "having set it aside"
                , \world -> taskMoved world [["review", prUrl], ["parked", "later", "--pr", prUrl]]
                )
            ,
                ( "which another agent started"
                , \world ->
                    inRunWith world ["--child"] "/other" otherNotes . const $
                        registersPr world
                )
            ]
            $ \(name, holds) -> it ("is refused, the run " <> name) $ \world -> do
                unheld world ofLower
                holds world
                refusedFor world [noRunHoldsIt]

    describe "logs why the merge was right" $ do
        for_
            [ ("with the user", const (pure WithUser))
            , ("in the autonomous mode", fmap Autonomous . autonomousOn)
            ]
            $ \(name, modeOf) -> do
                it ("an item's, at another head than the approved one, " <> name) $ \world -> do
                    stackedOnLower world
                    tookLowerIn world
                    mode <- modeOf world

                    ran <- merge world []

                    ran.code `shouldBe` 0
                    deeds world
                        `shouldReturn` [ mergedAt
                                            newHead
                                            MergeRecord {authority = ApprovedAt approvedSha, mergedAs = AsItem upper, mode}
                                       ]

                it ("one's outside the roadmap, " <> name) $ \world -> do
                    approvedAsIs world
                    roadmapLogs world (upperOnLower (inRepo 3))
                    mode <- modeOf world

                    ran <- merge world []

                    ran.code `shouldBe` 0
                    deeds world
                        `shouldReturn` [ mergedAt
                                            approvedSha
                                            MergeRecord
                                                { authority = ApprovedAt approvedSha
                                                , mergedAs = OutsideRoadmap
                                                , mode
                                                }
                                       ]

    describe "refuses one outside the roadmap in the autonomous mode too" $ do
        for_
            [ ("a required check failed", onOpen (blocked [check "ci-ok" Failed]), "ci-ok")
            , ("it conflicts with main", onOpen (gitHubSays Conflicted), "conflict")
            , ("nobody approved it", onOpen (\o -> o {opinions = []}), "approv")
            ]
            $ \(name, changed', why) -> it ("where " <> name) $ \world -> do
                approvedAsIs world
                roadmapLogs world (upperOnLower (inRepo 3))
                change world changed'
                withUser <- newIORef =<< readIORef world
                _ <- autonomousOn world

                ran <- merge world []

                merged' <- isMerged world
                (ran.code, merged') `shouldBe` (2, False)
                ran `complainsOf` why
                asUser <- merge withUser []
                ran.err `shouldBe` asUser.err

    describe "names as the way on a command of chief's own program" $ do
        for_
            [
                ( "after a refusal"
                , "chief watch"
                , \world -> approvedAsIs world *> change world (onPull InDraft)
                )
            ,
                ( "after an outage"
                , "chief merge " <> prUrl
                , \world -> approvedAsIs world *> change world gitHubDown
                )
            ,
                ( "to judge a change"
                , Text.unwords ["chief merge", prUrl, "--judged", shaText newHead]
                , \world -> pushedAs world (Clean changedTree)
                )
            ]
            $ \(name, command, given) -> it name $ \world -> do
                given world
                ran <- merge world []
                ran.err `shouldSatisfy` any (Text.isPrefixOf ("fix: " <> command))

    describe "a merge GitHub does not confirm" $ do
        for_
            [ ("whose head moved after the read", id)
            , ("that merged at another head", onPull (MergedAt (at 300)))
            ]
            $ \(name, meanwhile) -> it ("fails, one " <> name) $ \world -> do
                approvedAsIs world
                plan world [(1, meanwhile . onHead newHead)]
                code <- inWorld world (slowMerge (Shell.main (mergeCall [])))
                code `shouldBe` ExitFailure 1

        it "is refused, with what GitHub reads now, once that is no longer approved" $ \world -> do
            approvedAsIs world
            plan world [(1, onOpen (gitHubSays (Barred BehindMain)))]

            ran <- ranProgram world (slowMerge (Shell.main (mergeCall [])))

            merged' <- isMerged world
            (ran.code, merged') `shouldBe` (2, False)
            ran `complainsOf` "blocked: behind main"

        it "is to be tried once more, then shown to the user, while still approved" $ \world -> do
            approvedAsIs world
            ran <- ranProgram world (idleMerge (Shell.main (mergeCall [])))
            ran.code `shouldBe` 1
            for_ ["once more", "show the user"] $ \advice ->
                ran `complainsOf` advice

        it "leaves the note that chief judged the change, logged before it" $ \world -> do
            pushedAs world (Clean changedTree)
            code <-
                inWorld world (idleMerge (Shell.main (mergeCall judgement)))
            noted <- notesOf world
            (code, noted) `shouldBe` (ExitFailure 1, [judgedText])

-- | 'approvedAsIs', in a worktree of the PR's repository.
approvedHere :: IORef World -> IO (IORef World)
approvedHere world =
    world <$ (withOrigin world "https://github.com/o/r.git" *> approvedAsIs world)

-- | Whatever GitHub, the sessions and git tell, in this world of an approved PR.
mergesAsWatched :: World -> PropertyT IO ()
mergesAsWatched approvedWorld = do
    (facts, open) <- forAll genApprovable
    inTheWay <-
        forAllWith
            (show . map fst)
            (Gen.list (Range.linear 0 2) (Gen.element obstacles))
    (_, changed, headed) <-
        forAllWith (\(name, _, _) -> show name) (Gen.element heads)
    judged <- forAll Gen.bool
    let github = onPull (UpForMerge open) approvedWorld.github {facts}
        given = foldr snd (headed approvedWorld {github}) inTheWay
        head' = foldMap (shaText . (.head)) (Map.lookup 1 given.github.pulls)
        judgement' = if judged then ["--judged", head', "fine"] else []

    watched <- evalIO (newIORef given >>= watchedAWhile)
    merged <- evalIO $ do
        world <- newIORef given
        merge world judgement' *> isMerged world

    let approved = "a PR is approved: chief merge " <> prUrl `elem` watched.out
    cover 15 "merged" merged
    cover 5 "approved, not judged" (approved && not merged)
    cover 15 "not approved" (not approved)
    merged === (approved && (judged || not changed))

-- | 'handedOver', on a machine with no approver file, and the PR with a head nobody approved.
unapproved :: IORef World -> IO ()
unapproved world = do
    _ <- handedOver world
    removeFile world approverFile
    change world (onHead newHead . onOpen (\o -> o {opinions = []}))

takenByGitHub :: PullFacts -> Bool
takenByGitHub given = case given.stage of
    UpForMerge open -> open.mergeability == Mergeable
    MergedAt _ -> False
    ClosedUnmerged -> False
    BasedOn _ _ -> False
    InDraft -> False

-- | 'handedOver', the PR's head being the very commit approved.
approvedAsIs :: IORef World -> IO ()
approvedAsIs world = handedOver world *> change world (onHead approvedSha)

-- | Chief's roadmap of these events, in a worktree of the approved PR's repository, and no run that holds it.
unheld :: IORef World -> [RoadmapEvent] -> IO ()
unheld world events = do
    withOrigin world "https://github.com/o/r.git"
    _ <- chiefOf world
    approverSet world
    change
        world
        (\hub -> hub {pulls = Map.singleton 1 (pull (UpForMerge approvable))})
    change world (onHead approvedSha)
    modifyIORef' world $ \w ->
        w {graphql = [shownPr (inRepo 1) (Branch "fix/a") "OPEN" "o/r"]}
    roadmapLogs world events

-- | The lower item, with the PR.
ofLower :: [RoadmapEvent]
ofLower = [added, prOfLower]

-- | 'ofLower', session @s2@ having started the item.
ofLowerStarted :: [RoadmapEvent]
ofLowerStarted = [added, building "s2" lower [], prOfLower]

prOfLower :: RoadmapEvent
prOfLower = ItemPrSet lower (inRepo 1)

-- | A root run that session @s2@, now idle, leads and that did this, its log not read any more: its id.
unreadRunOfS2 :: IORef World -> IO () -> IO Text
unreadRunOfS2 world calls = do
    run <- bySession world "s2" "/work" . inRunAt world "/other" otherNotes $ \run ->
        run <$ (takenOverBy world "s2" Null run *> calls)
    editLogIn world otherNotes appendUnread
    modifyIORef' world $ \w -> w {sessions = [(SessionId "s2", Idle)]}
    pure run

-- | The run session @s2@ started for the item, which session @s3@ leads now: its id.
itemRunRevived :: IORef World -> IO Text
itemRunRevived world =
    bySession world "s2" "/work" . inRunAt world "/other" otherNotes $ \run ->
        run <$ takenOverBy world "s3" Null run

busy :: SessionState
busy = AtWork "busy"

-- | An architect of session @s2@ registered the PR, and its child engineer handed it over and back.
architectOver :: IORef World -> IO ()
architectOver world = leadBy "architect" world $ \architect -> do
    registersPr world
    _ <- untaskedChild world architect
    handsOver world

-- | An architect of session @s2@ registered the PR itself, a researcher of its still open.
architectItself :: IORef World -> IO ()
architectItself world = do
    leadBy "architect" world . const $ registersPr world
    editLogIn world otherNotes (appendSpan "researcher")

-- | An engineer of session @s2@ has the PR ready and goes on.
readyByEngineer :: IORef World -> IO ()
readyByEngineer world = leadBy "engineer" world . const $ readied world

-- | These calls in a root run of this flow that session @s2@ leads.
leadBy :: Text -> IORef World -> (Text -> IO ()) -> IO ()
leadBy flow world calls =
    bySession world "s2" "/work"
        . inRunWith world ["--flow", flow] "/other" otherNotes
        $ \run ->
            takenOverBy world "s2" Null run *> calls run

sessionsAre :: IORef World -> [(Text, SessionState)] -> IO ()
sessionsAre world states =
    modifyIORef' world $ \w -> w {sessions = map (first SessionId) states}

-- | A merge now is refused as this run does not read.
refusedAsUnread :: IORef World -> Text -> IO ()
refusedAsUnread world run =
    refusedFor
        world
        [ "run " <> run <> ", which may have it, does not read"
        , "fix: state dump " <> run
        ]

-- | A merge now is refused, saying each of these, and merges nothing.
refusedFor :: IORef World -> [Text] -> IO ()
refusedFor world said = do
    ran <- merge world []
    merged' <- isMerged world
    (ran.code, merged') `shouldBe` (2, False)
    for_ said (ran `complainsOf`)

noRunHoldsIt :: Text
noRunHoldsIt = "no run holds it handed over"

-- | 'approvedHere', the PR being the upper item's, built on the open one of the lower item.
stackedOnLower :: IORef World -> IO ()
stackedOnLower world = approvedHere world *> roadmapLogs world (upperOnLower (inRepo 1))

-- | The lower item merged, and the upper one's branch took its final head in: a new head.
tookLowerIn :: IORef World -> IO ()
tookLowerIn world = do
    roadmapLogs world [lowerMerged]
    modifyIORef' world $ \w ->
        let tookIn = pushedOnto (Clean headTree) w
         in tookIn
                { originShas = lowerHead : tookIn.originShas
                , mergeBases = [((newHead, Branch (shaText lowerHead)), lowerHead)]
                }

-- | The user turned the autonomous mode on in chief's run: the seq of its line.
autonomousOn :: IORef World -> IO Natural
autonomousOn world = do
    chiefLogs world [autonomousMode]
    maybe (fail "chief's run is empty") (pure . (.seq) . snd) . unsnoc
        =<< logged world

-- | The PR merged at this head, and what chief tells of why.
mergedAt :: Sha -> MergeRecord -> Deed
mergedAt head' = ChiefEvent.Merged (Url prUrl) head' . Recorded

-- | 'approvedAsIs', a 10x having logged the PR as merged by its task.
loggedMerged :: IORef World -> IO ()
loggedMerged world = approvedAsIs world *> taskMoved world [["merged", prUrl]]

-- | A 10x's task moves so, after all before it.
taskMoved :: IORef World -> [[Text]] -> IO ()
taskMoved world moves = do
    later world 10
    atWorktree world "/ten"
    _ <- tenXAtFanOutBy world ["--notes", "/ten-notes"] [plainTask "t1" []]
    for_ moves $ \move -> called world (["record", "task", "t1"] <> move)

merge :: IORef World -> [Text] -> IO Ran
merge world = state world . mergeCall

-- | The merge of the PR, with any more arguments.
mergeCall :: [Text] -> [Text]
mergeCall more = ["chief", "merge", prUrl] <> more

gitHubDown :: GitHub -> GitHub
gitHubDown hub = hub {down = Just "HTTP 502"}

noPullShown :: GitHub -> GitHub
noPullShown hub = hub {pulls = Map.empty}

-- | GitHub's own word on whether it merges the PR is this.
gitHubSays :: Mergeability -> OpenFacts -> OpenFacts
gitHubSays mergeability o = o {mergeability}

-- | The approver asks for changes.
changesWanted :: OpenFacts -> OpenFacts
changesWanted o = o {opinions = [approval {verdict = WantsChanges}]}

-- | The exit code, and whether the PR is merged after.
mergeOutcome :: IORef World -> [Text] -> IO (Int, Bool)
mergeOutcome world more = do
    ran <- merge world more
    (ran.code,) <$> isMerged world

isMerged :: IORef World -> IO Bool
isMerged world =
    any ((\case MergedAt _ -> True; _ -> False) . (.stage)) . (.github.pulls)
        <$> readIORef world

-- | The approved PR with a new head, which git here tells nothing of.
pushed :: IORef World -> IO ()
pushed world = change world (onHead newHead)

-- | 'pushed', in a worktree whose git merges main into the approved commit so.
pushedAs :: IORef World -> Merged -> IO ()
pushedAs world tree = do
    _ <- approvedHere world
    modifyIORef' world (pushedOnto tree)

-- | A new head, and what git makes of main merged into the approved commit.
pushedOnto :: Merged -> World -> World
pushedOnto tree w =
    w
        { github = onHead newHead w.github
        , originShas = [approvedSha, newHead, mainSha]
        , trees =
            Trees
                { merged =
                    [(Reapply {approved = approvedSha, head = newHead, main = mainSha}, tree)]
                , ofCommits = [(newHead, headTree)]
                , diffs =
                    [ ((shape, changedTree, newHead), text)
                    | (shape, text) <- [(Patch, "+new\n"), (Stat, " f | 1 +\n")]
                    ]
                }
        }

-- | What may stand in the way of a merge, each on its own.
obstacles :: [(Text, World -> World)]
obstacles =
    ( "another approver"
    , \w -> w {env = Map.insert "STATE_APPROVER_FILE" "/etc/steps.json" w.env}
    )
        : obstaclesOfPr

-- | The 'obstacles' that leave the approver as it is.
obstaclesOfPr :: [(Text, World -> World)]
obstaclesOfPr =
    [ ("draft", hub (onPull InDraft))
    , ("closed", hub (onPull ClosedUnmerged))
    , ("other base", hub (onPull (BasedOn (Branch "epic/x") OpenThere)))
    , ("not shown", hub noPullShown)
    , ("GitHub down", hub gitHubDown)
    , ("red", open (\o -> blocked (check "ci-ok" Failed : o.checks) o))
    , ("running", open (blocked [check "ci-ok" Unfinished]))
    , ("check missing", open (blocked []))
    , ("conflict", open (gitHubSays Conflicted))
    , ("comment", open (\o -> o {said = says approver 400 : o.said}))
    ,
        ( "changes requested"
        , open changesWanted
        )
    , ("no approval", open (\o -> o {opinions = []}))
    , ("base changed", open (\o -> o {baseChanged = Just (at 400)}))
    , ("behind main", open (gitHubSays (Barred BehindMain)))
    , ("busy session", session (AtWork "busy"))
    , ("unreadable session", session (CannotTell "gone"))
    ]
  where
    hub f w = w {github = f w.github}
    open = hub . onOpen
    session is w = w {sessions = [(SessionId "s2", is)]}

-- | The head since the approval: whether it needs a judgement, and the world that has it.
heads :: [(Text, Bool, World -> World)]
heads =
    [ ("as approved", False, id)
    , ("took main in", False, pushedOnto (Clean headTree))
    , ("changed", True, pushedOnto (Clean changedTree))
    , ("in conflict", True, pushedOnto (Tree.Conflicted changedTree "f\n"))
    ]

newHead :: Sha
newHead = Sha (Text.replicate 40 "d")

headTree :: TreeId
headTree = TreeId "b2"

-- | A tree that is not the new head's: the change differs from the approved one.
changedTree :: TreeId
changedTree = TreeId "a1"

judgement :: [Text]
judgement = ["--judged", shaText newHead, "only a typo"]

notesOf :: IORef World -> IO [Text]
notesOf world =
    (\events -> [text | OfNote (Noted "chief-merge" text _ _) <- map (.event) events])
        <$> logged world

judgedText :: Text
judgedText =
    Text.unwords
        [ prUrl
        , "approved at " <> shaText approvedSha
        , "judged at " <> shaText newHead <> ":"
        , "only a typo"
        ]

-- | The merge comes a second after the read before it.
slowMerge :: (Clock :> es, Gh :> es) => Eff es a -> Eff es a
slowMerge = interceptingGh $ \below -> \case
    PrMerge url sha -> sleep 1 *> below (PrMerge url sha)
    other -> below other

-- | gh does nothing and says it is done.
idleMerge :: (Gh :> es) => Eff es a -> Eff es a
idleMerge = interceptingGh $ \below -> \case
    PrMerge _ _ -> pure "gh pr merge said nothing: ExitSuccess"
    other -> below other
