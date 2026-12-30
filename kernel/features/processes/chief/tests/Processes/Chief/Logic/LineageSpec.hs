-- | A root run with its child runs: the PRs they hold, and who works for them.
module Processes.Chief.Logic.LineageSpec (spec) where

import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Graph.Stored.Waiting (Waiting (Ci))
import Engine.Run.Stored.Child (Said (Awaits))
import Engine.Run.Stored.Event (
    EngineEvent (..),
    Note (..),
    RefusalCode (..),
    Session (..),
 )
import Engine.Run.Stored.Event qualified as Event (Start (..))
import Engine.Run.Stored.Span (
    AgentGone (..),
    HandoverReason (Context),
    SpanEnding (NoHandback),
    unreported,
 )
import Engine.Testlib.ChildGen (childOf)
import Facts.Notes.Api (NoteEvent (..))
import Facts.Roadmap.Api (RoadmapEvent (PrSeen))
import Facts.Workgraph.Api (
    EpicMove (..),
    Outcome (BreakdownDone, DraftDone),
    TaskState (..),
    WorkgraphEvent (
        EpicMoved,
        Gone,
        HandedBack,
        Resumed,
        Spawned,
        TaskDropped,
        TaskMoved
    ),
    engineers,
 )
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Chief.Data.Stored.Event (ChiefEvent (ItemsShown))
import Processes.Chief.Logic.Lineage hiding (Past (..))
import Processes.Chief.Testlib.LineageGen (
    at,
    engineer,
    finished,
    holding,
    inSessionOf,
    later,
    leadSession,
    led,
    member,
    note,
    onRound,
    one,
    ready,
    rootOf,
    saidReady,
    sessionBy,
    sessionEnd,
    spawned,
    stopped,
    tenX,
 )
import Processes.Hooks.Data.Stored.Observation (
    Observation (..),
    Quiet (..),
    WakeDecision (Woke),
    WakeReason (Silent),
 )
import Run.Event
import Run.Fold (ChildId (..), Open (..))
import Run.State qualified as State (RunState (run), over)
import Run.Testlib.EventGen (genEvent)
import Run.Testlib.LogLines (fuelSet, inSession, line, lineOf, start)
import Run.Testlib.RunGen (spawnPrompt)
import Run.Testlib.SessionGen (launchIn)
import Run.Testlib.SpanLines (childSpawned, leadSpawn)
import Shared.Stored.Artifact (Artifact (Url), UrlKind (Pr), parseUri)
import Shared.Stored.FlowName (LedFlow (..), ReviewedFlow (Review))
import Shared.Stored.Fuel (Fuel (Balanced))
import Shared.Stored.Id (AgentId (..), SessionId (..), SpanId (..), runIdText)
import Shared.Stored.StepArtifact (
    Branch (..),
    DraftPr (..),
    Repo (..),
    ReviewTarget (..),
    RunFlow (..),
    urlText,
 )
import Shared.Stored.StepArtifact qualified as Event (Url (..))
import Shared.Stored.Tier (Tier (Useful))
import Shared.Stored.Trigger (Trigger (..))
import Shared.Stored.Trigger qualified as Trigger (StartSource (Resumed))
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled (epicNamed, listedOf, oneLine, run, runId)
import Shared.Testlib.TaskFixtures (plainTask, refTo, roundTask)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "Processes.Chief.Logic.Lineage" $ do
    describe "heldPrs" $ do
        it "claims a draft as working, and a published PR as ready" $
            map claims [engineer "c1" (drafted one), engineer "c1" (ready one)]
                `shouldBe` [[(one, PrWorking)], [(one, PrReady)]]

        it "claims a round's PR from its start, ready once the round hands it over" $
            map (claims . onRound "c1" one) [[], ready one]
                `shouldBe` [[(one, PrWorking)], [(one, PrReady)]]

        it "claims a task's PR by where the task stands" $
            map
                (\status -> claims (tenX [t1Moved status] []))
                [ InCi one
                , InReview one
                , Delivered one
                , Merged one
                , Parked "later" (Just one)
                , Parked "later" Nothing
                ]
                `shouldBe` [ [(one, PrWorking)]
                           , [(one, PrReady)]
                           , [(one, PrReady)]
                           , [(one, PrMerged)]
                           , [(one, PrSetAside)]
                           , []
                           ]

        it "claims an epic's final PR once it is ready, then merged" $
            map
                ( \moves -> claims (tenX (map (OfWorkgraph . EpicMoved (epicNamed "chief")) moves) [])
                )
                [[opens], [opens, Readies one], [opens, Readies one, Merges]]
                `shouldBe` [[], [(one, PrReady)], [(one, PrMerged)]]

        it
            "claims what an artifact only names as ready, but a stopped run's as working and a voided one not at all"
            $ map
                (claims . engineer "c1")
                [ [artifact]
                , [artifact, stopped]
                , registered
                , [artifact, OfEngine (Voided 1 "wrong PR")]
                ]
                `shouldBe` [[(one, PrReady)], [(one, PrWorking)], [(one, PrReady)], []]

        it "claims what a READY names as ready, whatever its child registered" $
            map
                (claims . tenX [spawned, saidReady one])
                [[], [engineer "c1" [artifact]]]
                `shouldBe` [[(one, PrReady)], [(one, PrReady)]]

        it "takes a child's own claim over what a newer child only names" $
            heldPrs
                (rootOf (tenX [] [engineer "c1" (drafted one), engineer "c2" registered]))
                `shouldBe` [HeldPr one PrWorking (runId "c1")]

        it
            "takes the run's own claim over its child's, and the newest child's over an older's"
            $ ( claims (tenX [t1Moved (InReview one)] [onRound "c1" one []])
              , claims (tenX [] [engineer "c1" (ready one), onRound "c2" one []])
              )
                `shouldBe` ([(one, PrReady)], [(one, PrWorking)])

        it "keeps a merged PR merged under a later plan's round and its child" $
            claims
                ( tenX
                    [ t1Moved (Merged one)
                    , OfEngine (Overridden (StateName "breakdown") "a new plan")
                    , stepTook
                        (BreakdownDone engineers (listedOf (roundTask "t9" (urlText one) :| [])))
                    , OfWorkgraph (TaskMoved (refTo "t9") (InCi one))
                    ]
                    [onRound "c1" one []]
                )
                `shouldBe` [(one, PrMerged)]

        it "claims the PR of a task whose plan a later one replaced" $
            claims
                ( tenX
                    [ t1Moved (InReview one)
                    , OfEngine (Overridden (StateName "breakdown") "a new plan")
                    , stepTook (BreakdownDone engineers (listedOf (plainTask "t9" [] :| [])))
                    ]
                    []
                )
                `shouldBe` [(one, PrReady)]

        it
            "sets aside the PR of a parked task's child, read or not, whatever the task names"
            $ [ claims
                    ( tenX
                        [spawned, saidReady one, t1Moved (Parked "later" names)]
                        [child]
                    )
              | names <- [Nothing, Just (Event.Url "12")]
              , child <- [engineer "c1" (ready one), Unread (runId "c1")]
              ]
                `shouldBe` replicate 4 [(one, PrSetAside)]

        it "sets aside the PR of a dropped task and of its child, but one merged" $
            [ claims (tenX (events <> [OfWorkgraph (TaskDropped (refTo "t1"))]) children)
            | (events, children) <-
                [ ([spawned, saidReady one], [engineer "c1" (ready one)])
                , ([spawned, saidReady one], [Unread (runId "c1")])
                , ([t1Moved (InReview one)], [])
                , ([t1Moved (Merged one)], [])
                ]
            ]
                `shouldBe` [ [(one, PrSetAside)]
                           , [(one, PrSetAside)]
                           , [(one, PrSetAside)]
                           , [(one, PrMerged)]
                           ]

        it "claims a dropped task's PR as working under another child's round" $
            claims
                ( tenX
                    [t1Moved (InReview one), OfWorkgraph (TaskDropped (refTo "t1"))]
                    [onRound "c2" one []]
                )
                `shouldBe` [(one, PrWorking)]

        it "holds none for a review run, which only reads its PR" $
            claims (review "c1" one [artifact]) `shouldBe` []

        it "names the child that holds the PR, else the run that tracks it" $
            map
                (map (.holder) . heldPrs . rootOf . tenX [t1Moved (InReview one)])
                [[engineer "c1" (ready one)], [Unread (runId "c1")]]
                `shouldBe` [[runId "c1"], [run]]

        it "holds each PR once, whatever the case of its URL" . hedgehog $ do
            tracked <- forAll genPr
            status <-
                forAll (Gen.element [InCi tracked, InReview tracked, Merged tracked])
            named <- forAll (Gen.list (Range.constant 0 4) genPr)
            let prs =
                    map (lowerUrl . fst) . claims . tenX [t1Moved status] $
                        [ engineer ("c" <> tshow n) (ready url)
                        | (n, url) <- zip [1 :: Int ..] named
                        ]
            cover 20 "one PR in two spellings" (length (nub (tracked : named)) > length prs)

            prs === nub prs
            assert (all ((`elem` prs) . lowerUrl) (tracked : named))

    describe "heldAcross" $ do
        it
            "gives a PR to the root that worked or stopped last, not to the newest created"
            $ map
                (map fst . across)
                [ [later 10 (onRound "r1" one []), engineer "r2" (ready one)]
                , [engineer "r1" (ready one), onRound "r2" one (replicate 5 note)]
                ]
                `shouldBe` [[runId "r1"], [runId "r1"]]

        it "claims a PR as working under a live root's round, whichever root moved last" $
            [ across
                [onRound "r1" one events, later 10 (tenX [t1Moved status] [])]
            | (events, status) <-
                [ ([], InReview one)
                , ([stopped], InReview one)
                , (ready one, InReview one)
                , ([], Merged one)
                ]
            ]
                `shouldBe` map
                    (\claim -> [(run, claim)])
                    [PrWorking, PrReady, PrReady, PrMerged]

        it
            "claims a PR a stopped round left as another root as firmly on it does, else as working"
            $ map
                across
                [ [engineer "r1" (ready one), left]
                , [left]
                , [engineer "r1" registered, left]
                ]
                `shouldBe` map
                    (\claim -> [(runId "r2", claim)])
                    [PrReady, PrWorking, PrWorking]

        it "keeps a PR ready that another live root only names" $
            across [engineer "r1" (ready one), later 10 (engineer "r2" [artifact])]
                `shouldBe` [(runId "r1", PrReady)]

        it
            "gives a PR to the root that works on it, not to one that moved later and only names it"
            $ across [onRound "r1" one [], later 10 (engineer "r2" registered)]
                `shouldBe` [(runId "r1", PrWorking)]

        it "keeps a PR merged that any root logged so" $
            across
                [ tenX [t1Moved (Merged one)] []
                , later 10 (onRound "r2" one [])
                ]
                `shouldBe` [(runId "r2", PrMerged)]

        it "answers the same in any order of the roots" . hedgehog $ do
            roots <- forAll (Gen.list (Range.constant 0 4) genHolding)
            let members = zipWith holderOf [1 :: Int ..] roots
            order <- forAll (Gen.shuffle [0 .. length members - 1])
            cover 20 "one PR of two roots" (length (across members) < length members)

            across (map (members !!) order) === across members

        it
            "claims as working a PR a live root works on, or a stopped one left and none handed over"
            . hedgehog
            $ do
                roots <- forAll (Gen.list (Range.constant 0 6) genHolding)
                let prs = map snd . heldAcross . map rootOf $ zipWith holderOf [1 :: Int ..] roots
                    claimed claim = Set.fromList [lowerUrl pr.url | pr <- prs, pr.claim == claim]
                    heldBy which = Set.fromList [lowerUrl url | (holds, url, _) <- roots, which holds]
                    worked = heldBy worksOn
                    left' = heldBy (== StoppedRound)
                    handedOver = heldBy (== AtReady)
                cover 10 "a PR worked on" (not (null worked))
                cover 10 "a PR handed over" (not (null (claimed PrReady)))
                cover
                    2
                    "a PR left and handed over"
                    (not (null (Set.intersection left' handedOver)))

                claimed PrWorking === worked <> Set.difference left' handedOver

    describe "PrClaim" $ do
        it "is associative" . hedgehog $ do
            (x, y, z) <-
                forAll ((,,) <$> Gen.enumBounded <*> Gen.enumBounded <*> Gen.enumBounded)
            (x <> y) <> z === x <> (y <> z :: PrClaim)

        it "stays merged on either side" . hedgehog $ do
            claim <- forAll Gen.enumBounded
            (PrMerged <> claim, claim <> PrMerged) === (PrMerged, PrMerged)

    describe "atWork" $ do
        it
            "sees a turn since the lead's last arm, a note or a launch alone too, and in a run never armed"
            $ map workingBy [[], [a armed], [a armed, a note], [a armed, a launched]]
                `shouldBe` [[Turn], [], [Turn], [Turn]]

        it "sees no turn in another session's line, an observation or a harness restart" $
            map
                workingBy
                [[a armed, b note], [a armed, a woken], [a armed, a restarted]]
                `shouldBe` [[], [], []]

        it "sees a turn in every other line of the lead's session, of any kind"
            . hedgehog
            $ do
                -- Enough of them that a run of the test draws every kind.
                events <- forAll (Gen.list (Range.singleton 30) genEvent)
                [Turn `elem` atWork (armedThen event) | event <- events]
                    === [ case event of
                            Observed _ -> False
                            Chief (ItemsShown _) -> False
                            Roadmap (PrSeen {}) -> False
                            OfEngine (SessionStarted session) -> case session.trigger of
                                ByInit _ -> True
                                ByHarness _ -> False
                            _ -> True
                        | event <- events
                        ]

        it "sees a relay's successor, whose predecessor ends after it began" $
            workingBy [b bound, a armed, a sessionEnd] `shouldBe` [Turn]

        it
            "sees nobody once the session ended, nor a span it left open once it is resumed"
            $ map
                workingBy
                [ [a fixer, a sessionEnd]
                , [a fixer, a sessionEnd, a restarted, a armed]
                , [a fixer, a sessionEnd, a restarted, a fixer, a armed]
                ]
                `shouldBe` [[], [], [span' run 5 "fixer"]]

        it
            "sees no span of a session another one took over from, but its own and a returned one's"
            $ map
                workingBy
                [ [a fixer, b bound, b armed]
                , [b bound, b fixer, b armed]
                , [a fixer, b bound, a bound, a armed]
                ]
                `shouldBe` [[], [span' run 3 "fixer"], [span' run 2 "fixer"]]

        it "sees a 10x lead's fixer between its turns" $
            working (tenX [fixer] []) `shouldBe` [span' run 4 "fixer"]

        it "sees a child engineer's ci-fixer in the child's run" $
            working (tenX [spawned] [engineer "c1" [leadSpawn (AgentRole "ci-fixer")]])
                `shouldBe` [ engineerC1
                           , span' (runId "c1") 1 "ci-fixer"
                           ]

        it "sees nobody in a child run that handed back" $
            working
                (tenX [spawned, saidReady one] [engineer "c1" [leadSpawn (AgentRole "ci-fixer")]])
                `shouldBe` []

        it "sees an architect's untasked engineer" $
            working
                ( member
                    run
                    start {Event.flow = Leads Architect}
                    (fuelSet Balanced : spawnPrompt <> [childSpawned])
                    []
                )
                `shouldBe` [engineerC1]

        it "sees a span started in a run over already, and no turn there" $
            workingBy [a stopped, a fixer]
                `shouldBe` [span' run 3 "fixer"]

    describe "atWorkOn" $ do
        it
            "counts the engineer that holds the PR and its agents, not a sibling's nor the 10x's turn"
            $ workingOn
                ( tenX
                    [spawned, sibling]
                    [holder [leadSpawn (AgentRole "ci-fixer")], engineer "c2" []]
                )
                `shouldBe` [
                               [ engineerC1
                               , span' (runId "c1") 4 "ci-fixer"
                               ]
                           ]

        it "counts any fixer of the root, once the holder handed back" $
            map
                ( workingOn
                    . (\role -> tenX [spawned, saidReady one, leadSpawn (AgentRole role)] [holder []])
                )
                ["ci-fixer", "fixer", "researcher"]
                `shouldBe` [[[span' run 6 "ci-fixer"]], [[span' run 6 "fixer"]], [[]]]

        it
            "counts a fixer of each run between the root and the holder, not of one beside them"
            $ workingOn
                ( tenX
                    [spawned, sibling]
                    [ holding [engineer "c3" (ready one)] (engineer "c1" [fixer])
                    , engineer "c2" [fixer]
                    ]
                )
                `shouldBe` [[span' (runId "c1") 1 "fixer"]]

        it "counts the turn of a root that holds the PR itself until it hands it over" $
            map
                (\events -> workingOn (led run start (map a (events one))))
                [drafted, ready]
                `shouldBe` [[[Turn]], [[]]]

        it "counts an open fixer of a root that handed its PR over, not its researcher" $
            map
                ( \role ->
                    map
                        (not . null)
                        (workingOn (led run start (map a (ready one <> [leadSpawn (AgentRole role)]))))
                )
                ["ci-fixer", "fixer", "researcher"]
                `shouldBe` [[True], [True], [False]]

        it "counts the open researcher of a holder that only drafted the PR" $
            workingOn
                ( tenX
                    [spawned]
                    [engineer "c1" (drafted one <> [leadSpawn (AgentRole "researcher")])]
                )
                `shouldBe` [[engineerC1, span' (runId "c1") 4 "researcher"]]

        it "counts an open fixer of a run below a holder that handed its PR over" $
            workingOn
                ( member
                    run
                    start {Event.flow = Leads Architect}
                    (fuelSet Balanced : spawnPrompt <> [childSpawned, artifact])
                    [engineer "c1" [fixer]]
                )
                `shouldBe` [[span' (runId "c1") 1 "fixer"]]

        it "counts a child recorded as gone no more, but the workers it left open" $
            map
                (workingOn . tenX [spawned, released])
                [[holder []], [holder [leadSpawn (AgentRole "ci-fixer")]]]
                `shouldBe` [[[]], [[span' (runId "c1") 4 "ci-fixer"]]]

        it "counts a child whose sibling alone is recorded as gone" $
            workingOn
                (tenX [spawned, sibling, siblingReleased] [holder [], engineer "c2" []])
                `shouldBe` [[engineerC1]]

        it "counts a child whose agent a handover ended, as a successor comes" $
            map
                (\events -> workingOn (tenX (spawned : events) [holder []]))
                [[handedOn], [released, handedOn]]
                `shouldBe` [[[engineerC1]], [[engineerC1]]]

        it "counts a child again once its lead's log takes the gone back or hears of it" $
            map
                (\event -> workingOn (tenX [spawned, released, event] [holder []]))
                [ OfEngine (Voided 5 "a slip")
                , OfWorkgraph (Resumed (runId "c1") (Just (refTo "t1")))
                , awaits
                ]
                `shouldBe` [[[engineerC1]], [[engineerC1]], [[engineerC1]]]

        it "counts a child gone as long as an agent its lead sent later is open" $
            map
                (\events -> workingOn (tenX (spawned : events) [holder []]))
                [ [released, successor]
                , [released, successor, endOf 6]
                , [successor, released]
                ]
                `shouldBe` [[[engineerC1]], [[]], [[]]]

        it
            "counts a gone child that acts or is refused at the time of the gone or later, not before it"
            $ [ workingOn (tenX [spawned, released] [addedAt n event (holder [])])
              | event <- [note, fixer, bound, refused]
              , n <- [4, 5, 6]
              ]
                `shouldBe` concat (replicate 4 [[[]], [[engineerC1]], [[engineerC1]]])

        it "counts a gone child no more for the end of its agent, logged later" $
            workingOn
                ( tenX
                    [spawned, released]
                    [addedAt 6 agentEnded (holder [])]
                )
                `shouldBe` [[]]

        it "counts a gone child whose log does not read" $
            atWorkOn
                ( rootOf (tenX [spawned, released] [Unread (runId "c1")])
                , HeldPr one PrReady (runId "c1")
                )
                `shouldBe` [engineerC1]

        it "counts a child that waits, and one lost at a restart" $
            map
                (\event -> workingOn (tenX [spawned, event] [holder []]))
                [awaits, OfEngine Restarted]
                `shouldBe` [[[engineerC1]], [[engineerC1]]]

        -- 400 draws keep each case well clear of its cover on any seed.
        modifyMaxSuccess (const 400)
            . it
                "counts a gone child for one more line exactly when it moves its work, binds it or is refused, since"
            . hedgehog
            $ do
                event <-
                    forAll . Gen.choice $
                        genEvent : map pure [bound, fixer, note, refused, agentEnded]
                n <- forAll (Gen.integral (Range.constant 4 7))
                let child = addedAt n event (holder [])
                    moved = movedSince 3 (rootOf child).logged
                    binds = case event of
                        OfEngine (SessionStarted session) -> case session.trigger of
                            ByInit _ -> True
                            ByHarness _ -> False
                        _ -> False
                    isRefused = case event of
                        OfEngine (Refused _) -> True
                        _ -> False
                    since = n >= 5
                cover 20 "it moves its work since" (moved && since)
                cover 5 "it moves its work before" (moved && not since)
                cover 5 "it binds since" (binds && since)
                cover 5 "it is refused since" (isRefused && since)
                cover
                    5
                    "it does none of these since"
                    (not (moved || binds || isRefused) && since)

                atWorkOn
                    ( rootOf (tenX [spawned, released] [child])
                    , HeldPr one PrReady (runId "c1")
                    )
                    === [engineerC1 | since && (moved || binds || isRefused)]

    describe "unreadOn" $
        it "names the runs it cannot read below the PR's holder, not beside it" $
            map
                onEach
                [ tenX
                    [spawned, sibling]
                    [holding [Unread (runId "c3")] (holder []), Unread (runId "c2")]
                , holding [Unread (runId "c1")] (engineer "r1" (ready one))
                ]
                `shouldBe` [[[runId "c3"]], [[runId "c1"]]]

    describe "runsGoingOn" $ do
        it "takes each unfinished run, but a child its own session's over root left" $
            [ goingOn [ran "r" leadSession rootEnd [ran "c" leader childEnd []]]
            | rootEnd <- [Unfinished, Over]
            , leader <- [leadSession, otherSession]
            , childEnd <- [Unfinished, Over]
            ]
                `shouldBe` [ ["r", "c"]
                           , ["r"]
                           , ["r", "c"]
                           , ["r"]
                           , []
                           , []
                           , ["c"]
                           , []
                           ]

        it "leaves a grandchild behind once any run over above it had its session" $
            [ goingOn
                [ ran
                    "r"
                    leadSession
                    rootEnd
                    [ran "c" childLeader Over [ran "g" leader Unfinished []]]
                ]
            | rootEnd <- [Unfinished, Over]
            , childLeader <- [leadSession, otherSession]
            , leader <- [leadSession, otherSession]
            ]
                `shouldBe` [ ["r"]
                           , ["r", "g"]
                           , ["r", "g"]
                           , ["r"]
                           , []
                           , ["g"]
                           , []
                           , []
                           ]

        it "leaves a child behind whose session led the over run before another took it" $
            goingOn
                [ holding
                    [ran "c" leadSession Unfinished []]
                    (led (runId "r") start [b bound, b stopped])
                ]
                `shouldBe` []

        it "says the same of a run given again as a tree of its own" . hedgehog $ do
            root <- rootOf <$> forAll genTree
            again <- forAll (Gen.subsequence (everyRun root))
            let alone = Set.fromList (goingOn [Read root])
                unfinished = [run' | run' <- everyRun root, not (State.over run'.state)]
            cover 5 "a run left behind" (length unfinished > Set.size alone)
            cover 5 "a run going on below one over" $
                or
                    [ nameOf run' `Set.member` alone
                    | above <- everyRun root
                    , State.over above.state
                    , run' <- drop 1 (everyRun above)
                    ]
            Set.fromList (goingOn (map Read (again <> [root]))) === alone

    describe "unread" $
        it "names each run it cannot read, at any depth, and still counts it at work" $ do
            let root =
                    tenX
                        [spawned]
                        [ Unread (runId "c1")
                        , member (runId "c2") start [] [Unread (runId "c3")]
                        ]
            unread (rootOf root) `shouldBe` [runId "c1", runId "c3"]
            working root `shouldBe` [engineerC1]
  where
    goingOn = map nameOf . runsGoingOn . map rootOf
    claims root = [(pr.url, pr.claim) | pr <- heldPrs (rootOf root)]
    across roots = [(root.state.run, pr.claim) | (root, pr) <- heldAcross (map rootOf roots)]
    working = atWork . rootOf
    workingOn = onEachPr atWorkOn
    onEach = onEachPr unreadOn
    onEachPr :: ((Lineage, HeldPr) -> a) -> Member -> [a]
    onEachPr look member' = let root = rootOf member' in map (look . (root,)) (heldPrs root)
    t1Moved = OfWorkgraph . TaskMoved (refTo "t1")
    -- The child run c1 of 'spawned', at work.
    engineerC1 = OpenChild run (Open (RunChild (runId "c1")) (AgentRole "engineer"))
    holder = engineer "c1" . (ready one <>)
    sibling = OfWorkgraph (Spawned (childOf "c2" "t2"))
    workingBy = working . led run start
    -- The event only joins the log: most kinds need a state of their own to fold.
    armedThen event =
        let root = rootOf (led run start [a armed])
         in root {logged = root.logged <> pure (inSession leadSession (line 3 event))}
    span' of' n role = OpenChild of' (Open (SpanChild (SpanId n)) (AgentRole role))
    opens = Opens (Repo "acme" "api") (Branch "epic/chief")
    artifact = artifactOf one
    registered = finishedNaming one
    left = later 10 (onRound "r2" one [stopped])
    a = (leadSession,)
    b = (otherSession,)
    armed = Observed (WakeArmed (Quiet 1800))
    woken = Observed (WakeChecked (Woke Silent) (Quiet 1800))
    bound = sessionBy (ByInit Nothing)
    restarted = sessionBy (ByHarness Trigger.Resumed)
    launched = OfEngine (Launched (launchIn (SessionId "b")))
    fixer = leadSpawn (AgentRole "fixer")
    -- At seq 5, so at 5 seconds, right after 'spawned'.
    released = goneBy "c1" (Released (oneLine "no answer"))
    siblingReleased = goneBy "c2" (Released (oneLine "no answer"))
    handedOn = goneBy "c1" (HandoverBy Context)
    goneBy child = OfWorkgraph . Gone (runId child)
    refused = OfEngine (Refused (Note (RefusalCode "barred") "no" "do"))
    agentEnded = OfEngine (AgentEnded (AgentId "a1"))
    awaits =
        OfWorkgraph
            (HandedBack (runId "c1") (Just (refTo "t1")) (Awaits Ci (oneLine "the PR")))
    successor = leadSpawn (AgentRole "engineer")
    endOf n = OfEngine (SpanEnded (SpanId n) (NoHandback Nothing) unreported Nothing)

{- | One more line of the run, by the session that leads it, this many seconds
from the first. The event only joins the log, so any kind may be added.
-}
addedAt :: Natural -> Event -> Member -> Member
addedAt n event child = Read lineage {logged = lineage.logged <> pure added}
  where
    lineage = rootOf child
    newest = NonEmpty.last lineage.logged
    added =
        (inSession leadSession (lineOf newest.run (newest.seq + 1) event)) {ts = at n}

otherSession :: SessionId
otherSession = SessionId "b"

nameOf :: Lineage -> Text
nameOf lineage = runIdText lineage.state.run

data End = Unfinished | Over
    deriving stock (Bounded, Enum, Eq, Show)

-- | A run that this session alone led, above these.
ran :: Text -> SessionId -> End -> [Member] -> Member
ran name leader end children =
    holding children . inSessionOf leader . led (runId name) start $ case end of
        Unfinished -> []
        Over -> [(leader, stopped)]

-- | A run and up to two levels of runs below it, each led by either session.
genTree :: Gen Member
genTree = go (2 :: Int) "r"
  where
    go depth name = do
        children <-
            if depth == 0
                then pure []
                else do
                    n <- Gen.int (Range.constant 0 2)
                    traverse (go (depth - 1) . (name <>)) (take n ["1", "2"])
        ran name
            <$> Gen.element [leadSession, otherSession]
            <*> Gen.enumBounded
            <*> pure children

-- | One of a few PRs, in either case.
genPr :: Gen Event.Url
genPr = do
    owner <- Gen.element ["acme", "Acme"]
    number <- Gen.element ["1", "2"]
    pure (Event.Url ("https://github.com/" <> owner <> "/api/pull/" <> number))

lowerUrl :: Event.Url -> Text
lowerUrl = Text.toLower . urlText

-- | How a root holds its PR.
data Holds = AtDraft | AtReady | OnRound | StoppedRound | Registered
    deriving stock (Bounded, Enum, Eq, Show)

worksOn :: Holds -> Bool
worksOn = \case
    AtDraft -> True
    OnRound -> True
    AtReady -> False
    StoppedRound -> False
    Registered -> False

{- | How a root holds which PR, and how much later than the others it began: up
to longer than any of them takes, so each may move last.
-}
genHolding :: Gen (Holds, Event.Url, Int)
genHolding = (,,) <$> Gen.enumBounded <*> genPr <*> Gen.int (Range.constant 0 9)

-- | The @n@th root, holding its PR so.
holderOf :: Int -> (Holds, Event.Url, Int) -> Member
holderOf n (holds, url, wait) = later (fromIntegral wait) $ case holds of
    AtDraft -> engineer name (drafted url)
    AtReady -> engineer name (ready url)
    OnRound -> onRound name url []
    StoppedRound -> onRound name url [stopped]
    Registered -> engineer name (finishedNaming url)
  where
    name = "r" <> Text.pack (show n)

-- | A finished run's events that name the PR in an artifact alone.
finishedNaming :: Event.Url -> [Event]
finishedNaming url = [artifactOf url, fuelSet Balanced] <> finished

artifactOf :: Event.Url -> Event
artifactOf url =
    OfNote
        ( ArtifactLogged
            (Url Pr . fromMaybe (error "a uri") . parseUri . urlText $ url)
            Nothing
            Nothing
            Set.empty
            Useful
        )

review :: Text -> Event.Url -> [Event] -> Member
review name url events =
    member
        (runId name)
        start {Event.flow = Reviews Review (ReviewsPr url)}
        events
        []

drafted :: Event.Url -> [Event]
drafted url =
    [ fuelSet Balanced
    , OfEngine (Overridden (StateName "draft") "a test's draft")
    , stepTook (DraftDone (DraftPr url (Branch "main") (Branch "b")))
    ]
