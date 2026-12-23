-- | A root run with its child runs: the PRs they hold, and who works for them.
module State.Protocol.LineageSpec (spec) where

import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Artifact (Artifact (Url), UrlKind (Pr), parseUri)
import State.Category.Fuel (Fuel (Balanced))
import State.Category.Graph (OpenGraph)
import State.FlowName (ReviewedFlow (Review))
import State.Protocol.Lineage
import State.Run.Ask (Weight (Important))
import State.Run.Event hiding (Resumed, Url)
import State.Run.Event qualified as Event (
    Start (..),
    TaskState (Merged),
    Url (..),
 )
import State.Run.EventGen (
    epicNamed,
    fuelSet,
    lineOf,
    listedOf,
    oneLine,
    run,
    runId,
    start,
 )
import State.Run.Fold (ChildId (..), Open (..), replay)
import State.Run.Observation (
    Observation (..),
    Quiet (..),
    SessionEndReason (EndedByLogout),
    WakeDecision (Woke),
    WakeReason (Silent),
 )
import State.Run.RunGen (
    architectGraph,
    childOf,
    childSpawned,
    flowGraph,
    plainTask,
    refTo,
    roundTask,
    spawnPrompt,
    tenXGraph,
    tenXLog,
 )
import State.Run.Tier (Tier (Useful))
import State.Run.Trigger (StartSource (Resumed), Trigger (..))
import State.Step.Artifact (urlText)
import State.Step.Build (Outcome (DraftDone))
import State.Step.Fan (Outcome (BreakdownDone), engineers)
import State.Step.Ship (Outcome (ReadyDone))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Protocol.Lineage" $ do
    describe "heldPrs" $ do
        it "claims a draft as working, and a published PR as ready" $
            map claims [engineer "c1" (drafted one), engineer "c1" (ready one)]
                `shouldBe` [[(one, PrWorking)], [(one, PrReady)]]

        it "claims a round's PR from its start, ready once the round hands it over" $
            map (claims . onRound "c1" one) [[], ready one]
                `shouldBe` [[(one, PrWorking)], [(one, PrReady)]]

        it "claims a task's PR by where the task stands" $
            [ claims (tenX [TaskMoved (refTo "t1") status] [])
            | status <-
                [ InCi one
                , InReview one
                , Delivered one
                , Event.Merged one
                , Parked "later" (Just one)
                , Parked "later" Nothing
                ]
            ]
                `shouldBe` [ [(one, PrWorking)]
                           , [(one, PrReady)]
                           , [(one, PrReady)]
                           , [(one, PrMerged)]
                           , [(one, PrSetAside)]
                           , []
                           ]

        it "claims an epic's final PR once it is ready, then merged" $
            [ claims (tenX (map (EpicMoved (epicNamed "chief")) moves) [])
            | moves <- [[opens], [opens, Readies one], [opens, Readies one, Merges]]
            ]
                `shouldBe` [[], [(one, PrReady)], [(one, PrMerged)]]

        it
            "claims what a READY and an artifact only name as ready, a voided artifact not at all"
            $ map
                claims
                [ tenX [spawned, saidReady one] []
                , engineer "c1" [artifact]
                , engineer "c1" [artifact, Voided 1 "wrong PR"]
                ]
                `shouldBe` [[(one, PrReady)], [(one, PrReady)], []]

        it
            "takes the run's own claim over its child's, and the newest child's over an older's"
            $ ( claims (tenX [TaskMoved (refTo "t1") (InReview one)] [onRound "c1" one []])
              , claims (tenX [] [engineer "c1" (ready one), onRound "c2" one []])
              )
                `shouldBe` ([(one, PrReady)], [(one, PrWorking)])

        it "keeps a merged PR merged under a later plan's round and its child" $
            claims
                ( tenX
                    [ TaskMoved (refTo "t1") (Event.Merged one)
                    , Overridden (StateName "breakdown") "a new plan"
                    , stepTook
                        (BreakdownDone engineers (listedOf (roundTask "t9" (urlText one) :| [])))
                    , TaskMoved (refTo "t9") (InCi one)
                    ]
                    [onRound "c1" one []]
                )
                `shouldBe` [(one, PrMerged)]

        it "claims the PR of a task whose plan a later one replaced" $
            claims
                ( tenX
                    [ TaskMoved (refTo "t1") (InReview one)
                    , Overridden (StateName "breakdown") "a new plan"
                    , stepTook (BreakdownDone engineers (listedOf (plainTask "t9" [] :| [])))
                    ]
                    []
                )
                `shouldBe` [(one, PrReady)]

        it "sets aside the PR of a parked task's child, read or not" $
            [ claims
                ( tenX
                    [spawned, saidReady one, TaskMoved (refTo "t1") (Parked "later" Nothing)]
                    [child]
                )
            | child <- [engineer "c1" (ready one), Unread (runId "c1")]
            ]
                `shouldBe` [[(one, PrSetAside)], [(one, PrSetAside)]]

        it "holds none for a review run, which only reads its PR" $
            claims (review "c1" one [artifact]) `shouldBe` []

        it "names the child that holds the PR, else the run that tracks it" $
            [ map
                (.holder)
                (heldPrs (rootOf (tenX [TaskMoved (refTo "t1") (InReview one)] children)))
            | children <- [[engineer "c1" (ready one)], [Unread (runId "c1")]]
            ]
                `shouldBe` [[runId "c1"], [run]]

        it "holds each PR once, whatever the case of its URL" . hedgehog $ do
            tracked <- forAll genPr
            status <-
                forAll (Gen.element [InCi tracked, InReview tracked, Event.Merged tracked])
            named <- forAll (Gen.list (Range.linear 0 4) genPr)
            let prs =
                    map
                        (Text.toLower . urlText . fst)
                        ( claims
                            ( tenX
                                [TaskMoved (refTo "t1") status]
                                [ engineer ("c" <> Text.pack (show n)) (ready url)
                                | (n, url) <- zip [1 :: Int ..] named
                                ]
                            )
                        )
            cover 20 "one PR in two spellings" (length (nub (tracked : named)) > length prs)

            prs === nub prs
            assert (all ((`elem` prs) . Text.toLower . urlText) (tracked : named))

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
            "sees a turn since the lead's last arm, a note alone too, and in a run never armed"
            $ map (working . led) [[], [a armed], [a armed, a note]]
                `shouldBe` [[turn], [], [turn]]

        it "sees no turn in another session's line, an observation or a harness restart" $
            map
                (working . led)
                [[a armed, b note], [a armed, a woken], [a armed, a restarted]]
                `shouldBe` [[], [], []]

        it "sees a relay's successor, whose predecessor ends after it began" $
            working (led [b bound, a armed, a sessionEnded]) `shouldBe` [turn]

        it "sees nobody once the session ended, its open spans too, until it is resumed" $
            map
                (working . led)
                [[a fixer, a sessionEnded], [a fixer, a sessionEnded, a restarted, a armed]]
                `shouldBe` [[], [AtWork run (span' 2 "fixer")]]

        it "sees a 10x lead's fixer between its turns" $
            working (tenX [fixer] []) `shouldBe` [AtWork run (span' 4 "fixer")]

        it "sees a child engineer's ci-fixer in the child's run" $
            working (tenX [spawned] [engineer "c1" [spanOf "ci-fixer"]])
                `shouldBe` [ AtWork run (OpenChild (Open (RunChild (runId "c1")) (AgentRole "engineer")))
                           , AtWork (runId "c1") (span' 1 "ci-fixer")
                           ]

        it "sees nobody in a child run that handed back" $
            working (tenX [spawned, saidReady one] [engineer "c1" [spanOf "ci-fixer"]])
                `shouldBe` []

        it "sees an architect's untasked engineer" $
            map
                (.who)
                ( working
                    ( member
                        architectGraph
                        run
                        start {Event.flow = Leads Architect}
                        (fuelSet Balanced : spawnPrompt <> [childSpawned])
                        []
                    )
                )
                `shouldBe` [OpenChild (Open (RunChild (runId "c1")) (AgentRole "engineer"))]

        it "sees a span started in a run over already, and no turn there" $
            working (led [a (Stopped (Stop Blocked "enough")), a fixer])
                `shouldBe` [AtWork run (span' 3 "fixer")]

    describe "unread" $
        it "names each run it cannot read, at any depth, and still counts it at work" $ do
            let root =
                    tenX
                        [spawned]
                        [ Unread (runId "c1")
                        , member (flowGraph EngineerFlow) (runId "c2") start [] [Unread (runId "c3")]
                        ]
            unread (rootOf root) `shouldBe` [runId "c1", runId "c3"]
            map (.run) (working root) `shouldBe` [run]
  where
    claims root = [(pr.url, pr.claim) | pr <- heldPrs (rootOf root)]
    working = atWork . rootOf
    turn = AtWork run Turn
    span' n role = OpenChild (Open (SpanChild (SpanId n)) (AgentRole role))
    opens = Opens (Repo "acme" "api") (Branch "epic/chief")
    spawned = Spawned (childOf "c1" "t1")
    saidReady url =
        HandedBack
            (runId "c1")
            (Just (refTo "t1"))
            (Finished (oneLine (urlText url)) Important)
    artifact =
        ArtifactLogged
            (Url Pr (fromMaybe (error "a uri") (parseUri (urlText one))))
            Nothing
            Nothing
            Set.empty
            Useful
    a = (SessionId "a",)
    b = (SessionId "b",)
    armed = Observed (WakeArmed (Quiet 1800))
    woken = Observed (WakeChecked (Woke Silent) (Quiet 1800))
    sessionEnded = Observed (SessionEnded EndedByLogout Nothing)
    restarted = sessionBy (ByHarness Resumed)
    note = Noted "topic" "text" Set.empty Useful
    fixer = spanOf "fixer"

one :: Event.Url
one = Event.Url "https://github.com/acme/api/pull/1"

-- | One of a few PRs, in either case.
genPr :: Gen Event.Url
genPr = do
    owner <- Gen.element ["acme", "Acme"]
    number <- Gen.element ["1", "2"]
    pure (Event.Url ("https://github.com/" <> owner <> "/api/pull/" <> number))

rootOf :: Member -> Lineage
rootOf = \case
    Read lineage -> lineage
    Unread missing -> error ("not read: " <> show missing)

member :: OpenGraph -> RunId -> Start -> [Event] -> [Member] -> Member
member graph of' from events =
    readFrom
        graph
        (NonEmpty.zipWith (lineOf of') (0 :| [1 ..]) (Started from :| events))

readFrom :: OpenGraph -> NonEmpty Envelope -> [Member] -> Member
readFrom graph logged =
    Read . Lineage logged graph (either (error . show) id (replay graph logged))

engineer :: Text -> [Event] -> Member
engineer name events = member (flowGraph EngineerFlow) (runId name) start events []

onRound :: Text -> Event.Url -> [Event] -> Member
onRound name url events =
    member
        (flowGraph EngineerFlow)
        (runId name)
        start {Event.principal = ByUser (RoundOn url)}
        events
        []

review :: Text -> Event.Url -> [Event] -> Member
review name url events =
    member
        (flowGraph ReviewFlow)
        (runId name)
        start {Event.flow = Reviews Review (ReviewsPr url)}
        events
        []

-- | A 10x at its fan-out with tasks @t1@ and @t2@, then these events: the first is at seq 4.
tenX :: [Event] -> [Member] -> Member
tenX events =
    readFrom tenXGraph (tenXLog (plainTask "t1" [] :| [plainTask "t2" []]) events)

-- | A root engineer session @a@ bound, then these sessions' lines: the first is at seq 2.
led :: [(SessionId, Event)] -> Member
led events =
    readFrom (flowGraph EngineerFlow) (NonEmpty.zipWith by (0 :| [1 ..]) lines') []
  where
    lines' = (first', Started start) :| (first', bound) : events
    first' = SessionId "a"
    by n (session, event) = (lineOf run n event) {session = Just session}

bound :: Event
bound = sessionBy (ByInit Nothing)

sessionBy :: Trigger -> Event
sessionBy trigger =
    SessionStarted (Session (Harness "claude-code") Nothing Nothing trigger Nothing)

spanOf :: Text -> Event
spanOf role =
    SpanStarted
        ( SpanStart
            (AgentRole role)
            (AgentRole role)
            (Harness "claude-code")
            "Fix."
            Nothing
            Nothing
            Nothing
            NoRepo
            Fresh
        )

drafted, ready :: Event.Url -> [Event]
drafted url =
    [ fuelSet Balanced
    , Overridden (StateName "draft") "a test's draft"
    , stepTook (DraftDone (DraftPr url (Branch "main") (Branch "b")))
    ]
ready url =
    [ fuelSet Balanced
    , Overridden (StateName "ready") "a test's PR"
    , stepTook (ReadyDone url)
    ]
