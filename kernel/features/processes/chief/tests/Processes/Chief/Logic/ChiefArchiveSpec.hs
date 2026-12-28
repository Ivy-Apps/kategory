-- | When chief may end an agent's session, and which worktrees it then unlocks.
module Processes.Chief.Logic.ChiefArchiveSpec (spec) where

import Data.Aeson (Value (..), decodeStrictText, object, (.=))
import Data.Aeson.Types (Pair)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (isRight)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (AgentRole (..))
import Engine.Graph.Step (StateName (..))
import Engine.Run.Stored.Child (
    Stop (..),
    StopCause (..),
    StopReason (..),
 )
import Engine.Run.Stored.Event (AgentLaunch, EngineEvent (..), Session (..))
import Engine.Run.Stored.Event qualified as AgentLaunch (AgentLaunch (..))
import Engine.Run.Stored.Event qualified as Event (Start (..))
import Engine.Run.Stored.Span (
    Harness (..),
 )
import Facts.Questions.Data.Derived.Pending (Waits (..))
import Facts.Questions.Data.Stored.Asking (Asker (..))
import Facts.Questions.Data.Stored.Question (Kind (Pick), Question (..))
import Facts.Workgraph.Api (WorkgraphEvent (..))
import Facts.Workgraph.Data.Stored.TaskState (TaskState (..))
import Hedgehog (Gen, annotateShow, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Chief.Logic.ChiefArchive
import Processes.Chief.Logic.Lineage (
    HeldPr (..),
    Lineage (..),
    Member (..),
    PrClaim (PrReady),
 )
import Processes.Chief.Testlib.LineageGen
import Processes.Handover.Data.Stored.SelfResume (
    Launch (..),
    SelfResume (SuccessorLaunched),
    Successor (..),
 )
import Processes.Hooks.Data.Stored.Observation (
    Observation (WakeArmed),
    Quiet (..),
 )
import Run.Event
import Run.Lifecycle (Standing (..))
import Run.Testlib.EventGen (asksAt)
import Run.Testlib.LogLines (fuelSet, inSession, start)
import Run.Testlib.RunGen (childLead, spawnPrompt)
import Run.Testlib.SessionGen (launchIn)
import Run.Testlib.SpanLines (childSpawned, leadSpawn)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.FlowName (FlowName (..), LedFlow (..))
import Shared.Stored.Fuel (Fuel (Balanced))
import Shared.Stored.Id (RunId, SessionId (..))
import Shared.Stored.QId (QId (..))
import Shared.Stored.StepArtifact (
    RunFlow (..),
    Sha (..),
 )
import Shared.Stored.StepArtifact qualified as Event (Url (..))
import Shared.Stored.Trigger (Trigger (..))
import Shared.Testlib.Spelled (absolutePath, oneLine, run, runId, titled)
import Shared.Testlib.TaskFixtures (refTo, sha)
import Shared.Testlib.TextGen (genText)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Chief.Logic.ChiefArchive" $ do
    describe "target" $ do
        it
            "takes a run that is over, finished or stopped, and an architect that goes on"
            $ map
                refusedTarget
                [finishedEngineer [], stoppedEngineer [], architect [], architect [stopped]]
                `shouldBe` [Nothing, Nothing, Nothing, Nothing]

        it "refuses a run that goes on, also once it is reopened after a stop" $
            map (refusedTarget . inLead . engineer "e1") [[bind], [bind, stopped, reopened]]
                `shouldBe` replicate 2 (Just (GoesOn (runId "e1") EngineerFlow))

        it "refuses a run whose log names no session" $
            refusedTarget unboundEngineer `shouldBe` Just (NoSession (runId "e1"))

        it "takes the session that started a run none bound" $
            (sessionOf . scopeIn . alone . inLead) unboundEngineer `shouldBe` leadSession

        it "refuses a run chief's own session leads" $
            refusedTarget (inSessionOf chief (finishedEngineer []))
                `shouldBe` Just (ChiefsOwn (runId "e1"))

        it "refuses a run handed to a successor until a session takes it over" $
            map (refusedTarget . architect) [[handover], [handover, bind]]
                `shouldBe` [Just (HandingOver (runId "a1")), Nothing]

    describe "endedTarget" $
        it "refuses once another session leads the run, over or not" $
            map
                (either Just (const Nothing) . endedTarget leadSession chief . rootOf)
                [ finishedEngineer []
                , inSessionOf other (finishedEngineer [])
                , inSessionOf other (engineer "e1" [bind])
                ]
                `shouldBe` [ Nothing
                           , Just (TakenOver (runId "e1") leadSession other)
                           , Just (TakenOver (runId "e1") leadSession other)
                           ]

    describe "gate" $ do
        it "passes only with nothing open, unread or unsafe, and names all that is"
            . hedgehog
            $ do
                bads <- forAll (Set.fromList <$> Gen.list (Range.constant 0 4) Gen.enumBounded)
                settled <- forAll (Gen.element [PrMerged sha, PrClosed])
                handed <- forAll (Gen.element [settled, PrOpen, PrUnknown "offline"])
                ending <- forAll (Gen.element [finished, [stopped]])
                cover 20 "stopped runs" (ending == [stopped])
                cover 30 "a PR handed over and not settled" (handed /= settled)
                cover 5 "nothing bad" (Set.null bads)
                cover 20 "several bad" (Set.size bads > 1)
                for_ [minBound .. maxBound] $ \bad ->
                    cover 5 (fromString (show bad)) (bad `Set.member` bads)
                let result = gateOf (worldOf settled handed ending bads)
                annotateShow result
                either (Set.fromList . map badOf . toList) (const Set.empty) result
                    === Set.map Just bads

        it "gives any worker a text that refuses while the session lives" . hedgehog $ do
            worker <- forAll (Gen.element (Nothing : map Just [minBound .. maxBound]))
            cover 10 "nobody at work" (isNothing worker)
            for_ [minBound .. maxBound] $ \one' ->
                cover 5 (fromString (show one')) (worker == Just one')
            let refused = Map.lookup "refuse_if_live" (jsonOf (alone (architect (atWorkBy worker))))
            annotateShow refused
            fmap (/= Null) refused === Just (isJust worker)

        it
            "tells the wrapper the session, whether what its text asks still counts and who is at work"
            $ do
                jsonOf (alone (finishedEngineer []))
                    `shouldBe` Map.fromList
                        [ ("session", "a")
                        , ("harness", "claude-code")
                        , ("transcript", "/t/a.jsonl")
                        , ("unfinished", Bool False)
                        , ("refuse_if_live", Null)
                        ]
                Map.lookup "unfinished" (jsonOf (alone (stoppedEngineer [])))
                    `shouldBe` Just (Bool True)
                jsonOf (alone (architect (atWorkBy (Just InTurn))))
                    `shouldBe` Map.fromList
                        [ ("session", "a")
                        , ("harness", "claude-code")
                        , ("transcript", "/t/a.jsonl")
                        , ("unfinished", Bool True)
                        ,
                            ( "refuse_if_live"
                            , "still at work: run a1 is in its turn: wait until the turn ends. Then archive again, or ask the user to end the session by hand"
                            )
                        ]

        it "counts what the session asks in its text until its PR is merged or closed" $
            [ Map.lookup
                "unfinished"
                (jsonOf (alone (finishedEngineer (ready one))) {prs = const state})
            | state <- [PrOpen, PrUnknown "offline", PrMerged sha, PrClosed]
            ]
                `shouldBe` map (Just . Bool) [True, True, False, False]

        it
            "refuses the open PR of a child run on its own, and of an architect that goes on"
            $ [ refusals (gateOf (alone root) {prs = const PrOpen})
              | let child = inLead (engineerFrom childLead "c1" (bind : ready one <> finished))
              , root <- [child, holding [child] (architect [])]
              ]
                `shouldBe` replicate 2 [OpenPr (HeldPr one PrReady (runId "c1"))]

        it "refuses each fact that was not gathered" $
            refusals (gate (scopeIn (alone (finishedEngineer (ready one)))) [] Map.empty)
                `shouldBe` [ UnknownPr (HeldPr one PrReady (runId "e1")) "it was not asked about"
                           , UnsafePlace workDir (CannotCheck "it was not checked")
                           ]

        it "leaves out a run another session leads since" $
            gateOf
                (alone (finishedEngineer []))
                    { bound = [inSessionOf other (engineer "e2" [bind])]
                    }
                `shouldSatisfy` isRight

        it "allows no remote only for a 10x root's own run directory, a main checkout" $
            [ refusals (gateOf (alone root) {work = const (NoRemote checkout)})
            | root <- [finishedTenX [] [], finishedEngineer []]
            , checkout <- [MainCheckout, LinkedWorktree]
            ]
                `shouldBe` ([] : replicate 3 [UnsafePlace workDir NowhereToPush])

        it "names the session's transcript as its runs last name it" $
            map
                (Map.lookup "transcript" . jsonOf . alone . finishedEngineer)
                [[], [begunIn "/work"], [transcribedTo "/t/b.jsonl", begunIn "/work"]]
                `shouldBe` map Just ["/t/a.jsonl", "/t/a.jsonl", "/t/b.jsonl"]

        it "names the session's harness as its log does" $
            (Map.lookup "harness" . jsonOf . alone . inLead . engineer "e1")
                (startedUnder "opencode" Nothing Nothing : fuelSet Balanced : finished)
                `shouldBe` Just "opencode"

        it "has no transcript and no harness of a session none names" $ do
            let pass = jsonOf . alone . inLead $ unboundEngineer
            map (`Map.lookup` pass) ["transcript", "harness"]
                `shouldBe` [Just Null, Just Null]

    describe "worded" $ do
        it "says what is refused, why, and what to do next" $ do
            worded (GoesOn (runId "e1") EngineerFlow)
                `shouldBe` Worded
                    "run e1"
                    "this engineer run goes on"
                    ( Do
                        <$> "wait until it finishes, then archive again"
                            :| [ "only when the user's words cancel or move the work, another agent has it, or it made no progress for 6 h since your message (chief acts shows when you sent it): chief tell e1 'This work ends here: <why>. Stop your run with state stop and say why. Then end your turn.', then archive it once it stopped (while a PR it marked ready is open: only on the user's word), and tell the user"
                               ]
                    )
            worded (OpenPr (HeldPr one PrReady (runId "e1")))
                `shouldBe` Worded
                    "PR https://github.com/acme/api/pull/1"
                    "it is open, held by run e1"
                    ( (pure . Do)
                        "gh pr view https://github.com/acme/api/pull/1  # merge or close it, then archive again"
                    )

        it "has a question in triage forwarded before it is answered" $
            map
                (fixLines . (.fixes) . worded . asksIn RunActive)
                [ForTriage, ForAnswer, ForLater (oneLine "later")]
                `shouldBe` [ "state forward r7f2:2  # in session a, then" :| [answered]
                           , answered :| []
                           , answered :| []
                           ]

        it
            "has a stopped run reopened before it forwards and stopped again after, and a finished one ended by hand"
            $ map
                (\standing -> fixLines (worded (asksIn standing ForTriage)).fixes)
                [RunStopped (Stop (Gave Blocked) "enough"), RunFinished]
                `shouldBe` [ "state init --resume r7f2 --reopen \"<why>\"  # in session a, then"
                                :| [ "state forward r7f2:2  # in session a, then"
                                   , answered
                                   , "state stop blocked \"<why>\"  # in session a, last"
                                   ]
                           , "ask the user to end the session by hand" :| []
                           ]

    describe "parsePrState" $ do
        it "reads each state, a merged PR with its head" $
            map
                (parsePrState . pullRequest)
                [ ["state" .= String "OPEN", "headRefOid" .= commit]
                , ["state" .= String "CLOSED", "headRefOid" .= commit]
                , ["state" .= String "MERGED", "headRefOid" .= commit]
                ]
                `shouldBe` [PrOpen, PrClosed, PrMerged (Sha commit)]

        it "knows no state from a reply that shows none"
            $ for_
                [ Null
                , object ["data" .= object ["repository" .= Null]]
                , object ["data" .= object ["repository" .= object ["pullRequest" .= Null]]]
                , pullRequest ["state" .= String "QUEUED", "headRefOid" .= commit]
                , pullRequest ["state" .= String "MERGED"]
                , pullRequest ["state" .= String "MERGED", "headRefOid" .= String "main"]
                ]
            $ \reply ->
                parsePrState reply `shouldSatisfy` \case
                    PrUnknown why -> "its reply shows no PR: " `Text.isPrefixOf` why
                    _ -> False

    describe "placesToCheck" $ do
        it "names each run's place, the launch and where the session began, each once" $
            placesToCheck
                ( scopeIn
                    (alone (finishedEngineer [begunIn "/work", begunIn "/main"]))
                        { launched =
                            [ launchIn leadSession
                            , launchedAt (absolutePath "/c") other
                            ]
                        }
                )
                `shouldBe` [ Place (absolutePath "/main") IfLinked
                           , Place workDir IfThere
                           , Place (absolutePath "/work/b") IfThere
                           ]

        it "names the launch of every session that led the run, and of no other" $ do
            let
                -- The start, then a bind of each session that took the run over.
                relayed =
                    ledBy
                        (SessionId "starter" :| [SessionId "second", leadSession])
                        (engineer "e1" ([bind, bind, fuelSet Balanced] <> finished))
                launched =
                    [ launchedAt (absolutePath "/starter") (SessionId "starter")
                    , launchedAt (absolutePath "/second") (SessionId "second")
                    , launchedAt (absolutePath "/stranger") (SessionId "stranger")
                    ]
            placesToCheck (scopeIn (alone relayed) {launched})
                `shouldBe` [ Place (absolutePath "/second") IfThere
                           , Place (absolutePath "/starter") IfThere
                           , Place workDir IfThere
                           ]

    describe "endLogged" $ do
        it "is true once the session's end is its last line" $
            map
                (endLogged . scopeIn . alone . architect)
                [[], [sessionEnd], [sessionEnd, armed]]
                `shouldBe` [False, True, False]

        it
            "is false while one of the session's runs has no end, though chief closed another"
            $ endLogged
                ( scopeIn
                    (alone (finishedEngineer []))
                        { bound = [closedByChief (inLead (engineer "e2" [bind]))]
                        }
                )
                `shouldBe` False

    describe "unlocks" $ do
        it "unlocks only chief's lock on a safe worktree nobody else uses" . hedgehog $ do
            held <- forAll genLocalWork
            lock <- forAll genLock
            users <- forAll (Set.fromList <$> Gen.list (Range.linear 0 2) Gen.enumBounded)
            let done =
                    unlocks
                        shared
                        (inWorkDir held)
                        (inWorkDir (Use lock (foldMap goingOnOf users)))
                        (Map.singleton other (runsOfOther users))
                free =
                    (held, lock) == (NoLocalWork, LockedByChief)
                        && users `Set.isSubsetOf` Set.singleton ItsOwn
                silent = held == LeftOut || (held, lock) == (NoLocalWork, NotLocked)
            cover 3 "unlocked" free
            cover 10 "kept" (not (free || silent))
            done.unlock === [workDir | free]
            nubOrd (map fst done.kept) === [workDir | not (free || silent)]

        it "names work that is nowhere else once, whoever locked it" $
            [ (unlocks shared (inWorkDir (Holds "1 file")) (inWorkDir (Use lock [])) Map.empty).kept
            | lock <-
                [NotLocked, LockedOtherwise (Just "mine"), LockUnreadable "why", LockedByChief]
            ]
                `shouldBe` map
                    (map (workDir,))
                    [ [Unsaved (HoldsWork "1 file")]
                    , [NotChiefs (Just "mine"), Unsaved (HoldsWork "1 file")]
                    , [LockUnknown "why", Unsaved (HoldsWork "1 file")]
                    , [KeptUnsafe (HoldsWork "1 file")]
                    ]

        it "names who still uses it, and keeps a lock it was told nothing of" $ do
            let keptBy uses =
                    (.kept) . unlocks shared (inWorkDir NoLocalWork) uses . Map.fromList
                over = (other, [inSessionOf other (finishedEngineer [])])
                chiefsWith = inWorkDir . Use LockedByChief . goingOnOf
            keptBy (chiefsWith Another) [over]
                `shouldBe` [(workDir, UsedBy (runId "e2") (Just other))]
            keptBy (chiefsWith UnreadRun) [over]
                `shouldBe` [(workDir, UsedBy (runId "u1") Nothing)]
            keptBy (chiefsWith LaunchedOnly) [] `shouldBe` [(workDir, LaunchedThere other)]
            keptBy (chiefsWith ItsOwn) [over] `shouldBe` []
            keptBy (chiefsWith BesideTheScope) [over]
                `shouldBe` [(workDir, UsedBy (runId "e5") (Just leadSession))]
            keptBy
                (chiefsWith LaunchedElsewhere)
                [(other, runsOfOther (Set.singleton LaunchedElsewhere))]
                `shouldBe` [(workDir, UsedBy (runId "e4") (Just other))]
            keptBy Map.empty [over] `shouldBe` [(workDir, LockUnknown "it was not read")]

        it
            "counts an unfinished run no more once the run above it, of the same session, is over"
            $ do
                let unlockedOf (childLeader, events) =
                        (.unlock) $
                            unlocks
                                shared
                                (inWorkDir NoLocalWork)
                                (inWorkDir (Use LockedByChief [child]))
                                (Map.singleton other [inSessionOf other root, child])
                      where
                        child = inSessionOf childLeader (engineerFrom childLead "c1" [bind])
                        root = tenX (bind : spawned : events) [child]
                map unlockedOf ((,) <$> [other, leadSession] <*> [[], [stopped]])
                    `shouldBe` [[], [workDir], [], []]

        it
            "counts no child that a session which led the archived run before left unfinished"
            $ do
                let child = inSessionOf other (engineerFrom childLead "c1" [bind])
                    root = ledBy (other :| [leadSession]) (tenX (bind : spawned : finished) [child])
                    done =
                        unlocks
                            (scopeIn (alone root))
                            (inWorkDir NoLocalWork)
                            (inWorkDir (Use LockedByChief [child]))
                            Map.empty
                (done.unlock, done.kept) `shouldBe` ([workDir], [])

    describe "outputLine" $ do
        it "says how the session went, and each worktree that stays locked" $ do
            said EndedByInterrupt []
                `shouldBe` "archived e1 engineer, finished: session a ended"
            said WasGone []
                `shouldBe` "archived e1 engineer, finished: session a was already gone"
            said EndedByTerm [(workDir, KeptUnsafe (HoldsWork "1 file"))]
                `shouldBe` "archived e1 engineer, finished: session a ended; worktree /work stays locked: it holds work that is nowhere else: 1 file"
            said WasGone [(workDir, Unsaved (HoldsWork "1 file"))]
                `shouldBe` "archived e1 engineer, finished: session a was already gone; worktree /work: it holds work that is nowhere else: 1 file"

        it "names each run it closed, why one had stopped and how that one goes on" $
            outputLine
                ( scopeIn
                    (alone (stoppedEngineer [])) {bound = [stoppedEngineer [], finishedTenX [] []]}
                )
                EndedByInterrupt
                []
                `shouldBe` "archived e1 engineer, stopped: blocked enough and r7f2 10x, finished: session a ended; to go on with it, in that session: state init --resume e1 --reopen \"<why>\""

        it "is one line, whatever git said" . hedgehog $ do
            text <- forAll genText
            broken <- forAll (Gen.element ["\n", "\r\n", ""])
            cover 30 "a line break" (broken /= "")
            assert
                ( Text.all
                    (`notElem` ['\n', '\r'])
                    (said EndedByInterrupt [(workDir, UnlockFailed (text <> broken <> text))])
                )
  where
    answered = "state answer r7f2:2 \"<answer>\"  # in session a, with the user's answer"
    refusedTarget = either Just (const Nothing) . target chief . rootOf
    refusals = either toList (const [])
    unboundEngineer = engineer "e1" (fuelSet Balanced : finished)
    said = outputLine (scopeIn (alone (finishedEngineer [])))
    shared =
        scopeIn
            (alone (finishedEngineer []))
                { bound = finishedEngineer [] : goingOnOf ItsOwn
                , launched = [launchedAt workDir other]
                }

-- | 'launchIn' this session, its agent in this worktree.
launchedAt :: AbsPath -> SessionId -> AgentLaunch
launchedAt dir session = (launchIn session) {AgentLaunch.worktree = dir}

-- | This of the one worktree 'workDir'.
inWorkDir :: a -> Map AbsPath a
inWorkDir = Map.singleton workDir

-- | The facts of an archive of the named run.
data World = World
    { named :: Member
    , bound :: [Member]
    , launched :: [AgentLaunch]
    , prs :: Event.Url -> PrState
    , work :: AbsPath -> LocalWork
    }

-- | The session leads this run alone, its PRs closed and its worktree clean.
alone :: Member -> World
alone named = World named [named] [] (const PrClosed) (const NoLocalWork)

scopeIn :: World -> Scope
scopeIn world = scopeOf aim world.bound world.launched
  where
    aim = either (error . show) id (target chief (rootOf world.named))

gateOf :: World -> Either (NonEmpty Refusal) Pass
gateOf world =
    gate
        scope
        [(url, world.prs url) | url <- prsToAsk scope]
        ( Map.fromList
            [(place.path, world.work place.path) | place <- placesToCheck scope]
        )
  where
    scope = scopeIn world

jsonOf :: World -> Map Text Value
jsonOf world = case gateOf world of
    Left refusals -> error (show refusals)
    Right pass -> fromMaybe (error "no JSON object") (decodeStrictText (passJson pass))

-- | One thing that forbids the archive.
data Bad
    = AsksInOverRoot
    | AsksInChild
    | HasOpenPr
    | HasUnknownPr
    | HasUnreadRoot
    | HasUnreadChild
    | HasRootGoingOn
    | -- | In a run the session started and never bound, as the next.
      HasUnboundGoingOn
    | AsksInUnbound
    | HasLocalWork
    | HasNoRemote
    | HasUncheckedPlace
    deriving stock (Bounded, Enum, Eq, Ord, Show)

{- | An engineer with a PR beside a 10x whose child was left unfinished and has a PR
too, and a run its session never bound, each over by this ending: it passes but for
these. Both PRs were handed over, and GitHub says this of them. Two more PRs of the
10x never were: one is worked on, one set aside.
-}
worldOf :: PrState -> PrState -> [Event] -> Set Bad -> World
worldOf settled handed ending bads =
    World
        { named = root
        , bound =
            [ root
            , inLead
                ( tenX
                    ( [ bind
                      , spawned
                      , saidReady two
                      , OfWorkgraph (TaskMoved (refTo "t1") (InCi working))
                      , OfWorkgraph (TaskMoved (refTo "t2") (Parked "later" (Just setAside)))
                      ]
                        <> ending
                    )
                    (child : unreadChild)
                )
            ]
                <> [Unread (runId "u1") | has HasUnreadRoot]
                <> [inLead (engineer "e2" [bind]) | has HasRootGoingOn]
                <> [inLead (engineer "e3" []) | has HasUnboundGoingOn]
                <> [neverBound]
        , launched = [launchIn leadSession]
        , prs = prAt
        , work = workAt
        }
  where
    has = (`Set.member` bads)
    neverBound =
        inLead . engineer "e4" $
            [asks (runId "e4") 1 | has AsksInUnbound] <> [fuelSet Balanced] <> ending
    prAt url
        | url `elem` [one, two] = handed
        | url == working, has HasOpenPr = PrOpen
        | url == setAside, has HasUnknownPr = PrUnknown "offline"
        | otherwise = settled
    workAt path
        | path == engineerDir, has HasLocalWork = Holds "1 file"
        | path == childDir, has HasNoRemote = NoRemote LinkedWorktree
        | path == absolutePath "/work/b", has HasUncheckedPlace = Unreadable "offline"
        | otherwise = NoLocalWork
    root =
        inLead . engineerFrom start {Event.worktree = engineerDir} "e1" $
            [bind] <> [asks (runId "e1") 2 | has AsksInOverRoot] <> ready one <> ending
    child =
        inLead . engineerFrom childLead {Event.worktree = childDir} "c1" $
            [asks (runId "c1") 1 | has AsksInChild]
    unreadChild = [Unread (runId "c2") | has HasUnreadChild]
    engineerDir = absolutePath "/wt/e1"
    childDir = absolutePath "/wt/c1"
    two = Event.Url "https://github.com/acme/api/pull/2"
    working = Event.Url "https://github.com/acme/api/pull/3"
    setAside = Event.Url "https://github.com/acme/api/pull/4"

-- | What of 'worldOf' this refusal is about.
badOf :: Refusal -> Maybe Bad
badOf = \case
    Asks asker _ _ _ _
        | asker == runId "e1" -> Just AsksInOverRoot
        | asker == runId "c1" -> Just AsksInChild
        | asker == runId "e4" -> Just AsksInUnbound
    OpenPr _ -> Just HasOpenPr
    UnknownPr _ _ -> Just HasUnknownPr
    CannotRead unread
        | unread == runId "u1" -> Just HasUnreadRoot
        | unread == runId "c2" -> Just HasUnreadChild
    GoesOn going _
        | going == runId "e2" -> Just HasRootGoingOn
        | going == runId "e3" -> Just HasUnboundGoingOn
    UnsafePlace _ (HoldsWork _) -> Just HasLocalWork
    UnsafePlace _ NowhereToPush -> Just HasNoRemote
    UnsafePlace _ (CannotCheck _) -> Just HasUncheckedPlace
    _ -> Nothing

-- | Who works for an architect's run.
data Worker = InTurn | HasAgent | HasChild
    deriving stock (Bounded, Enum, Eq, Show)

atWorkBy :: Maybe Worker -> [Event]
atWorkBy = \case
    Nothing -> [armed]
    Just InTurn -> [armed, note]
    Just HasAgent -> [leadSpawn (AgentRole "researcher"), armed]
    Just HasChild -> fuelSet Balanced : spawnPrompt <> [childSpawned, armed]

finishedEngineer :: [Event] -> Member
finishedEngineer events = inLead (engineer "e1" (bind : events <> finished))

-- | Stopped as blocked, short of its end.
stoppedEngineer :: [Event] -> Member
stoppedEngineer events = inLead (engineer "e1" (bind : events <> [stopped]))

finishedTenX :: [Event] -> [Member] -> Member
finishedTenX events = inLead . tenX (bind : events <> finished)

architect :: [Event] -> Member
architect events =
    inLead (engineerFrom start {Event.flow = Leads Architect} "a1" (bind : events))

-- | The run, every line of it written in 'leadSession'.
inLead :: Member -> Member
inLead = inSessionOf leadSession

-- | The run, its first lines written one by each of these sessions, the rest by the last.
ledBy :: NonEmpty SessionId -> Member -> Member
ledBy sessions member' =
    Read lineage {logged = NonEmpty.zipWith inSession writers lineage.logged}
  where
    lineage = rootOf member'
    writers = NonEmpty.appendList sessions (repeat (NonEmpty.last sessions))

chief, other :: SessionId
chief = SessionId "chief"
other = SessionId "b"

-- | Where 'start' puts a run.
workDir :: AbsPath
workDir = absolutePath "/work"

bind :: Event
bind = sessionBy (ByInit Nothing)

begunIn :: FilePath -> Event
begunIn dir = startedUnder "claude-code" Nothing (Just dir)

-- | The session writes its transcript to this file from now on.
transcribedTo :: FilePath -> Event
transcribedTo file = startedUnder "claude-code" (Just file) Nothing

-- | The session as this harness starts it, with this transcript and launch directory.
startedUnder :: Text -> Maybe FilePath -> Maybe FilePath -> Event
startedUnder harness transcript dir =
    OfEngine
        ( SessionStarted
            ( Session
                (Harness harness)
                (absolutePath <$> transcript)
                (absolutePath <$> dir)
                (ByInit Nothing)
                Nothing
            )
        )

-- | The lead ends its turn.
armed :: Event
armed = Observed (WakeArmed (Quiet 1800))

reopened :: Event
reopened = OfEngine (Reopened "go on")

handover :: Event
handover =
    SelfResumed
        (SuccessorLaunched (Launch (Successor (titled "a") (titled "b") (titled "c")) 1))

-- | A question of the run's own, logged at this seq, in triage.
asks :: RunId -> Natural -> Event
asks asker n = asksAt (StateName "context") "Which?" (QId asker n) Pick Itself

-- | A commit as GitHub writes it, in full.
commit :: Text
commit = Text.replicate 40 "a"

-- | A question of the run @r@, waiting so.
asksIn :: Standing -> Waits -> Refusal
asksIn standing waits = Asks run leadSession question waits standing
  where
    question = Question (QId run 2) Pick (oneLine "Which?")

-- | GitHub's reply to 'prStateQuery' with these fields of the PR.
pullRequest :: [Pair] -> Value
pullRequest fields =
    object
        ["data" .= object ["repository" .= object ["pullRequest" .= object fields]]]

genLocalWork :: Gen LocalWork
genLocalWork =
    Gen.frequency
        [ (3, pure NoLocalWork)
        , (1, Holds <$> genText)
        , (1, NoRemote <$> Gen.enumBounded)
        , (1, Unreadable <$> genText)
        , (1, pure LeftOut)
        ]

genLock :: Gen Lock
genLock =
    Gen.frequency
        [ (3, pure LockedByChief)
        , (1, pure NotLocked)
        , (1, LockedOtherwise <$> Gen.maybe genText)
        , (1, LockUnreadable <$> genText)
        ]

-- | Who else a worktree may have.
data User
    = -- | A run of the scope.
      ItsOwn
    | -- | A run the archived session leads outside the scope, as one that is closed leaves it.
      BesideTheScope
    | Another
    | UnreadRun
    | -- | Another session, launched there and with no run.
      LaunchedOnly
    | -- | Another session, launched there, whose run goes on in a place of its own.
      LaunchedElsewhere
    deriving stock (Bounded, Enum, Eq, Ord, Show)

-- | The runs of this user that go on in the worktree.
goingOnOf :: User -> [Member]
goingOnOf = \case
    ItsOwn -> [inLead (engineer "e3" [])]
    BesideTheScope -> [inLead (engineer "e5" [])]
    Another -> [inSessionOf other (engineer "e2" [bind])]
    UnreadRun -> [Unread (runId "u1")]
    LaunchedOnly -> []
    LaunchedElsewhere -> []

{- | The runs of the other session these users say was launched there: one that is
over, unless they say it has none.
-}
runsOfOther :: Set User -> [Member]
runsOfOther users =
    [inSessionOf other (finishedEngineer []) | LaunchedOnly `Set.notMember` users]
        <> [ inSessionOf other (engineer "e4" [bind])
           | LaunchedElsewhere `Set.member` users
           ]
