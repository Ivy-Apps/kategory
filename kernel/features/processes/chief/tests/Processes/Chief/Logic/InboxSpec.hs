-- | Which items chief's inbox holds, and which of them a watch prints.
module Processes.Chief.Logic.InboxSpec (spec) where

import Control.Applicative ((<|>))
import Control.Monad (foldM)
import Data.Either (isRight)
import Data.List (inits)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Graph.Stored.Waiting qualified as Event (Waiting (..))
import Engine.Run.Stored.Child (
    Said (Awaits),
    Stop (..),
    StopCause (ClosedByChief),
 )
import Engine.Run.Stored.Event (
    EngineEvent (Overridden, Reopened, SessionStarted, Stopped, Voided),
    Session (..),
 )
import Engine.Run.Stored.Event qualified as Event (Start (..))
import Engine.Run.Stored.Principal (Principal (ByCaller))
import Engine.Run.Stored.Span (HandoverReason (Context), Harness (..))
import Facts.Gaps.Api (
    Closure (WontFix),
    GapEvent (GapMoved, GapSame, GapSourced, Gapped),
    GapMove (Close),
 )
import Facts.Gaps.Testlib.GapGen (bareGap)
import Facts.Notes.Api (
    About (..),
    Instruction (..),
    InstructionKind (AutonomousInstruction, RuleInstruction),
    NoteEvent (Instructed),
 )
import Facts.Questions.Api (
    Above (TheUser),
    Asker (ChildRun, Itself),
    Asking (question),
    Decider (UserSaid),
    Question (qid),
    QuestionEvent (Asked, Forwarded, QuestionParked),
 )
import Facts.Questions.Api qualified as Ask (
    Kind (Confirm, Design, Fact, Pick, Scope, Security),
 )
import Facts.Questions.Api qualified as Event (QuestionEvent (Answered))
import Facts.Roadmap.Api (
    ItemId,
    RoadmapEvent (PrSeen),
    Seen (SeenUnmerged),
    UnmergedPr (CanMerge),
 )
import Facts.Roadmap.Testlib.Fixtures (
    added,
    draft,
    lower,
    onePr,
    other,
    sha,
    upper,
 )
import Facts.Workgraph.Api (
    TaskState (InCi, InReview, Parked),
    WorkgraphEvent (HandedBack, TaskDropped, TaskMoved),
 )
import Hedgehog (Gen, cover, diff, forAll, forAllWith, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Chief.Data.Derived.LiveSessions (
    Activity (..),
    LiveSession (..),
 )
import Processes.Chief.Data.Stored.Event (
    Act (Did),
    ActCase (..),
    Address (..),
    ChiefEvent (..),
    Deed (Told),
    Handle (..),
    ItemKey (..),
    Receiver (..),
    Recipient (..),
    Shown (..),
 )
import Processes.Chief.Logic.Inbox
import Processes.Chief.Logic.Lineage (Lineage (..), Member (..), keptLines)
import Processes.Chief.Logic.Pull (
    Approval (..),
    Approver (..),
    Block (..),
    PullState (..),
    Said (..),
    WhyNoApprover (..),
 )
import Processes.Chief.Logic.Pull.Reads (UnreadRoot)
import Processes.Chief.Logic.Snapshot (Found (..), PullRead (..), PullRow (..))
import Processes.Chief.Logic.Waiting (
    Ending (..),
    OpenQuestion (..),
    OverRun (..),
    Relayed (..),
    Root (..),
    openQuestions,
 )
import Processes.Chief.Testlib.InboxGen
import Processes.Chief.Testlib.LineageGen
import Processes.Chief.Testlib.PullGen (headSha)
import Processes.Chief.View.Pull.Reads (unreadRoot)
import Processes.Handover.Api (Handover (..))
import Processes.Hooks.Data.Stored.Observation (
    ErrorKind (RateLimited),
    Observation (AgentErrored, WakeArmed, WakeChecked),
    Quiet (..),
    WakeDecision (Woke),
    WakeReason (Silent),
 )
import Run.Event (
    Envelope (..),
    Event (
        Chief,
        HandedOver,
        Observed,
        OfEngine,
        OfGap,
        OfNote,
        OfQuestion,
        OfWorkgraph,
        Roadmap
    ),
 )
import Run.Fold (replay)
import Run.Testlib.EventGen (actOn, asksWhich)
import Run.Testlib.LogLines (inSession, lineOf, start)
import Run.Testlib.RunGen (childLead, flowGraph, tenXLog)
import Run.Testlib.SpanLines (leadSpawn)
import Shared.Id (digestOf)
import Shared.Stored.Artifact (FileKind (Plan))
import Shared.Stored.FlowName (
    FlowName (EngineerFlow, TenXFlow),
    LedFlow (Architect, Engineer, Fleet, TenX),
 )
import Shared.Stored.Id (Digest (..), EventRef (..), Key (Main), SessionId (..))
import Shared.Stored.Login (Login (..))
import Shared.Stored.QId (QId (..), qidText)
import Shared.Stored.Reply (Reply (Chose))
import Shared.Stored.StepArtifact (
    PrAddress,
    RunFlow (Leads),
    Shape (OwnPr),
    Url (..),
    knownNonBlank,
    prAddress,
 )
import Shared.Stored.Trigger (
    StartSource (Clear, Compact, Resumed, Startup),
    Trigger (..),
 )
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled (absolutePath, oneLine, run, runId, verbatim)
import Shared.Testlib.TaskFixtures (plainTask, refTo)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "Processes.Chief.Logic.Inbox" $ do
    describe "itemsOf" $ do
        it
            "asks the user's question, then tells of its answer unused by an agent idle for 15 minutes"
            $ [ shown now' [(live "a" Resting) {since}] [owner events]
              | (events, since, now') <-
                    [ (asked, Nothing, at 10)
                    , (answered, Nothing, at 903)
                    , (answered, Nothing, at 904)
                    , (answered, Just (at 100), at 999)
                    , (answered, Just (at 100), at 1000)
                    ]
              ]
                `shouldBe` [ [Question, AgentAtWork]
                           , [AgentAtWork]
                           , [AgentAtWork, AnswerUnused]
                           , [AgentAtWork]
                           , [AgentAtWork, AnswerUnused]
                           ]

        it "tells an agent that asks in its text from one at a dialog and one at work" $
            [ shown (hours 1) (alive activity) [owner []]
            | activity <- [Asking "Ok?", AtDialog "permission", Working "busy"]
            ]
                `shouldBe` [[AskedInText], [Dialog], [AgentAtWork]]

        it
            "does not say again that an agent asks in its text once chief answered, until it asks anew"
            $ [ shown (at 30) [(live "a" (Asking "Ok?")) {since}] [owner events]
              | (events, since) <-
                    [ (asked, Just (at 3))
                    , (answered, Just (at 3))
                    , (answered, Nothing)
                    , (answered, Just (at 5))
                    , (answered <> [note], Just (at 3))
                    ]
              ]
                `shouldBe` [ [Question, AgentAtWork]
                           , [AgentAtWork]
                           , [AgentAtWork]
                           , [AskedInText]
                           , [AskedInText]
                           ]

        it "tells of a turn that failed while its agent rests and did nothing since" $
            [ shown (at 9) (alive activity) [owner events]
            | (activity, events) <-
                [ (Resting, [failed])
                , (Resting, [failed, failed])
                , (Resting, [failed, note])
                , (Working "busy", [failed])
                ]
            ]
                `shouldBe` [ [AgentAtWork, TurnFailed]
                           , [AgentAtWork, TurnFailed]
                           , [AgentAtWork]
                           , [AgentAtWork]
                           ]

        it
            "tells again of a failure, but not when only the run's own wake tried once more"
            $ [ [ keyOf item == keyOf first'
                | item <- failures (failed : more)
                , first' <- failures [failed]
                ]
              | more <-
                    [[woken, failed], [failed], [woken, failed, failed], [failed, woken, failed]]
              ]
                `shouldBe` [[True], [False], [False], [False]]

        it "has nothing for a finished run whose session is gone, just now or long ago" $
            [ shown now' [] [owner events]
            | events <- [finished, ready one <> finished]
            , now' <- [at 9, days 3]
            ]
                `shouldBe` [[], [], [], []]

        it "asks to archive a finished run whose session is open, none while its PR is" $
            [ kinds
                (days 1)
                (alive Resting)
                [root]
                [pullOf root state]
            | let root = owner (ready one <> finished)
            , state <- [Merged (at 9), Closed, Held minBound]
            ]
                `shouldBe` [ [AgentAtWork, RunDone]
                           , [AgentAtWork, RunDone, PrWaiting]
                           , [AgentAtWork, PrWaiting]
                           ]

        it "asks to archive no finished run with a PR its gate may refuse" $
            [ shown (hours 1) (alive Resting) [root]
            | root <-
                [ owner finished
                , with10x []
                , with10x [OfWorkgraph (TaskDropped (refTo "t1"))]
                ]
            ]
                `shouldBe` [[AgentAtWork, RunDone], [AgentAtWork], [AgentAtWork]]

        it
            "tells of the question a finished run left, once no session is at work and for 24 hours after one is gone"
            $ [ [ (map (.qid) over.asks, archivable)
                | OverItem over _ _ archivable <-
                    itemsOf now' (facts [] [owner (asked <> finished)] []) {listing}
                ]
              | (now', listing) <-
                    [ (hours 1, allTold (alive Resting))
                    , (hours 1, allTold (alive (Working "busy")))
                    , (hours 1, allTold [])
                    , (days 3, allTold [])
                    , (hours 1, notAllTold [])
                    ]
              ]
                `shouldBe` [[([QId (runId "r1") 2], False)], [], [([QId (runId "r1") 2], False)], [], []]

        it
            "calls no agent quiet that came to rest just now, however old its last progress"
            $ [ quiets (hours 7) [(live "a" Resting) {since = Just since}] [owner [note]]
              | since <- [hours 7, hours 6]
              ]
                `shouldBe` [[], [QuietSixHours]]

        it "offers to archive no session at work, whichever way its run stands" $
            [ archivables
                (itemsOf (hours 7) (facts [(live "a" activity) {since = Just (at 0)}] [run'] []))
            | (flow, events) <-
                [(Engineer, finished), (Architect, [note, armed]), (Engineer, [stopped])]
            , let run' = ofFlow flow events
            , activity <- [Resting, Working "busy"]
            ]
                `shouldBe` [[True], [], [True], [False], [True], []]

        it "tells of a stopped run only once nobody is at work in its session" $
            [ kinds'
            | listing <-
                [ allTold (alive (Working "busy"))
                , allTold (alive (AtDialog "permission"))
                , notAllTold []
                , allTold (alive Resting)
                , allTold []
                ]
            , let kinds' =
                    filter
                        (== RunStoppedEarly)
                        (map kindOf (itemsOf (at 9) (facts [] [owner [stopped]] []) {listing}))
            ]
                `shouldBe` [[], [], [], [RunStoppedEarly], [RunStoppedEarly]]

        it "holds a run over with an idle session back until the sessions are all told" $
            [ [ archivable
              | OverItem _ _ _ archivable <-
                    itemsOf (hours 1) (facts [] [owner events] []) {listing}
              ]
            | events <- [finished, asked <> finished, [stopped]]
            , listing <-
                [ notAllTold (alive Resting)
                , allTold (alive Resting)
                ]
            ]
                `shouldBe` [[], [True], [], [False], [], [True]]

        it
            "offers no archive of a gone session that chief's own sessions do not tell of"
            $ [ archivables (itemsOf (at 9) (facts [] [startedAs harness transcript] []))
              | (harness, transcript) <-
                    [ ("claude-code", Just "/t/a.jsonl")
                    , ("claude-code", Just "/other/a.jsonl")
                    , ("opencode", Nothing)
                    ]
              ]
                `shouldBe` [[True], [False], [False]]

        it "offers no archive of a session that led a run this kernel cannot read" $
            [ archivables
                ( itemsOf
                    (at 9)
                    (facts sessions [owner [stopped]] []) {unreadRoots = [unreadBy session]}
                )
            | sessions <- [alive Resting, []]
            , session <- ["a", "b"]
            ]
                `shouldBe` [[False], [True], [False], [True]]

        it "lets chief archive any stopped run, and an architect's that goes on" $
            [ archivables (itemsOf (hours 7) (facts (alive Resting) [run'] []))
            | flow <- [Engineer, Architect]
            , events <- [[note, armed], [stopped]]
            , let run' = ofFlow flow events
            ]
                `shouldBe` [[False], [True], [True], [True]]

        it
            "offers no archive of a stopped run whose session asks, as nobody took its question"
            $ [ archivables (itemsOf (at 9) (facts (alive activity) [owner [stopped]] []))
              | activity <- [Resting, Asking "Ok?", AtDialog "permission"]
              ]
                `shouldBe` [[True], [False], []]

        it
            "offers no archive while a session after a /clear leads the run, as it ends the one before"
            $ [ archivables
                    (itemsOf (hours 7) (facts [live name Resting | name <- names] [run'] []))
              | (flow, events) <- [(Engineer, finished), (Architect, [note, armed])]
              , let run' =
                        led
                            (runId "r1")
                            start {Event.flow = Leads flow}
                            (((leadSession,) <$> events) <> [cleared'])
              , names <- [["a"], ["b"], ["a", "b"]]
              ]
                `shouldBe` [[True], [], [], [True], [False], [False]]

        it "offers no archive of a live session whose agent died with no end logged" $
            [ archivables (items (hours 7) sessions [ofFlow Architect events] [])
            | events <- [[stopped], [leadSpawn (AgentRole "researcher"), armed, stopped]]
            , sessions <- [alive Resting, []]
            ]
                `shouldBe` [[True], [True], [False], [True]]

        it
            "takes chief's own answer only to an agent it launched, and to a kind proof may answer"
            $ [ (here, kind)
              | here <- [False, True]
              , -- A run hears no Fact it is to answer itself.
              kind <- filter (/= Ask.Fact) [minBound .. maxBound]
              , let question' = [asksWhich question kind Itself, OfQuestion (Forwarded question TheUser)]
                    launchedHere = if here then theRun else mempty
              , QuestionItem _ ChiefOnProof <-
                    itemsOf
                        (at 9)
                        (facts [] [owner question'] [])
                            { launched = theRun
                            , launchedHere
                            }
              ]
                `shouldBe` [(True, Ask.Pick), (True, Ask.Design), (True, Ask.Scope)]

        it
            "takes chief's word on a plan its run logged, whoever launched it, and keys the item without it"
            $ do
                let asksConfirm =
                        [ OfEngine (Overridden (StateName "confirm") "a test")
                        , asksWhich question Ask.Confirm Itself
                        , OfQuestion (Forwarded question TheUser)
                        ]
                    onConfirm launchedHere before' =
                        [ (answerer, keyOf item == keyOf (QuestionItem open ChiefOnPermission))
                        | item@(QuestionItem open answerer) <-
                            itemsOf
                                (at 9)
                                (facts [] [owner (before' <> asksConfirm)] []) {launchedHere}
                        ]
                    planned = [logsFile Plan "/w/plan.md"]
                [onConfirm theRun planned, onConfirm theRun [], onConfirm mempty planned]
                    `shouldBe` [ [(ChiefOnPlan (absolutePath "/w/plan.md"), True)]
                               , [(ChiefOnPermission, True)]
                               , [(ChiefOnPlan (absolutePath "/w/plan.md"), True)]
                               ]

        it "takes chief's word on a question that waits, and not on a parked one" $
            [ answerer
            | kind <- [Ask.Pick, Ask.Security]
            , parked <- [[], [OfQuestion (QuestionParked question (oneLine "later"))]]
            , let events =
                    [asksWhich question kind Itself, OfQuestion (Forwarded question TheUser)]
                        <> parked
            , QuestionItem _ answerer <-
                itemsOf
                    (at 9)
                    (facts [] [owner events] []) {launchedHere = Set.singleton (runId "r1")}
            ]
                `shouldBe` [ChiefOnProof, UserAlone, ChiefOnPermission, UserAlone]

        it "takes chief's word on every question while its autonomous mode is on" $ do
            let sentUp = OfQuestion (Forwarded question TheUser)
                pick = [asksWhich question Ask.Pick Itself, sentUp]
                parked = pick <> [OfQuestion (QuestionParked question (oneLine "later"))]
                confirm =
                    [ logsFile Plan "/w/plan.md"
                    , OfEngine (Overridden (StateName "confirm") "a test")
                    , asksWhich question Ask.Confirm Itself
                    , sentUp
                    ]
                said kind words' = OfNote . Instructed (Instruction kind (verbatim words') Nothing)
                modeOn = said AutonomousInstruction "go on" Nothing
                modeOff = said RuleInstruction "I am back" (Just 2)
                chiefs = led (runId "c1") start {Event.flow = Leads Fleet} . map (chief',)
                answerers lines' =
                    [ answerer
                    | events <- [pick, parked, confirm]
                    , QuestionItem _ answerer <- items (at 9) [] [owner events, chiefs lines'] []
                    ]
                plan = absolutePath "/w/plan.md"
            map answerers [[modeOn], [modeOn, modeOff], []]
                `shouldBe` [ [ChiefInMode 2 Nothing, ChiefInMode 2 Nothing, ChiefInMode 2 (Just plan)]
                           , [ChiefOnPermission, UserAlone, ChiefOnPlan plan]
                           , [ChiefOnPermission, UserAlone, ChiefOnPlan plan]
                           ]

        it
            "has an agent log what its last text asks only if it launched it and its run goes on"
            $ [ map kindOf . filter ((/= RunDone) . kindOf) $
                    itemsOf (at 9) (facts (alive (Asking "Ok?")) [owner events] []) {launchedHere}
              | launchedHere <- [mempty, theRun]
              , events <- [[], finished]
              ]
                `shouldBe` [[AskedInText], [AskedInText], [AskedUnlogged], [AskedInText]]

        it
            "has a PR's agent told, not revived, while the list of the sessions is not whole"
            $ [ (seen, may)
              | PullItem _ seen may <-
                    itemsOf
                        (hours 1)
                        (facts [] [owner []] [pullOf (owner (ready one)) Conflicting])
                            { launched = theRun
                            , listing = notAllTold []
                            }
              ]
                `shouldBe` [(Unsure, OnChiefsWord)]

        it
            "revives a PR's agent on chief's word only if a chief launched it, and no run done"
            $ [ may
              | launched <- [mempty, theRun]
              , events <- [[], finished, [stopped]]
              , PullItem _ _ may <-
                    itemsOf
                        (at 9)
                        (facts [] [owner []] [pullOf (owner (ready one <> events)) Ready]) {launched}
              ]
                `shouldBe` [OnUsersWord, NoRevive, NoRevive, OnChiefsWord, NoRevive, NoRevive]

        it "tells of a stopped run whose session is gone until 24 hours after its stop" $
            [ shown (addUTCTime wait (at 2)) [] [owner [stopped]]
            | wait <- [0, 86399, 86400]
            ]
                `shouldBe` [[RunStoppedEarly], [RunStoppedEarly], []]

        it "tells nothing of a run chief closed" $
            shown (hours 1) [] [closedByChief (owner [])] `shouldBe` []

        it "tells of a run over unless the session that leads it leads one that goes on" $
            [ [ root.run
              | item <- items (hours 1) (alive Resting) members []
              , kindOf item == RunStoppedEarly
              , Just root <- [rootIn item]
              ]
            | let child = led (runId "c1") childLead []
                  inSessionB = inSessionOf (SessionId "b")
            , members <-
                [ [ledRun "r1" [stopped], ledRun "r2" []]
                , [ledRun "r1" [stopped], holding [child] (inSessionB (ledRun "r2" [stopped]))]
                , [holding [child] (ledRun "r1" [stopped])]
                , [onRound "r2" one [stopped]]
                , [closedByChief (ledRun "r1" [stopped]), ledRun "r2" [stopped]]
                ]
            ]
                `shouldBe` map (map runId) [[], ["r2"], ["r1"], ["r2"], ["r2"]]

        it "tells nothing of a run its caller started" $
            shown
                (hours 1)
                []
                [ led
                    (runId "r1")
                    start {Event.principal = ByCaller OwnPr}
                    [(leadSession, stopped)]
                ]
                `shouldBe` []

        it "has one line for the agents gone for a day, who used their answers or not" $
            [ (kindShown showing, showing.todo, length showing.items)
            | showing <-
                openAt
                    (days 2)
                    chief'
                    []
                    ( items
                        (days 2)
                        []
                        [ ledRun name events
                        | (name, events) <- [("r1", answered), ("r2", [])]
                        ]
                        []
                    )
            ]
                `shouldBe` [(LostQuiet, ArchiveDead, 2)]

        it "has nothing for a run it cannot read" $
            shown (days 2) [] [Unread (runId "r1")] `shouldBe` []

        it "tells of a lost lead 5 minutes after the last line of its run" $
            [shown (addUTCTime wait (at 1)) [] [owner []] | wait <- [299, 300]]
                `shouldBe` [[], [LostOther]]

        it "wakes for a lost lead after a handover, and again once a successor died too" $ do
            let handed = owner [handover]
                died = owner [handover, sessionBy (ByInit Nothing)]
            map (length . lostKeys) [handed, died] `shouldBe` [1, 1]
            distinct (foldMap lostKeys [owner [], handed, died])
                `shouldBe` 3

        it
            "wakes again once a new session of the run is lost too, but not for a compaction"
            $ [ lostKeys (owner [sessionBy (ByHarness source)]) == lostKeys (owner [])
              | source <- [Startup, Resumed, Clear, Compact]
              ]
                `shouldBe` [False, False, False, True]

        it "wakes again for a lost lead each time voids took back every stop of its run" $ do
            let voiding taken =
                    owner
                        ( [stopped, OfEngine (Reopened "go on"), stopped]
                            <> map (OfEngine . (`Voided` "a mistake")) taken
                        )
                again = [voiding [4], voiding [4, 3, 2]]
            map (length . lostKeys) again `shouldBe` [1, 1]
            distinct (foldMap lostKeys again) `shouldBe` 2

        it "leaves a handover 5 minutes for its successor, and is over once one binds" $
            [ shown (addUTCTime wait (at 2)) sessions [root]
            | (wait, sessions, root) <-
                [ (299, [], owner [handover])
                , (300, [], owner [handover])
                , (3600, [live "b" Resting], relayedTo (SessionId "b"))
                ]
            ]
                `shouldBe` [[], [LostOther], [AgentAtWork]]

        it "revives only the agents a chief launched" $
            map
                (actOf . kindOf)
                ( itemsOf
                    (hours 1)
                    (facts [] [owner []] []) {launched = theRun}
                )
                `shouldBe` [Revive]

        it "calls no lead lost while it runs, or while the sessions are not all told" $
            [ map kindOf (itemsOf (hours 1) (facts [] [owner []] []) {listing})
            | listing <-
                [allTold (alive Resting), notAllTold []]
            ]
                `shouldBe` [[AgentAtWork], [SessionsBlind]]

        it "says the sessions cannot all be read once that lasts 5 minutes" $
            [ map
                kindOf
                (itemsOf now' (facts [] [] []) {listing = notAllTold []})
            | now' <- [at 299, at 300]
            ]
                `shouldBe` [[], [SessionsBlind]]

        it "says GitHub gives no answer once that lasts 30 minutes" $
            [ map kindOf (itemsOf now' (facts [] [] []) {github = blind})
            | let blind = GitHub (Approver (Login "maria")) [] [] (Just (at 0, "why"))
            , now' <- [at 1799, at 1800]
            ]
                `shouldBe` [[], [GitHubBlind]]

        it "has nothing for a session with no run, at a dialog too" $
            shown
                (hours 1)
                [live "admin" (AtDialog "permission"), live "admin2" (Asking "Ok?")]
                []
                `shouldBe` []

        it "tells of a merged PR only while its owner lives and did not move since" $
            [ kinds
                (hours 1)
                sessions
                [root]
                [pullOf root (Merged (at 20))]
            | (sessions, root) <-
                [ (alive Resting, owner (ready one))
                , (alive Resting, later 60 (owner (ready one)))
                , ([], owner (ready one))
                ]
            ]
                `shouldBe` [[AgentAtWork, PrMergedUntold], [AgentAtWork], [LostOther]]

        it
            "tells of a 10x's merged PR though it moved since for a sibling task, none once it is over"
            $ [ kinds
                    (hours 1)
                    (alive Resting)
                    [root]
                    [pullOf root (Merged (at 20))]
              | root <- [by10x [], later 60 (by10x []), later 60 (by10x [stopped])]
              ]
                `shouldBe` [ [AgentAtWork, PrMergedUntold]
                           , [AgentAtWork, PrMergedUntold]
                           , [AgentAtWork, RunStoppedEarly]
                           ]

        it
            "calls an idle agent quiet after 45 minutes, 5 once its own wake did not help, 6 hours at work"
            $ [ quiets now' [(live "a" activity) {since}] [owner events]
              | (events, activity, since, now') <-
                    [ ([note], Resting, Just (at 9), at 2708)
                    , ([note], Resting, Just (at 9), at 2709)
                    , ([note], Resting, Nothing, at 2709)
                    , (note : wakeTurn, Resting, Just (at 9), at 308)
                    , (note : wakeTurn, Resting, Just (at 9), at 309)
                    , (wakeTurn <> [note], Resting, Just (at 9), at 309)
                    , (helped, Resting, Just (at 9), at 309)
                    , -- A later turn, which logged nothing but its end.
                      (note : wakeTurn <> [armed], Resting, Just (at 9), at 309)
                    , ([note], Working "busy", Just (at 9), at 21608)
                    , ([note], Working "busy", Just (at 9), at 21609)
                    ]
              ]
                `shouldBe` [ []
                           , [QuietAgent]
                           , []
                           , []
                           , [QuietAgent]
                           , []
                           , []
                           , []
                           , []
                           , [QuietSixHours]
                           ]

        it "tells one at its plan's confirm to ask, unless it asked there" $
            [ quiets
                (hours 1)
                [restingLong "a"]
                [owner (atConfirm <> events)]
            | events <- [[], [asksWhich (QId (runId "r1") 3) Ask.Pick Itself]]
            ]
                `shouldBe` [[QuietUnasked], [QuietAgent]]

        it
            "counts what an agent did in a wake turn or to the roadmap as progress, the wake's own and a gap sweep's lines as none"
            $ [ [ progress
                | QuietItem _ _ _ progress _ _ <-
                    items (hours 9) (alive Resting) [owner events] []
                ]
              | events <-
                    [ note : wakeTurn
                    , OfGap (Gapped (bareGap "slow")) : gapSweep
                    , helped
                    , [note, Roadmap added]
                    ]
              ]
                `shouldBe` [[at 2], [at 2], [at 4], [at 3]]

        it "calls no run quiet for progress in place of a line that is none" $ hedgehog $ do
            linesBefore <- forAll genLines
            linesAfter <- forAll genLines
            hole <- forAll (Gen.element wakeTurn)
            now' <-
                forAll (Gen.frequency [(4, pure (at 320)), (1, Gen.element [hours 1, hours 7])])
            let quietWith line =
                    quiets
                        now'
                        [(live "a" Resting) {since = Just (at 15)}]
                        [owner (linesBefore <> [line] <> linesAfter)]
            cover 10 "quiet without it" (not (null (quietWith hole)))
            cover 5 "not quiet without it" (null (quietWith hole))
            diff (length (quietWith note)) (<=) (length (quietWith hole))

        it
            "calls an agent quiet for the newest active run its session leads, after a /clear too"
            $ [ quietRuns [live name Resting] roots
              | (name, roots) <-
                    [ ("a", [ledRun "r1" [note], ledRun "r2" [note]])
                    , ("a", [ledRun "r1" [note], ledRun "r2" [stopped]])
                    , ("b", [cleared "r1", cleared "r2"])
                    , ("b", [cleared "r1", ledRun "r2" [note]])
                    ]
              ]
                `shouldBe` [[runId "r2"], [runId "r1"], [runId "r2"], [runId "r1"]]

        it
            "names for a quiet run the session a message to it reaches, whatever the listing's order"
            $ [ [ session
                | QuietItem _ (SessionId session) _ _ _ _ <-
                    items (hours 1) (map restingLong listed) [clearedTwice] []
                ]
              | listed <- [["a", "b", "c"], ["c", "b", "a"], ["b", "c"], ["c", "b"]]
              ]
                `shouldBe` [["a"], ["a"], ["c"], ["c"]]

        it "never calls a working agent quiet for an older run it still leads" $
            quietRuns
                [live "a" (Working "busy")]
                [ledRun "r1" [note], later 25000 (ledRun "r2" [note])]
                `shouldBe` []

        it
            "calls no agent at work quiet before 6 hours of that same work, whatever went before"
            $ hedgehog
            $ do
                logged <- forAll genLines
                began <-
                    forAll . Gen.list (Range.singleton 2) . Gen.maybe $
                        Gen.int (Range.constant 0 12)
                hour <- forAll (Gen.int (Range.constant 1 20))
                let sessions =
                        [ (live name (Working "busy")) {since = hours . fromIntegral <$> since}
                        | (name, since) <- zip ["a", "b"] began
                        ]
                    child = inSessionOf (SessionId "b") (ledRun "r2" [])
                    allForSix = all (any (<= hour - 6)) began
                cover 10 "6 hours of it" allForSix
                cover 10 "6 hours of the run, not of the work" (hour > 6 && not allForSix)
                quiets
                    (addUTCTime 60 (hours (fromIntegral hour)))
                    sessions
                    [holding [child] (owner logged)]
                    === [QuietSixHours | allForSix]

        it "gives one live session at most one quiet item" $ hedgehog $ do
            logs <-
                forAll
                    ( Gen.list
                        (Range.linear 1 4)
                        ( Gen.element
                            [[], [(leadSession, stopped)], [cleared'], [(leadSession, note), cleared']]
                        )
                    )
            session <- forAll (Gen.element ["a", "b"])
            let found =
                    quietRuns
                        [live session Resting]
                        (zipWith (\name -> led (runId name) start) ["r1", "r2", "r3", "r4"] logs)
            cover 20 "one" (length found == 1)
            diff (length found) (<=) 1

        it "calls an agent quiet though a question it parked is open" $
            shown
                (hours 7)
                (alive Resting)
                [owner (asked <> [OfQuestion (QuestionParked question (oneLine "later"))])]
                `shouldBe` [Question, AgentAtWork, QuietSixHours]

        it "is not quiet while a child run moves, or cannot be read" $
            [ quiets (hours 7) (alive Resting) [holding [child] (owner [note])]
            | child <-
                [ later 0 (engineer "r2" [note])
                , later 25000 (engineer "r2" [note])
                , Unread (runId "r2")
                ]
            ]
                `shouldBe` [[QuietSixHours], [], []]

        it "never calls one quiet that waits outside, is lost, or has a more exact item" $
            [ quiets (hours 7) sessions [root]
            | (sessions, root) <-
                [ (alive Resting, owner asked)
                , (alive Resting, owner (ready one))
                , ([], owner [note])
                , (alive Resting, owner answered)
                , (alive Resting, owner [failed])
                , (alive (AtDialog "permission"), owner [note])
                , (alive (Asking "Ok?"), owner [note])
                , (alive Resting, owner [stopped])
                ,
                    ( alive Resting
                    , ofFlow Fleet [note]
                    )
                ]
            ]
                `shouldBe` replicate 9 []

        it
            "never calls a 10x quiet whose PR is in review, or whose next task or child waits for one"
            $ [ quiets
                    (hours 7)
                    (alive Resting)
                    [ logging
                        leadSession
                        (sessionBy (ByInit Nothing))
                        (readFrom TenXFlow (tenXLog tasks moves) [])
                    ]
              | let alone = plainTask "t1" [] :| []
                    inOrder = plainTask "t1" [] :| [plainTask "t2" ["t1"]]
              , (tasks, moves) <-
                    [ (inOrder, [])
                    , (alone, [OfWorkgraph (TaskMoved (refTo "t1") (InReview one))])
                    , (inOrder, [OfWorkgraph (TaskMoved (refTo "t1") (InCi one))])
                    , (alone, [spawned, childAwaits Event.Ci])
                    , (alone, [spawned, childAwaits Event.Merge])
                    ]
              ]
                `shouldBe` [[QuietSixHours], [], [], [QuietSixHours], []]

        it "calls none quiet while the sessions are not all told" $
            [ kindOf item
            | item <-
                itemsOf
                    (hours 7)
                    (facts [] [owner [note]] [])
                        { listing = notAllTold (alive Resting)
                        }
            ]
                `shouldBe` [AgentAtWork, SessionsBlind]

        it "is cleared by any progress in the tree" $ hedgehog $ do
            event <- forAll (Gen.element [note, handover, stopped])
            inChild <- forAll Gen.bool
            let moved = later 25000 (engineer "r2" [event])
                root
                    | inChild = holding [moved] (owner [note])
                    | otherwise = later 25000 (owner [event])
            quiets (hours 7) (alive Resting) [owner [note]] === [QuietSixHours]
            quiets (hours 7) (alive Resting) [root] === []

        it "wakes chief once more past 6 hours for the same quiet" $
            distinct
                [ keyOf item
                | hour <- [1, 2, 5, 6, 7]
                , item@QuietItem {} <-
                    items (addUTCTime 60 (hours hour)) [restingLong "a"] [owner [note]] []
                ]
                `shouldBe` 2

        it
            "wakes chief again once other work hangs for 6 hours, though the run logged nothing between"
            $ do
                let hung began now' =
                        [ keyOf item
                        | item@QuietItem {} <-
                            items
                                now'
                                [(live "a" (Working "busy")) {since = Just began}]
                                [owner [note]]
                                []
                        ]
                    first' = hung (hours 1) (hours 7)
                map length [first', hung (hours 20) (hours 27)] `shouldBe` [1, 1]
                hung (hours 1) (hours 9) `shouldBe` first'
                hung (hours 20) (hours 27) == first' `shouldBe` False

        it "names a PR's run, the session that leads it and its head" $
            [ (found.root, found.session, found.url, found.head)
            | PullItem found _ _ <- items (at 9) [] [owner (ready one)] [pull Ready]
            ]
                `shouldBe` [(r1, Just leadSession, one, headSha)]

        it "calls a check slow once awaited for an hour, never when that is not known" $
            [ kinds now' [] [] [(pull ChecksRunning) {awaited}]
            | (now', awaited) <-
                [(hours 1, Just (at 0)), (at 3599, Just (at 0)), (hours 9, Nothing)]
            ]
                `shouldBe` [[PrCheckSlow], [PrWaiting], [PrWaiting]]

    describe "openAt" $ do
        it "shows an item until an act consumes it, for good" $ hedgehog $ do
            item <- forAll genSettled
            wait <- forAll genWait
            act <- forAll (Gen.element [AnsweredCase, MergedCase, ArchivedCase, SeenCase])
            visible wait [] item === True
            visible wait [by chief' (acted act (keyOf item))] item === False

        it "wakes for a PR someone is to act on, not for one that waits or is gone" $
            [ ( state
              , map
                    kindShown
                    ( openAt
                        (at 30)
                        chief'
                        []
                        (items (at 30) (alive Resting) [owner (ready one)] [pull state])
                    )
              )
            | state <- map fst wakes <> silent
            ]
                `shouldBe` (map (fmap pure) wakes <> map (,[]) silent)

        it "hides one told for 15 minutes, then until its agent rests, 6 hours at most" $ hedgehog $ do
            seen <- forAll (Gen.element [NotSeen, Unsure, AtWork, Idle Nothing])
            wait <- forAll genWait
            act <- forAll (Gen.element [ToldCase, RevivedCase, RoundStartedCase])
            let item = PullItem (row Conflicting) seen OnUsersWord
                mayWork = seen `elem` [AtWork, Unsure]
                again = wait >= (if mayWork then 21600 else 900)
            cover 10 "again at rest" (again && not mayWork)
            cover 2 "again at work" (again && mayWork)
            visible wait [by chief' (acted act (keyOf item))] item === again

        it
            "shows one quiet for 6 hours only 6 hours after chief's first message since its last progress"
            $ hedgehog
            $ do
                let progress = 40000
                before' <- forAll (Gen.subsequence [1, 20000, 39999])
                first' <- forAll (Gen.element [progress, progress + 1, 45000, 61600])
                more <- forAll (Gen.subsequence [0, 1, 900, 20000, 21600])
                wait <- forAll (Gen.element [0, 1, 21599, 21600, 21601, 90000])
                let older = map toldLead before'
                    since' = map (toldLead . (first' +)) more
                    open logged = visible (first' + wait) logged (sixHoursQuiet progress)
                cover 10 "hidden" (wait < 21600)
                cover 10 "due" (wait >= 21600)
                open older === True
                open (older <> [toldLead first'] <> since') === (wait >= 21600)

        it "shows one quiet for 6 hours whatever chief sent to others" $
            [ visible 21601 [toldAt 5 to []] (sixHoursQuiet 0)
            | to <-
                [ LeadOf r1.run leadAddress
                , LeadOf (runId "r2") leadAddress
                , SentTo (Recipient "a")
                ]
            ]
                `shouldBe` [False, True, True]

        it "holds back no first quiet and no agent chief may archive for a message" $
            [ visible 21601 [toldLead 5] item
            | item <-
                [ QuietItem r1 leadSession Still (at 0) (Idle Nothing) False
                , QuietItem r1 leadSession (StillSixHours (at 0)) (at 0) (Idle Nothing) True
                ]
            ]
                `shouldBe` [True, True]

        it
            "shows one that ignored the stop again after 15 minutes at rest, after 6 hours at work"
            $ [ visible
                    (30000 + wait)
                    [toldLead 5, toldAt 30000 (LeadOf r1.run leadAddress) [keyOf item]]
                    item
              | (seen, around) <- [(Idle Nothing, [899, 900]), (AtWork, [21599, 21600])]
              , let item = QuietItem r1 leadSession (StillSixHours (at 0)) (at 0) seen False
              , wait <- around
              ]
                `shouldBe` [False, True, False, True]

        it
            "hides one told while its agent may only be missing from a list that is not whole"
            $ [ map
                    kindShown
                    ( openAt
                        (hours 1)
                        chief'
                        [ by
                            chief'
                            (acted ToldCase (keyOf (PullItem (row Conflicting) NotSeen OnUsersWord)))
                        ]
                        ( itemsOf
                            (hours 1)
                            (facts [] [owner (ready one)] [pull Conflicting])
                                { listing = NotAllTold (addUTCTime (-lasted) (hours 1)) "why" []
                                }
                        )
                    )
              | lasted <- [299, 300]
              ]
                `shouldBe` [[], [SessionsBlind]]

        it "keeps a lost lead chief acted on away once it is quiet for a day" $
            [ map kindShown (openAt (days 2) chief' logged (itemsOf (days 2) lost))
            | launched <- [mempty, theRun]
            , let lost = (facts [] [owner []] []) {launched}
            , logged <-
                [ []
                , [ by chief' (acted SeenCase (keyOf item))
                  | item <- itemsOf (hours 1) lost
                  ]
                ]
            ]
                `shouldBe` [[LostQuiet], [], [LostQuiet], []]

        it
            "lets the newest act on an item decide, so one revived after it was seen shows again"
            $ [ visible 900 [by chief' (acted act (keyOf lead)) | act <- acts] lead
              | acts <- [[SeenCase], [SeenCase, RevivedCase], [RevivedCase, SeenCase]]
              ]
                `shouldBe` [False, True, False]

        -- Enough for its rarest cover to hold on any seed.
        modifyMaxSuccess (const 200)
            . it
                "shows an item again, whatever act hid it, once its cause ended and began again, and only then"
            . hedgehog
            $ do
                act <- forAll Gen.enumBounded
                moments <- momentsOf <$> forAllWith stepsText genLife
                let there = map (\moment -> map (what moment) (itemsIn moment)) moments
                    actedOn earlier = [acted act (keyOf item) | item <- foldMap itemsIn earlier]
                    open earlier moment =
                        [ what moment item
                        | showing <-
                            openAt
                                (nowIn moment)
                                chief'
                                [(by chief' done) {ts = nowIn moment} | done <- actedOn earlier]
                                (itemsIn moment)
                        , (_, item) <- NonEmpty.toList showing.items
                        ]
                    began = zipWith (\before' now' -> filter (`notElem` before') now') ([] : there) there
                    again =
                        [ cause
                        | (n, new) <- zip [0 ..] began
                        , cause <- new
                        , cause `elem` concat (take n there)
                        ]
                cover 5 "a question again" (any ((== Question) . fst) again)
                cover 5 "a lost lead again" (any ((== LostOther) . fst) again)
                cover 5 "an unused answer again" (any ((== AnswerUnused) . fst) again)
                cover
                    5
                    "an over run again"
                    (any ((`elem` [RunDone, RunStoppedEarly]) . fst) again)
                zipWith open (inits moments) moments === began

        it "consumes by a command the very item a watch printed" . hedgehog $ do
            moments <- momentsOf <$> forAllWith stepsText genLife
            moment <- forAll (Gen.element moments)
            let root = rootOf moment.member
                named = \case
                    QuestionItem open _ ->
                        fst
                            ( answerKeys
                                open.question.qid
                                (rootOf (answeredBy open.question.qid moment.member))
                            )
                    UnmovedItem answer -> snd (answerKeys answer.question.qid root)
                    LostLead {} -> runKeys root
                    QuietLead _ _ -> runKeys root
                    OverItem {} -> runKeys root
                    ErroredItem {} -> runKeys root
                    -- No command is for one of these.
                    AgentItem {} -> []
                    QuietItem {} -> []
                    PullItem {} -> []
                    SlowCheck {} -> []
                    RoadmapItem {} -> []
                    MainRed _ _ -> []
                    PrNotFound _ -> []
                    ApproverMissing _ -> []
                    SessionsUnread _ _ -> []
                    GitHubUnread _ _ -> []
                printed = itemsIn moment
            filter (\item -> keyOf item `notElem` named item) printed === []

        it "holds a claim for 30 minutes, for its own session alone" $ hedgehog $ do
            item <- forAll genSettled
            wait <- forAll genWait
            session <- forAll (Gen.element [chief', SessionId "older"])
            cover 10 "held" (wait < 1800 && session == chief')
            visible wait [by session (acted TakenCase (keyOf item))] item
                === (wait >= 1800 || session /= chief')

        it "sends an item to the user from its third print on, but never a roadmap item" $ hedgehog $ do
            item <- forAll genItem
            prints <- forAll (Gen.int (Range.linear 0 5))
            let kind = kindOf item
            cover 1 "a roadmap item for long" (kind == RoadmapWaits && prints >= 2)
            map
                (.todo)
                (openAt (hours 1) chief' (replicate prints (by chief' (printOf item))) [item])
                === [if prints < 2 || kind == RoadmapWaits then actOf kind else ShowUser]

    describe "a roadmap item" $ do
        it
            "is printed at most once in 30 minutes, unless an event of the item came between"
            $ hedgehog
            $ do
                steps' <- forAll (Gen.list (Range.linear 0 40) genRoadmapStep)
                let logged = watched steps'
                    prints = [line | line@Envelope {event = Chief (ItemsShown _)} <- logged]
                    pairs = zip prints (drop 1 prints)
                    movedIn (first', second') =
                        or
                            [ first'.seq < line.seq && line.seq < second'.seq
                            | line@Envelope {event = Roadmap (PrSeen item _ _ _)} <- logged
                            , item == lower
                            ]
                    isLong (first', second') = second'.ts >= addUTCTime 1800 first'.ts
                cover 20 "again after a change" (any (not . isLong) pairs)
                cover 20 "again after 30 minutes" (any isLong pairs)
                filter (\pair -> not (isLong pair || movedIn pair)) pairs === []

        it "is printed again once it changed and came back" $
            [ map kindShown (openAt (at 9) chief' (numbered logged) [mergeFirst])
            | let printed = Chief (printOf mergeFirst)
            , logged <-
                [ []
                , [printed]
                , [printed, sighting lower draft, sighting lower CanMerge]
                , [sighting lower CanMerge, printed]
                , [printed, sighting upper draft]
                ]
            ]
                `shouldBe` [[RoadmapWaits], [], [RoadmapWaits], [], []]

        it "is hidden by its print to this session, and by no act" $
            [ visible 0 [by session event] mergeFirst
            | (session, event) <-
                [(chief', printOf mergeFirst), (SessionId "older", printOf mergeFirst)]
                    <> [ (chief', acted act (keyOf mergeFirst))
                       | act <- [SeenCase, TakenCase, ToldCase, MergedCase]
                       ]
            ]
                `shouldBe` [False, True, True, True, True, True]

        it "takes the place of the approved row of its PR, and of no other row or PR" $
            [ [kindOf item | item@PullItem {} <- itemsOf (at 30) (roadmapFacts state prs)]
            | state <- [Approved (Approval headSha (at 10)) [], Conflicting]
            , prs <-
                [ []
                , ["https://github.com/Acme/API/pull/1"]
                , ["https://github.com/acme/api/pull/2"]
                ]
            ]
                `shouldBe` [ [PrApproved]
                           , []
                           , [PrApproved]
                           , [PrConflict]
                           , [PrConflict]
                           , [PrConflict]
                           ]

        it "carries its wake, its PR and the next step" $
            [ itemsOf (at 30) (facts [] [] []) {roadmap = RoadmapNow [(due, next)] prs []}
            | RoadmapItem due _ next <- [mergeFirst]
            , prs <- [prsAt ["https://github.com/acme/api/pull/1"], mempty]
            ]
                `shouldBe` [ [mergeFirst]
                           , [RoadmapItem due Nothing next | RoadmapItem due _ next <- [mergeFirst]]
                           ]

        it "tells of a PR GitHub does not show, unless a run's own reply tells of it" $ do
            let known = Url "https://github.com/acme/api/pull/1"
                hidden = Url "https://github.com/acme/api/pull/99"
                told =
                    (roadmapFacts ChecksRunning [])
                        { roadmap = RoadmapNow [] mempty [known, hidden]
                        }

            [url | PrNotFound url <- itemsOf (at 30) told] `shouldBe` [hidden]

        it "has the time of its own newest event, whatever else is logged" $
            map
                ( \item ->
                    (.ts)
                        <$> lastRoadmapEvent
                            item
                            ( numbered
                                [ sighting lower draft
                                , sighting upper draft
                                , sighting lower CanMerge
                                , Chief (printOf mergeFirst)
                                ]
                            )
                )
                [lower, upper, other]
                `shouldBe` [Just (at 2), Just (at 1), Nothing]

        it
            "keeps a question chief's own while the autonomous mode is on, however often printed"
            $ do
                let item = QuestionItem (openQuestion question Nothing) (ChiefInMode 2 Nothing)
                    printed n = replicate n (by chief' (ItemsShown (pure (shownAs item))))
                [map (.todo) (openAt (at 9) chief' (printed n) [item]) | n <- [0, 1, 2, 5]]
                    `shouldBe` replicate 4 [AnswerInMode]

    describe "keyOf" $ do
        it
            "gives two items two keys, but one to a lost lead however old, and to one text whoever may have it logged"
            $ hedgehog
            $ do
                (a, b) <- forAll ((,) <$> genItem <*> genItem)
                let isOneCause = any (\causes -> all ((`elem` causes) . kindOf) [a, b]) [lostKinds, textKinds]
                cover 50 "two items" (a /= b)
                (keyOf a == keyOf b) === (a == b || isOneCause)

        it "tells one wait of an agent from the next by its start, else by its words" $
            [ keyOf (waits said since) == keyOf (waits "A?" (Just (at 3)))
            | (said, since) <- [("B?", Just (at 3)), ("A?", Just (at 4)), ("A?", Nothing)]
            ]
                <> [keyOf (waits "A?" Nothing) == keyOf (waits "B?" Nothing)]
                `shouldBe` [True, False, False, False]

        it "keeps the key of every kind that wakes chief" $
            [ (kindOf item, digest) | item <- samples, ItemKey (Digest digest) <- [keyOf item]
            ]
                `shouldBe` [ (Question, "7ba1b6bd7df4d025")
                           , (AskedUnlogged, "8ea00f63347da34c")
                           , (AskedInText, "8ea00f63347da34c")
                           , (Dialog, "6f3f4b1cc77dfe56")
                           , (AnswerUnused, "e0a20fa148bc1e97")
                           , (LostLaunched, "a33b4539160b16d1")
                           , (LostOther, "a33b4539160b16d1")
                           , (LostQuiet, "a33b4539160b16d1")
                           , (RunDone, "232d63ddcfea5f63")
                           , (RunStoppedEarly, "6241b67a18404336")
                           , (RunStoppedEarly, "6241b67a18404336")
                           , (TurnFailed, "1f527761e7f9434a")
                           , (QuietUnasked, "7164f723ba523d15")
                           , (QuietAgent, "80982b15c19be2d2")
                           , (QuietSixHours, "4acb8ad5f1c801d8")
                           , (PrMergedUntold, "f03d89731e21c7b1")
                           , (PrConflict, "2df3b439b611930d")
                           , (PrRed, "c13ba564ee96a94c")
                           , (PrWords, "9d52d281705f1e38")
                           , (PrReviewless, "50513641d9f9433c")
                           , (PrBlocked, "ee86adead4651acf")
                           , (PrBehind, "6c8a57700c882335")
                           , (PrApproved, "48c7d5aa1623820d")
                           , (PrCheckSlow, "0dc9e3261c1819f3")
                           , (MainBroken, "97100f76036ead27")
                           , (PrMissing, "e74748e564e94931")
                           , (RoadmapWaits, "4bac19a285f2d62b")
                           , (RoadmapWaits, "a36e80857e50aa7c")
                           , (NoApproverSet, "def8a7e8ceb9e601")
                           , (SessionsBlind, "3d664eddbbe3612e")
                           , (GitHubBlind, "207def02c3c0e0b8")
                           ]

        it "keeps the key of every other spelling of a kind" $
            map
                keyOf
                ( [ PullItem (row state) NotSeen NoRevive
                  | state <-
                        [ ChangesRequested (at 3)
                        , Blocked BehindMain
                        , Approved (Approval headSha (at 3)) [Said Nothing (at 4) Nothing ["wait"]]
                        ]
                  ]
                    <> map ApproverMissing [NotOneLogin, IsTheAgent]
                )
                `shouldBe` map
                    (ItemKey . Digest)
                    [ "49e3f17dc92cf238"
                    , "6c8a57700c882335"
                    , "98cee99df580fdca"
                    , "af3a513bedfd3612"
                    , "6c38eb7058f14ed4"
                    ]

        it "tells a 10x's merged PR from the same once the run went on again" $
            [ [ keyOf item
              | item@PullItem {} <-
                    items (hours 1) (alive Resting) [root] [pullOf root (Merged (at 20))]
              ]
                == [keyOf item | item@PullItem {} <- itemsOfMerged (by10x [])]
            | root <- [by10x [note], by10x [stopped, OfEngine (Reopened "go on")]]
            ]
                `shouldBe` [True, False]

        it "gives two questions a reopen brings back two keys" $ do
            let second = QId (runId "r1") 4
                both =
                    asked
                        <> [asksWhich second Ask.Pick Itself, OfQuestion (Forwarded second TheUser)]
                keys =
                    [ keyOf item
                    | item@QuestionItem {} <-
                        items (at 9) [] [owner (both <> [stopped, OfEngine (Reopened "go on")])] []
                    ]
            (length keys, distinct keys) `shouldBe` (2, 2)

        it
            "keeps the key of an unused answer when older words on its question are retired"
            $ do
                let words' about replaces =
                        OfNote (Instructed (Instruction RuleInstruction (verbatim "B") about) replaces)
                    unused events =
                        [ keyOf item
                        | item@(UnmovedItem _) <- items (hours 1) (alive Resting) [owner events] []
                        ]
                    before' =
                        [ asksWhich question Ask.Pick Itself
                        , OfQuestion (Forwarded question TheUser)
                        , words' (Just (About question (Chose "B"))) Nothing
                        , theAnswer question
                        ]
                length (unused before') `shouldBe` 1
                unused (before' <> [words' Nothing (Just 4)]) `shouldBe` unused before'

        it
            "tells a question of a child from the same once a void took its task's park back"
            $ do
                let qid = QId (runId "c1") 9
                    childAsks =
                        [ spawned
                        , asksWhich qid Ask.Pick (ChildRun (runId "c1"))
                        , OfQuestion (Forwarded qid TheUser)
                        ]
                    parked = childAsks <> [OfWorkgraph (TaskMoved (refTo "t1") (Parked "later" Nothing))]
                    questions events =
                        [ keyOf (QuestionItem open ChiefOnPermission)
                        | open <- openQuestions (rootOf (tenX events []))
                        ]
                map
                    (length . questions)
                    [childAsks, parked, parked <> [OfEngine (Voided 7 "go on")]]
                    `shouldBe` [1, 0, 1]
                questions childAsks == questions (parked <> [OfEngine (Voided 7 "go on")])
                    `shouldBe` False

    describe "shownAs" $
        it "keeps what an item was beside its key, which hashes just that" $
            hedgehog $ do
                item <- forAll genItem
                let kept = shownAs item
                kept.item === keyOf item
                ItemKey (digestOf kept.about) === kept.item
                kept.run === ((.run) <$> rootIn item)

    it "names an act for every kind, and leaves two alone" $
        filter ((== LeaveAlone) . actOf) [minBound ..]
            `shouldBe` [AgentAtWork, PrWaiting]

    describe "shownForPr" $
        it "tells an item about a PR, however its URL is written, from any other" $
            [ shownForPr [by chief' (ItemsShown (pure (shownAs item)))] url (keyOf item)
            | item <-
                [ PullItem (row Conflicting) NotSeen NoRevive
                , SlowCheck (row ChecksRunning) NotSeen NoRevive
                , LostLead r1 3 NoRevive
                ]
            , url <-
                map
                    Url
                    ["https://github.com/Acme/API/pull/1", "https://github.com/acme/api/pull/2"]
            ]
                `shouldBe` [True, False, True, False, False, False]

    describe "resolved" $ do
        it "takes a start only one shown item has, and names the choices of any other" $
            map
                (resolved (map (by chief') [shownKeys, acted SeenCase two]) . handle)
                ["ab0", "ab", "c"]
                `shouldBe` [ Right one'
                           , Left (Ambiguous (one' :| [two]))
                           , Left (Unknown [one'])
                           ]

        it "names an item again once a later act reopened it" $
            resolved
                (map (by chief') [shownKeys, acted SeenCase two, acted RevivedCase two])
                (handle "c")
                `shouldBe` Left (Unknown [one', two])
  where
    lead = LostLead r1 3 OnUsersWord
    kindShown showing = kindOf (snd (NonEmpty.head showing.items))
    itemsOfMerged root = items (hours 1) (alive Resting) [root] [pullOf root (Merged (at 20))]
    handle = Handle . knownNonBlank
    one' = ItemKey (Digest "ab00000000000000")
    two = ItemKey (Digest "ab10000000000000")
    shownKeys = ItemsShown ((\key -> Shown key [] Nothing Nothing) <$> one' :| [two])
    genItem = Gen.element samples
    -- Those an act of chief hides.
    genSettled = Gen.element (filter ((/= RoadmapWaits) . kindOf) samples)
    lostKinds = [LostLaunched, LostOther, LostQuiet]
    textKinds = [AskedInText, AskedUnlogged]
    waits said since = AgentItem r1 (agent (Asking said) since) False
    quiets now' sessions members =
        [ kind
        | kind <- shown now' sessions members
        , kind `elem` [QuietUnasked, QuietAgent, QuietSixHours]
        ]
    with10x dropped =
        foldl
            (flip (logging leadSession))
            (tenX (OfWorkgraph (TaskMoved (refTo "t1") (InReview one)) : dropped) [])
            (sessionBy (ByInit Nothing) : finished)
    atConfirm = [OfEngine (Overridden (StateName "confirm") "a test's plan")]
    quietRuns sessions members =
        [root.run | QuietItem root _ _ _ _ _ <- items (hours 7) sessions members []]
    -- The lead's session after a /clear: it leads the run, and binds nothing.
    cleared' = (SessionId "b", sessionBy (ByHarness Clear))
    cleared name = led (runId name) start [cleared']
    clearedTwice =
        led (runId "r1") start [cleared', (SessionId "c", sessionBy (ByHarness Clear))]
    restingLong name = (live name Resting) {since = Just (at 9)}
    childAwaits awaited =
        OfWorkgraph
            ( HandedBack
                (runId "c1")
                (Just (refTo "t1"))
                (Awaits awaited (oneLine "https://pr/1"))
            )
    genLines = Gen.list (Range.constant 0 4) (Gen.element (note : wakeTurn))
    -- Its wake and the end of its turn.
    wakeTurn = [woken, armed]
    armed = Observed (WakeArmed (Quiet 1860))
    -- What a sweep in another run logs of a gap of this one.
    gapSweep =
        [ OfGap (GapSourced 2 minBound)
        , OfGap (GapSame 2 (EventRef (runId "r2") 2))
        , OfGap (GapMoved 2 (Close (WontFix (oneLine "no"))))
        ]
    -- One whose wake got it to go on.
    helped = [note, woken, note, armed]
    lostKeys root = map keyOf (items (hours 1) [] [root] [])
    failures events =
        [ item | item@ErroredItem {} <- items (hours 1) (alive Resting) [owner events] []
        ]
    asked = [asksWhich question Ask.Pick Itself, OfQuestion (Forwarded question TheUser)]
    answered =
        asked
            <> [ OfQuestion
                    (Event.Answered question (Chose "A") TheUser (UserSaid (verbatim "K2 A")))
               ]
    question = QId (runId "r1") 2
    theRun = Set.singleton (runId "r1")
    distinct xs = length (Set.fromList xs)
    relayedTo successor =
        led
            (runId "r1")
            start
            [(leadSession, handover), (successor, sessionBy (ByInit Nothing))]

failed, woken :: Event
failed = Observed (AgentErrored Main RateLimited "limit")
woken = Observed (WakeChecked (Woke Silent) (Quiet 1860))

-- | What may happen to a run and its session.
data Step
    = Asks
    | Forwards
    | IsAnswered
    | GetsWords
    | WordsRetired
    | Voids Newest
    | Notes
    | Fails
    | -- | Its wake starts a turn, which fails.
      FailsAwoken
    | HandsOver
    | Stops
    | IsClosed
    | IsReopened
    | Finishes
    | Dies
    | Resumes
    | IsTakenOver
    | -- | A new session starts in its worktree, and does not bind it.
      IsJoined
    deriving stock (Eq, Show)

-- | A line to void, by what it is.
data Newest = AnAnswer | SomeWords | AStop | AReopen | AFinish | ANote
    deriving stock (Bounded, Enum, Eq, Show)

{- | A run after a step, the last session that ran for it and whether it still
does, and the line of the failure its last turn is down to, if it failed.
-}
data Moment = Moment
    { member :: Member
    , session :: SessionId
    , runs :: Bool
    , failure :: Maybe Natural
    }
    deriving stock (Show)

-- | What happened to a run, and the run just after each.
type Life = [(Step, Moment)]

momentsOf :: Life -> [Moment]
momentsOf life = begun : map snd life

stepsText :: Life -> String
stepsText = show . map fst

begun :: Moment
begun = Moment (owner []) leadSession True Nothing

{- | Steps that can happen: a dead session writes nothing, and the run's own rules
refuse some.
-}
genLife :: Gen Life
genLife = Gen.int (Range.linear 10 30) >>= grown begun
  where
    grown moment = \case
        0 -> pure []
        left -> do
            happened <-
                Gen.frequency
                    [ (weight step, pure (step, new))
                    | step <- steps
                    , Just new <- [after step moment]
                    ]
            (happened :) <$> grown (snd happened) (left - 1)

steps :: [Step]
steps =
    [ Asks
    , Forwards
    , IsAnswered
    , GetsWords
    , WordsRetired
    , Notes
    , Fails
    , FailsAwoken
    , HandsOver
    , Stops
    , IsClosed
    , IsReopened
    , Finishes
    , Dies
    , Resumes
    , IsTakenOver
    , IsJoined
    ]
        <> map Voids [minBound ..]

-- | Those that end or begin a cause come more often.
weight :: Step -> Int
weight = \case
    Asks -> 3
    Forwards -> 16
    IsAnswered -> 16
    Voids _ -> 3
    IsReopened -> 6
    Dies -> 8
    Resumes -> 8
    GetsWords -> 1
    WordsRetired -> 1
    Notes -> 1
    Fails -> 1
    FailsAwoken -> 1
    HandsOver -> 1
    Stops -> 1
    IsClosed -> 1
    Finishes -> 1
    IsTakenOver -> 1
    IsJoined -> 1

after :: Step -> Moment -> Maybe Moment
after step moment = case step of
    Asks -> byLead (asksWhich (QId (runId "r1") (newest.seq + 1)) Ask.Pick Itself)
    Forwards -> (\qid -> byLead (OfQuestion (Forwarded qid TheUser))) =<< lastAsked
    IsAnswered ->
        (\open -> outside (theAnswer open.question.qid))
            =<< listToMaybe (openQuestions root)
    GetsWords -> (\qid -> outside (words' (Just qid) Nothing)) =<< lastAsked
    WordsRetired -> outside . words' Nothing . Just =<< lastOf isWords
    Voids named ->
        (\n -> outside (OfEngine (Voided n "a mistake"))) =<< lastOf (isNewest named)
    Notes -> byLead note
    Fails -> (\now' -> now' {failure = Just (newest.seq + 1)}) <$> byLead failed
    FailsAwoken ->
        (\now' -> now' {failure = moment.failure <|> Just (newest.seq + 2)})
            <$> (inTurn failed =<< byLead woken)
    HandsOver -> byLead handover
    Stops -> byLead stopped
    IsClosed -> outside (OfEngine (Stopped (Stop ClosedByChief "gone")))
    IsReopened -> outside (OfEngine (Reopened "go on"))
    Finishes ->
        foldM (flip inTurn) moment finished
    Dies -> if moment.runs then Just moment {runs = False} else Nothing
    Resumes -> starts moment.session (ByHarness Resumed)
    IsTakenOver -> starts new (ByInit Nothing)
    IsJoined -> starts new (ByHarness Startup)
  where
    root = rootOf moment.member
    logged = root.logged
    newest = NonEmpty.last logged
    new = SessionId ("s" <> tshow newest.seq)
    byLead event = inTurn event moment
    inTurn event from = if from.runs then logs from.session event from else Nothing
    outside event = logs chief' event moment
    starts session trigger =
        if moment.runs
            then Nothing
            else logs session (sessionBy trigger) moment {session, runs = True}
    logs by' event from
        | takes event from.member =
            Just from {member = logging by' event from.member, failure = Nothing}
        | otherwise = Nothing
    lastAsked =
        listToMaybe
            [asking.question.qid | OfQuestion (Asked asking _) <- map (.event) newestFirst]
    lastOf is = listToMaybe [line.seq | line <- newestFirst, is line.event]
    newestFirst = reverse (keptLines root)
    isNewest = \case
        AnAnswer -> \case OfQuestion Event.Answered {} -> True; _ -> False
        SomeWords -> isWords
        AStop -> \case OfEngine (Stopped _) -> True; _ -> False
        AReopen -> \case OfEngine (Reopened _) -> True; _ -> False
        AFinish -> (== last finished)
        ANote -> (== note)
    isWords = \case OfNote (Instructed _ _) -> True; _ -> False
    words' qid =
        OfNote
            . Instructed
                (Instruction RuleInstruction (verbatim "B") ((`About` Chose "B") <$> qid))

-- | Whether the run takes this line, a void too.
takes :: Event -> Member -> Bool
takes event member' =
    isRight . replay (flowGraph EngineerFlow) $
        logged <> pure (lineOf (runId "r1") next event)
  where
    logged = (rootOf member').logged
    next = (NonEmpty.last logged).seq + 1

answeredBy :: QId -> Member -> Member
answeredBy = logging chief' . theAnswer

theAnswer :: QId -> Event
theAnswer qid =
    OfQuestion
        (Event.Answered qid (Chose "A") TheUser (UserSaid (verbatim "A")))

-- | 20 minutes after its last line, so every wait for an item to show is over but none that makes one old.
nowIn :: Moment -> UTCTime
nowIn moment = addUTCTime 1200 (NonEmpty.last (rootOf moment.member).logged).ts

itemsIn :: Moment -> [Item]
itemsIn moment =
    [ item
    | item <- items (nowIn moment) sessions [moment.member] []
    , actOf (kindOf item) /= LeaveAlone
    ]
  where
    sessions =
        [ LiveSession
            { id = moment.session
            , activity = Resting
            , title = Nothing
            , since = Nothing
            }
        | moment.runs
        ]

{- | An item's cause, told with no key: the same one in two moments next to each
other is one cause that went on.
-}
what :: Moment -> Item -> (Kind, Text)
what moment item = (kindOf item,) $ case item of
    QuestionItem open _ -> qidText open.question.qid
    UnmovedItem answer -> qidText answer.question.qid <> " " <> tshow answer.line
    ErroredItem {} -> tshow moment.failure
    OverItem over _ _ _ -> case over.ending of
        EndFinished -> foldMap (qidText . (.qid)) over.asks
        EndStopped _ -> ""
    AgentItem {} -> ""
    LostLead {} -> ""
    QuietLead _ _ -> ""
    QuietItem {} -> ""
    PullItem {} -> ""
    SlowCheck {} -> ""
    RoadmapItem {} -> ""
    MainRed _ _ -> ""
    PrNotFound _ -> ""
    ApproverMissing _ -> ""
    SessionsUnread _ _ -> ""
    GitHubUnread _ _ -> ""

-- | Whether chief may archive, of each item that says so.
archivables :: [Item] -> [Bool]
archivables = mapMaybe $ \case
    QuietItem _ _ _ _ _ may -> Just may
    OverItem _ _ _ may -> Just may
    QuestionItem _ _ -> Nothing
    AgentItem {} -> Nothing
    UnmovedItem _ -> Nothing
    LostLead {} -> Nothing
    QuietLead _ _ -> Nothing
    ErroredItem {} -> Nothing
    PullItem {} -> Nothing
    SlowCheck {} -> Nothing
    RoadmapItem {} -> Nothing
    MainRed _ _ -> Nothing
    PrNotFound _ -> Nothing
    ApproverMissing _ -> Nothing
    SessionsUnread _ _ -> Nothing
    GitHubUnread _ _ -> Nothing

-- | Each state of a PR that wakes chief, and as what.
wakes :: [(PullState, Kind)]
wakes =
    [ (Merged (at 20), PrMergedUntold)
    , (Conflicting, PrConflict)
    , (Red ("ci-ok" :| []), PrRed)
    , (ChangesRequested (at 20), PrWords)
    , (Commented (at 20), PrWords)
    , (Ready, PrReviewless)
    , (Blocked ByRule, PrBlocked)
    , (Blocked BehindMain, PrBehind)
    , (Approved (Approval headSha (at 10)) [], PrApproved)
    ]

-- | The other states.
silent :: [PullState]
silent =
    [Closed, Draft, ChecksRunning, CheckMissing ("ci-ok" :| [])]
        <> map OtherBase [minBound ..]
        <> map Held [minBound ..]

pull :: PullState -> PullNow
pull = pullOf (owner (ready one))

pullOf :: Member -> PullState -> PullNow
pullOf root state = PullNow (PullRead (rootOf root) one (Found headSha state)) Nothing

owner :: [Event] -> Member
owner = ledRun "r1"

-- | A stopped run whose session runs under this harness, with this transcript.
startedAs :: Text -> Maybe FilePath -> Member
startedAs harness transcript = Read lineage {logged = rebound <$> lineage.logged}
  where
    lineage = rootOf (owner [stopped])
    rebound line = case line.event of
        OfEngine (SessionStarted (Session _ _ dir trigger model)) ->
            line
                { event =
                    OfEngine
                        ( SessionStarted
                            (Session (Harness harness) (absolutePath <$> transcript) dir trigger model)
                        )
                }
        _ -> line

-- | A run this kernel does not read, which this session led.
unreadBy :: Text -> UnreadRoot
unreadBy session =
    unreadRoot
        (runId "u1")
        ["{\"type\":\"session_started\",\"session_id\":\"" <> session <> "\"}"]

by10x :: [Event] -> Member
by10x = ofFlow TenX

-- | The run @r1@ of this flow, every line of it by the session that leads it.
ofFlow :: LedFlow -> [Event] -> Member
ofFlow flow = led (runId "r1") start {Event.flow = Leads flow} . map (leadSession,)

handover :: Event
handover =
    HandedOver (Handover Context (verbatim "half") (pure (verbatim "rest")) mempty)

chief' :: SessionId
chief' = SessionId "chief"

alive :: Activity -> [LiveSession]
alive activity = [live "a" activity]

facts :: [LiveSession] -> [Member] -> [PullNow] -> Facts
facts sessions members pulls =
    Facts
        { chief = chief'
        , chiefRun = runId "c1"
        , launched = mempty
        , launchedHere = mempty
        , members
        , unreadRoots = []
        , listing = allTold sessions
        , github = GitHub (Approver (Login "maria")) [] pulls Nothing
        , roadmap = RoadmapNow [] mempty []
        }

-- | A run whose PR stands so, while the lower item of the roadmap has the PR at these URLs.
roadmapFacts :: PullState -> [Text] -> Facts
roadmapFacts state urls =
    (facts (alive Resting) [owner (ready one)] [pull state])
        { roadmap = RoadmapNow [] (prsAt urls) []
        }

prsAt :: [Text] -> Map ItemId PrAddress
prsAt urls = Map.fromList [(lower, address) | Just address <- map (prAddress . Url) urls]

data RoadmapStep = Later NominalDiffTime | Logged Event
    deriving stock (Show)

genRoadmapStep :: Gen RoadmapStep
genRoadmapStep =
    Gen.choice
        [ Later <$> Gen.element [10, 600, 1799, 1800]
        , Logged
            <$> (sighting <$> Gen.element [lower, upper] <*> Gen.element [draft, CanMerge])
        , Logged . Chief . (`acted` keyOf mergeFirst)
            <$> Gen.element [SeenCase, TakenCase, ToldCase]
        ]

-- | The log of chief's run after these steps, with a watch that looks after each of them.
watched :: [RoadmapStep] -> [Envelope]
watched = snd . foldl' step (at 0, [])
  where
    step (now, logged) = \case
        Later wait -> let then' = addUTCTime wait now in (then', look then' logged)
        Logged event -> (now, look now (append now event logged))
    look now logged
        | null (openAt now chief' logged [mergeFirst]) = logged
        | otherwise = append now (Chief (printOf mergeFirst)) logged
    append now event logged =
        logged
            <> [ (inSession chief' (lineOf run (fromIntegral (length logged)) event)) {ts = now}
               ]

-- | These events of chief's session, a second apart.
numbered :: [Event] -> [Envelope]
numbered = zipWith (\n -> inSession chief' . lineOf run n) [0 ..]

sighting :: ItemId -> UnmergedPr -> Event
sighting item = Roadmap . PrSeen item onePr sha . SeenUnmerged

printOf :: Item -> ChiefEvent
printOf = ItemsShown . pure . shownAs

-- | Every session that runs, all of them told.
allTold :: [LiveSession] -> Sessions
allTold = AllTold . running "/t"

-- | Only these sessions told, since the start.
notAllTold :: [LiveSession] -> Sessions
notAllTold = NotAllTold (at 0) "why"

items :: UTCTime -> [LiveSession] -> [Member] -> [PullNow] -> [Item]
items now sessions members = itemsOf now . facts sessions members

kinds :: UTCTime -> [LiveSession] -> [Member] -> [PullNow] -> [Kind]
kinds now sessions members = map kindOf . items now sessions members

shown :: UTCTime -> [LiveSession] -> [Member] -> [Kind]
shown now sessions members = kinds now sessions members []

hours, days :: NominalDiffTime -> UTCTime
hours n = addUTCTime (n * 3600) (at 0)
days = hours . (* 24)

-- | Chief acted so on this item.
acted :: ActCase -> ItemKey -> ChiefEvent
acted act item = Acted (actOn (pure item) act)

-- | A line of chief's run, logged at the start by this session.
by :: SessionId -> ChiefEvent -> Envelope
by session = inSession session . lineOf run 0 . Chief

-- | Chief told the lead of 'r1' to go on, this many seconds from the start.
toldLead :: NominalDiffTime -> Envelope
toldLead wait = toldAt wait (LeadOf r1.run leadAddress) []

-- | Chief sent a message for these items, this many seconds from the start.
toldAt :: NominalDiffTime -> Receiver -> [ItemKey] -> Envelope
toldAt wait to about =
    (by chief' (Acted (Did (Told to (verbatim "go on")) about)))
        { ts = addUTCTime wait (at 0)
        }

leadAddress :: Address
leadAddress = Address "uds:/a"

-- | An agent at rest for 6 hours, its last progress this many seconds from the start.
sixHoursQuiet :: NominalDiffTime -> Item
sixHoursQuiet wait =
    QuietItem r1 leadSession (StillSixHours progress) progress (Idle Nothing) False
  where
    progress = addUTCTime wait (at 0)

visible :: NominalDiffTime -> [Envelope] -> Item -> Bool
visible wait logged item = not (null (openAt (addUTCTime wait (at 0)) chief' logged [item]))

genWait :: Gen NominalDiffTime
genWait = Gen.element [0, 899, 900, 1799, 1800, 21599, 21600, 90000]
