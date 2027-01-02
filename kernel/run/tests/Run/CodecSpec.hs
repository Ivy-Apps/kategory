{- | An envelope as an @events@ row and back, the @runs@ row of a run's
first event, and the payload's JSON: its bytes, its laws and its spellings.
-}
module Run.CodecSpec (spec) where

import Control.Monad (join)
import Data.Aeson (Object, Value (..), encode, toJSON, withObject, (.:))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither)
import Data.Char (isAsciiLower, isDigit)
import Data.Either (isRight)
import Data.Foldable (for_, toList, traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Data.Text.Lazy.Encoding qualified as Lazy
import Data.Time (UTCTime (..), fromGregorian)
import Engine.Graph.Flow (scopePath, unqualify)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Graph.Stored.Step.Fuel (Outcome (..))
import Engine.Graph.Stored.Waiting (Waiting (..))
import Engine.Run.Codec (
    causeText,
    handoverReasonText,
    tokenWordName,
    waitingText,
 )
import Engine.Run.Stored.Child (
    Child (..),
    Said (..),
    Stop (..),
    StopCause (..),
    StopReason (..),
 )
import Engine.Run.Stored.Concern (Concern (..))
import Engine.Run.Stored.Decision (DecidedBy (..), Decision (..))
import Engine.Run.Stored.Event (
    EngineEvent (..),
    Note (..),
    RefusalCode (..),
    Session (..),
    Start (..),
 )
import Engine.Run.Stored.Principal (
    ChildTask (..),
    Link (..),
    Op (..),
    Parent (..),
    Principal (..),
 )
import Engine.Run.Stored.Span (
    AgentGone (..),
    Checkout (..),
    HandoverReason (..),
    Harness (..),
    Model (..),
    ModelId (..),
    Provider (..),
    Response (..),
    SpanEnding (..),
    SpanOrigin (..),
    SpanStart (..),
    TokenWord (..),
    Told (..),
    Usage (..),
    unreported,
 )
import Engine.Run.Stored.Weight (Weight (..))
import Engine.Store.EventRow (EventRow (..))
import Engine.Store.EventRow qualified as Row
import Engine.Store.RunRow (RunRow (..))
import Engine.Store.Upcast (Cause (..), DropReason (..), shipped)
import Engine.Testlib.SpanGen (genResponse)
import Facts.Delivery.Api (Outcome (..))
import Facts.Feedback.Api (FeedbackEvent (..), Sentiment (..))
import Facts.Gaps.Api (
    Closure (..),
    Evidence (..),
    Gap (..),
    GapArea (..),
    GapEvent (..),
    GapKind (Kernel),
    GapMove (..),
    Severity (..),
    gapKindText,
    gapSourceText,
    severityText,
 )
import Facts.Gaps.Api qualified as Gap
import Facts.Gaps.Testlib.GapGen (bareGap, gapText)
import Facts.Notes.Api (
    About (..),
    Cited (..),
    Instruction (..),
    InstructionKind (..),
    Message (..),
    MessageId (..),
    NoteEvent (..),
    Origin (..),
    Piece (..),
    RankedBy (..),
    Retier (MergedUnder, Ranked),
    StopgapAt (..),
    lineSpan,
 )
import Facts.Notes.Api qualified as Note (Fact (..), Retier (Fixed))
import Facts.Notes.Testlib.StopgapGen (stopgapKey)
import Facts.Planning.Api (Outcome (..), PlanningEvent (..))
import Facts.Questions.Api (
    Above (..),
    Asker (..),
    Asking (..),
    Basis (..),
    Decider (..),
    Kind (..),
    Need (..),
    Proof (..),
    ProofSource (..),
    Proposal (..),
    Question (..),
    QuestionEvent (..),
    questionKindName,
 )
import Facts.Review.Api (
    AttrState (..),
    Filter (..),
    Hunk (..),
    Lane (..),
    Location (..),
    LockedReviewer (..),
    Outcome (..),
    Placed (..),
    Repair (..),
    ReviewEvent (..),
    Reviewer (..),
    ReviewerId (..),
    ReviewerMove (..),
    Slot (..),
    TestMarks (..),
    Tier (..),
    Tiered (..),
    atLine,
    categoryCaseText,
    changeCaseText,
    confidenceText,
    dropReasonCaseText,
    noFacts,
    noMarks,
    render,
    repairCaseText,
    severityName,
    sourceKindText,
    sourceOriginText,
 )
import Facts.Review.Api qualified as Cause (
    LaneSlot (..),
    Listing (..),
    Owner (..),
 )
import Facts.Review.Api qualified as Conversation (
    Association (..),
    Author (..),
    BotComment (..),
    Conversation (..),
    Reason (..),
    Visibility (..),
 )
import Facts.Review.Api qualified as Log
import Facts.Review.Api qualified as Review
import Facts.Review.Api qualified as Verification (
    FixVerdict (..),
    Reach (..),
    Verification (..),
    VerifierGroup (..),
    fixVerdictCaseText,
    verificationCaseText,
 )
import Facts.Review.Testlib.CauseGen (causeId)
import Facts.Review.Testlib.ConversationGen (limiterConversation)
import Facts.Review.Testlib.Fixtures qualified as Review
import Facts.Review.Testlib.ReviewerGen (genFacts, genPlaced, genTier)
import Facts.Review.Testlib.ShardGen (genShard, plannedShard)
import Facts.Roadmap.Api qualified as Roadmap (
    Change (..),
    Item (..),
    RoadmapEvent (..),
    Role (..),
    Seen (..),
    Source (..),
    UnmergedPr (..),
    Until (..),
    Why (..),
 )
import Facts.Roadmap.Testlib.Fixtures qualified as Roadmap (
    building,
    changed,
    failed,
    itemOf,
    itemWith,
    leftOpenThere,
    lower,
    needsUser,
    onePr,
    other,
    otherSha,
    prSet,
    sha,
    takenOut,
    upper,
    userDid,
 )
import Facts.Workgraph.Api (
    DepsEdit (..),
    EpicMove (..),
    Outcome (..),
    Slice (..),
    SliceJob (..),
    SliceMove (..),
    TaskState (..),
    WorkgraphEvent (..),
    engineers,
    taskStateKind,
 )
import Facts.Workgraph.Testlib.SliceGen (genTaskState)
import Hedgehog (
    Gen,
    LabelName,
    annotate,
    assert,
    cover,
    failure,
    forAll,
    label,
    tripping,
    (===),
 )
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Chief.Data.Stored.Event qualified as Chief
import Processes.Handbacks.Data.Stored.Refusal (Refusal (..), refusalCaseText)
import Processes.Handover.Data.Stored.Handout (Handout (..))
import Processes.Handover.Data.Stored.Handover (Handover (..))
import Processes.Handover.Data.Stored.SelfResume (
    Launch (..),
    RelayRefusal (..),
    SelfResume (..),
    SpawnRefusal (..),
    Successor (..),
    Tokens (..),
    relayRefusalText,
    spawnRefusalText,
 )
import Processes.Hooks.Data.Stored.Denial (
    Denial (..),
    DeniedCall (..),
    Denier (..),
    GuardName (..),
    RuleName (..),
    ToolCallId (..),
    ToolName (..),
    Verdict (..),
 )
import Processes.Hooks.Data.Stored.Observation (
    ErrorKind (..),
    FlagName (..),
    InputRepair (..),
    Observation (..),
    Quiet (..),
    SessionEndReason (..),
    WakeDecision (..),
    WakeReason (..),
    errorKindText,
    sessionEndReasonText,
 )
import Run.Catalog (AnyOutcome, outcome)
import Run.Codec (
    Decoded (..),
    RetiredEvent (..),
    UnknownEvent (..),
    decodeRow,
    dumpLine,
    eventRow,
    runRow,
 )
import Run.Event (
    Envelope (..),
    Event (..),
    Source (..),
    eventType,
    labelsOf,
    stepTook,
    tookIn,
 )
import Run.Testlib.EventGen (
    actOn,
    answeredHere,
    corrected,
    genDecider,
    genEnvelope,
    genInstruction,
    genItem,
    provenBy,
 )
import Run.Testlib.LogLines (line, unlabelled, untiered)
import Run.Testlib.ObservationGen (aWait)
import Run.Testlib.Outcomes (pickOf)
import Run.Testlib.Payload.Fixtures (dropping, retiring)
import Run.Testlib.RunGen (securityScope)
import Run.Testlib.SessionGen (genStart, launchIn, runLabels)
import Shared.Artifact (sha256Of)
import Shared.Stored.Artifact (
    Artifact (File),
    FileArtifact (..),
    FileKind (Plan),
    FileRef (..),
    Size (..),
    UrlKind (Pr),
    fileKindText,
    urlKindText,
 )
import Shared.Stored.Artifact qualified as Registry (Artifact (Url))
import Shared.Stored.Codec (repeatedKeys)
import Shared.Stored.FilePath (lineFrom, parsePath)
import Shared.Stored.FlowName (
    FlowName (..),
    LedFlow (..),
    ReviewedFlow (..),
    flowText,
 )
import Shared.Stored.Fuel (Fuel (..), fuelName)
import Shared.Stored.Id (
    AgentId (..),
    Digest (..),
    EventId (..),
    EventRef (..),
    Key (..),
    SessionId (..),
    SpanId (..),
    TaskRef (..),
    parseShardId,
    parseSliceId,
 )
import Shared.Stored.LineCounts (LineCounts (..), Lines (..))
import Shared.Stored.PlanFile qualified as Chief (PlanFile (..))
import Shared.Stored.Problem (Problem (..))
import Shared.Stored.QId (QId (..))
import Shared.Stored.Quote qualified as Verification (Quote (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.RequirementId (Version (..))
import Shared.Stored.StepArtifact (
    Base (..),
    Branch (..),
    Check (..),
    Commit (..),
    DraftPr (..),
    Judgement (..),
    Label (..),
    Picks (..),
    PlanCall (..),
    Repo (..),
    ReviewTarget (..),
    RunFlow (..),
    Sha (..),
    Shape (..),
    Task (..),
    TaskId (..),
    Url (..),
    VerdictKey (..),
    areaName,
    judgementName,
    planName,
    shellPath,
    topicText,
 )
import Shared.Stored.StepArtifact qualified as Artifact (Task (..))
import Shared.Stored.Tier (Tier (Archive, Core, Useful))
import Shared.Stored.Trigger (StartSource (Startup), Trigger (..))
import Shared.Stored.Trigger qualified as Trigger
import Shared.Testlib.Golden (golden)
import Shared.Testlib.JsonGen (genJson, genObject)
import Shared.Testlib.Spelled (
    absolutePath,
    epicNamed,
    ijson,
    listedOf,
    oneLine,
    replacing,
    requirementId,
    runId,
    shardId,
    sliceId,
    spelled,
    titled,
    uri,
    verbatim,
 )
import Shared.Testlib.TaskFixtures (plainTask)
import Shared.Testlib.TextGen (genText)
import Test.Hspec (
    Expectation,
    HasCallStack,
    Spec,
    describe,
    it,
    shouldBe,
    shouldSatisfy,
 )
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "Run.Codec" $ do
    -- Enough cases that every event type, about 30, is drawn some 30 times.
    modifyMaxSuccess (const 1000) $ do
        it "envelope_row_round_trips: every event type's row decodes to it" . hedgehog $ do
            e <- forAll genEnvelope
            label (typeOf e)
            tripping e eventRow (known . decodeRow shipped)

        it
            "dump_line_round_trips: state dump's line of a row reads back as its envelope"
            . hedgehog
            $ do
                e <- forAll genEnvelope
                label (typeOf e)
                tripping e encodeLine decodeLine

        it
            "review_start_round_trips: either review flow's start reads back as that flow"
            . hedgehog
            $ do
                e <- forAll genEnvelope
                Start _ notes principal interface dir repo began <- forAll genStart
                reviewed <- forAll (Gen.enumBounded :: Gen ReviewedFlow)
                cover 10 "review" (reviewed == Review)
                cover 10 "pr-review" (reviewed == PrReview)
                let flow = Reviews reviewed (ReviewsFrom (Branch "main"))
                tripping
                    e
                        { event = OfEngine (Started (Start flow notes principal interface dir repo began))
                        }
                    eventRow
                    (known . decodeRow shipped)

        it "writes_no_duplicate_key: no object of a payload repeats a key, at any depth"
            . hedgehog
            $ do
                e <- forAll genEnvelope
                label (typeOf e)
                repeatedKeys (eventRow e).payload === Right []

        it "decodes_any_object_under_its_type: as an event of that type, or as unknown"
            . hedgehog
            $ do
                e <- forAll genEnvelope
                label (typeOf e)
                payload <-
                    forAll $
                        Gen.choice
                            [ atSomeObject nearby (payloadValue (eventRow e).payload)
                            , Object <$> genObject
                            ]
                let row = (eventRow e) {Row.payload = jsonText payload}
                case decodeRow shipped row of
                    Known decoded -> do
                        cover 10 "known" True
                        decodeRow shipped (eventRow decoded) === Known decoded
                    Retired _ -> do
                        annotate "a row of a type this kernel writes read as retired"
                        failure
                    Unknown u -> do
                        cover 10 "unknown" True
                        u === unknownOf row

        it
            "ignores_an_extra_key: an event's payload with a key more, at any depth, reads as the event"
            . hedgehog
            $ do
                e <- forAll genEnvelope
                label (typeOf e)
                -- No key the codec reads starts with x_.
                key <- forAll (Key.fromText . ("x_" <>) <$> genText)
                extra <- forAll genJson
                payload <-
                    forAll
                        ( atSomeObject
                            (pure . KeyMap.insert key extra)
                            (payloadValue (eventRow e).payload)
                        )
                decodeRow shipped (eventRow e) {Row.payload = jsonText payload} === Known e

        it
            "reads_no_labels_key_as_none: a payload with its labels left out reads as the event with none"
            . hedgehog
            $ do
                e <- forAll genEnvelope
                cover 1 "labelled" . not . Set.null . labelsOf $ e.event
                let row = eventRow e
                    keyless = without "labels" row.payload
                decodeRow shipped row {Row.payload = jsonText keyless}
                    === Known e {event = unlabelled e.event}

        it
            "reads_no_tier_key_as_useful: a note or artifact written before tiers reads as useful"
            . hedgehog
            $ do
                item <- forAll genItem
                e <- (\e -> e {event = item}) <$> forAll genEnvelope
                let row = eventRow e
                    keyless = without "tier" row.payload
                decodeRow shipped row {Row.payload = jsonText keyless}
                    === Known e {event = untiered item}

        it
            "keeps_who_decided_an_answer: the mark round trips, and the line without its key is the in-session answer's"
            . hedgehog
            $ do
                e <- forAll genEnvelope
                decider <- forAll genDecider
                cover 15 "in the session" (decider == InAgentSession)
                cover 15 "the user, through chief" $ case decider of
                    UserSaid _ -> True
                    _ -> False
                cover 5 "chief, on an instruction" $ case decider of
                    ByProof Proof {foundIn = InstructedLine _} -> True
                    _ -> False
                cover 5 "chief, on a permission, of a plan" $ case decider of
                    ByProof Proof {foundIn = PermittedPlan _ _} -> True
                    _ -> False
                cover 5 "chief, on a repo file" $ case decider of
                    ByProof Proof {foundIn = RepoFile {}} -> True
                    _ -> False
                let answeredBy who =
                        e {event = OfQuestion (Answered (QId (runId "c1") 3) (Chose "A") TheUser who)}
                    inSession' = answeredBy InAgentSession
                    row = eventRow (answeredBy decider)
                tripping (answeredBy decider) eventRow (known . decodeRow shipped)
                -- What a kernel older than the key reads: it ignores the key.
                let keyless = without "decided_by" row.payload
                keyless === payloadValue (eventRow inSession').payload
                decodeRow shipped row {Row.payload = jsonText keyless} === Known inSession'

        it
            "keeps_what_an_instruction_is_about: the question round trips, and the line without its key is about none"
            . hedgehog
            $ do
                e <- forAll genEnvelope
                instruction <- forAll genInstruction
                cover 20 "about a question" (isJust instruction.about)
                cover 20 "about none" (null instruction.about)
                let told i = e {event = OfNote (Instructed i (Just 4))}
                    plain = told (Instruction instruction.kind instruction.text Nothing)
                    row = eventRow (told instruction)
                tripping (told instruction) eventRow (known . decodeRow shipped)
                let keyless = without "about" row.payload
                keyless === payloadValue (eventRow plain).payload
                decodeRow shipped row {Row.payload = jsonText keyless} === Known plain

    it
        "reads an answer whose decider or proof source is of no kind it knows as unknown"
        $ for_
            [ "{\"kind\":\"martian\",\"words\":\"A\"}"
            , "{\"kind\":\"proven\",\"run\":\"r7f2\",\"source\":{\"kind\":\"martian\"},\"quote\":\"q\",\"opinion\":17}"
            ]
        $ \decidedBy ->
            readsAsUnknown . stored "answered" $
                "{\"qid\":\"c1:3\",\"reply\":\"chose\",\"answer\":\"A\",\"by\":{\"kind\":\"user\"},\"decided_by\":"
                    <> decidedBy
                    <> "}"

    describe "reads a stop stored before chief could close a run"
        $ for_
            [ ("blocked", Blocked)
            , ("failed", Failed)
            , ("replan", Replan)
            , ("rounds", OutOfRounds)
            ]
        $ \(word, reason) ->
            it (Text.unpack word) $
                eventOf
                    (stored "stop" ("{\"reason\":\"" <> word <> "\",\"detail\":\"why\"}"))
                    `shouldBe` Right (OfEngine (Stopped (Stop (Gave reason) "why")))

    it
        "reads a child's hand-back that chief's close ended as unknown: nothing writes one"
        . readsAsUnknown
        . stored "handed_back"
        $ "{\"child\":\"c1\",\"kind\":\"ended\",\"reason\":\"closed\",\"detail\":\"why\"}"

    it "reads an instruction about a question as unknown unless it is a rule" $
        for_ [kind | kind <- [minBound ..], kind /= RuleInstruction] $ \kind ->
            readsAsUnknown . eventRow $
                refused
                    { event =
                        OfNote
                            ( Instructed
                                ( Instruction
                                    kind
                                    (verbatim "K52 B")
                                    (Just (About (QId (runId "c1") 3) (Chose "B")))
                                )
                                Nothing
                            )
                    }

    it "decode_is_total: any row decodes, its type and data kept when not known"
        . hedgehog
        $ do
            row <- forAll genAnyRow
            -- A known row is rare here: the round trip above covers it.
            case decodeRow retiring row of
                Known e -> e.seq === fromIntegral row.seq
                Retired r -> do
                    cover 5 "retired" True
                    (r.eventType, r.payload) === (row.eventType, row.payload)
                Unknown u -> do
                    cover 50 "unknown" True
                    (u.eventType, u.schemaVersion, u.payload)
                        === (row.eventType, row.schemaVersion, row.payload)

    describe
        "writes each event type's payload as its golden pins, one per case of its unions"
        $ for_ eventGoldens
        $ \events ->
            let name = Text.unpack (eventType (NonEmpty.head events))
             in it name $ golden ("payload/" <> name <> ".json") (payloads events)

    it "writes a merge's record as its golden pins, one per case of its unions" $
        golden "payload/chief_acted-merged.json" (payloads recordedMerges)

    describe "writes each step outcome's payload shape as its golden pins" $
        for_ outcomeGoldens $ \(shape, outcomes) ->
            it shape $
                golden
                    ("payload/outcome-" <> shape <> ".json")
                    (payloads (Took mempty <$> outcomes))

    it "spells every case of each enum the log writes in lowercase snake_case" $
        filter (not . snakeCase) enumSpellings
            `shouldBe` []

    it "spells every flow name the log writes in lowercase kebab-case" $
        filter (not . kebabCase) (map flowText [minBound ..])
            `shouldBe` []

    it "spells every task state's kind in lowercase snake_case" . hedgehog $ do
        state <- forAll genTaskState
        label (fromString (Text.unpack (taskStateKind state)))
        assert (snakeCase (taskStateKind state))

    it "writes an envelope's columns, payload version 1" $
        eventRow refused
            `shouldBe` EventRow
                { runId = "00010203"
                , seq = 2
                , schemaVersion = 1
                , eventType = "refused"
                , time = "2026-11-13T00:00:00.000Z"
                , sessionId = Nothing
                , headSha = Nothing
                , hookDigest = Nothing
                , payload = "{\"code\":\"no_edge\",\"message\":\"n\",\"fix\":\"f\"}"
                }

    it "makes a child's runs row from its first event alone" $
        runRow begun
            `shouldBe` Just
                RunRow
                    { id = "0a0b0c0d"
                    , parentRunId = Just "00010203"
                    , flow = "engineer"
                    , notesDir = "/child"
                    , createdAt = "2026-11-13T00:00:00.000Z"
                    }

    it "makes no runs row of an event past the first" $
        runRow refused `shouldBe` Nothing

    describe "span_ended" $ do
        let ended =
                eventRow
                    (line 2 (OfEngine (SpanEnded (SpanId 1) (NoHandback Nothing) unreported Nothing)))
            endedAs payload = eventOf ended {Row.payload = payload}
        it
            "reads only ok with a token and its hand-back, or error with its type and neither"
            $ map
                (isRight . endedAs)
                [ "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"failed\",\"handback\":\"FAILED x\"}"
                , "{\"span\":1,\"status_code\":\"error\",\"error_type\":\"no_handback\"}"
                , "{\"span\":1,\"status_code\":\"ok\",\"handback\":\"READY\"}"
                , "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"ready\"}"
                , "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"ready\",\"handback\":\"READY\",\"error_type\":\"no_handback\"}"
                , "{\"span\":1,\"status_code\":\"error\",\"error_type\":\"no_handback\",\"handback_token\":\"ready\"}"
                , "{\"span\":1,\"status_code\":\"error\",\"error_type\":\"no_handback\",\"handback\":\"READY\"}"
                , "{\"span\":1,\"status_code\":\"error\"}"
                , "{\"span\":1,\"status_code\":\"unset\"}"
                , "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"READY\",\"handback\":\"READY\"}"
                , "{\"span\":1,\"status_code\":\"error\",\"error_type\":\"no_handback\",\"final_message\":\"done\"}"
                , "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"ready\",\"handback\":\"READY\",\"final_message\":\"done\"}"
                ]
                `shouldBe` [ True
                           , True
                           , False
                           , False
                           , False
                           , False
                           , False
                           , False
                           , False
                           , False
                           , True
                           , False
                           ]

        it "reads a hand-back written before handback_error as told by its token" $
            endedAs
                "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"failed\",\"handback\":\"FAILED x\"}"
                `shouldBe` Right
                    ( OfEngine
                        ( SpanEnded
                            (SpanId 1)
                            (WithHandback (Told FailedWord) "FAILED x")
                            unreported
                            Nothing
                        )
                    )
        it
            "reads handback_error beside failed as the kernel's rejection, with its reason"
            $ endedAs
                "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"failed\",\"handback_error\":\"no Coverage\",\"handback\":\"READY\"}"
                `shouldBe` Right
                    ( OfEngine
                        ( SpanEnded
                            (SpanId 1)
                            (WithHandback (Rejected (titled "no Coverage")) "READY")
                            unreported
                            Nothing
                        )
                    )
        it "refuses handback_error beside any token but failed, or beside no hand-back" $
            map
                (isRight . endedAs)
                [ "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"ready\",\"handback_error\":\"x\",\"handback\":\"READY\"}"
                , "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"await\",\"handback_error\":\"x\",\"handback\":\"AWAIT\"}"
                , "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"failed\",\"handback_error\":\" \",\"handback\":\"READY\"}"
                , "{\"span\":1,\"status_code\":\"error\",\"error_type\":\"no_handback\",\"handback_error\":\"x\"}"
                ]
                `shouldBe` [False, False, False, False]
        it
            "reads handback_dropped as the bullets the kernel dropped, never beside handback_error"
            $ map
                endedAs
                [ "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"ready\",\"handback_dropped\":[\"F2 :3\"],\"handback\":\"READY\"}"
                , "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"failed\",\"handback_dropped\":[\"F2 :3\"],\"handback_error\":\"x\",\"handback\":\"READY\"}"
                , "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"ready\",\"handback_dropped\":[],\"handback\":\"READY\"}"
                ]
                `shouldSatisfy` \case
                    [ Right
                            ( OfEngine
                                    (SpanEnded _ (WithHandback (Trimmed ReadyWord ("F2 :3" :| [])) "READY") _ _)
                                )
                        , Left _
                        , Left _
                        ] -> True
                    _ -> False
        it
            "reads handback_concern as what the kernel did not read, never empty or beside another"
            $ map
                endedAs
                [ "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"blocked\",\"handback_concern\":[\"No `## Coverage` section.\"],\"handback\":\"BLOCKED\"}"
                , "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"ready\",\"handback_concern\":[],\"handback\":\"READY\"}"
                , "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"ready\",\"handback_concern\":[\"x\"],\"handback_dropped\":[\"F2 :3\"],\"handback\":\"READY\"}"
                , "{\"span\":1,\"status_code\":\"ok\",\"handback_token\":\"failed\",\"handback_concern\":[\"x\"],\"handback_error\":\"x\",\"handback\":\"READY\"}"
                ]
                `shouldSatisfy` \case
                    [ Right
                            ( OfEngine
                                    ( SpanEnded
                                            _
                                            ( WithHandback
                                                    (Concerned BlockedWord (Concern ("No `## Coverage` section." :| [])))
                                                    "BLOCKED"
                                                )
                                            _
                                            _
                                        )
                                )
                        , Left _
                        , Left _
                        , Left _
                        ] -> True
                    _ -> False

        it
            "reads the model that answered, a line from before it none, an empty one refused"
            $ map
                endedAs
                [ "{\"span\":1,\"status_code\":\"error\",\"error_type\":\"no_handback\",\"response_model\":\"claude-opus-4-5\"}"
                , "{\"span\":1,\"status_code\":\"error\",\"error_type\":\"no_handback\"}"
                , "{\"span\":1,\"status_code\":\"error\",\"error_type\":\"no_handback\",\"response_model\":\"\"}"
                ]
                `shouldSatisfy` \case
                    [ Right
                            ( OfEngine
                                    (SpanEnded _ _ Response {responseModel = Just (ModelId "claude-opus-4-5")} _)
                                )
                        , Right (OfEngine (SpanEnded _ _ Response {responseModel = Nothing} _))
                        , Left _
                        ] -> True
                    _ -> False

        it
            "reads the commit its checkout ended at, a line from before it none, a malformed one refused"
            $ map
                endedAs
                [ "{\"span\":1,\"status_code\":\"error\",\"error_type\":\"no_handback\",\"head_revision\":\"0123456789abcdef0123456789abcdef01234567\"}"
                , "{\"span\":1,\"status_code\":\"error\",\"error_type\":\"no_handback\"}"
                , "{\"span\":1,\"status_code\":\"error\",\"error_type\":\"no_handback\",\"head_revision\":\"main\"}"
                ]
                `shouldSatisfy` \case
                    [ Right
                            ( OfEngine
                                    (SpanEnded _ _ _ (Just (Sha "0123456789abcdef0123456789abcdef01234567")))
                                )
                        , Right (OfEngine (SpanEnded _ _ _ Nothing))
                        , Left _
                        ] -> True
                    _ -> False

        it
            "reads the token counts a line from before the kernel derived them wrote"
            $ endedAs
                "{\"span\":1,\"status_code\":\"error\",\"error_type\":\"no_handback\",\"input_tokens\":1200,\"context_peak_tokens\":900}"
                `shouldBe` Right
                    ( OfEngine
                        ( SpanEnded
                            (SpanId 1)
                            (NoHandback Nothing)
                            (Response (Usage (Just 1200) Nothing Nothing Nothing (Just 900)) Nothing)
                            Nothing
                        )
                    )

        it "a_count_or_model_not_reported_is_left_out_never_0" . hedgehog $ do
            response <- forAll genResponse
            let usage = response.usage
                counts =
                    [ key
                    | (key, True) <-
                        [ ("input_tokens", isJust usage.inputTokens)
                        , ("output_tokens", isJust usage.outputTokens)
                        , ("cache_read_input_tokens", isJust usage.cacheReadTokens)
                        , ("cache_write_input_tokens", isJust usage.cacheWriteTokens)
                        , ("context_peak_tokens", isJust usage.contextPeakTokens)
                        , ("response_model", isJust response.responseModel)
                        ]
                    ]
            case payloadValue
                ( eventRow
                    (line 2 (OfEngine (SpanEnded (SpanId 1) (NoHandback Nothing) response Nothing)))
                ).payload of
                Object obj ->
                    Set.fromList (map Key.toText (KeyMap.keys obj))
                        === Set.fromList (["span", "status_code", "error_type"] <> counts)
                other -> do
                    annotate ("a payload that is no object: " <> show other)
                    failure

    describe "span_started" $ do
        let spawnedIn step checkout =
                OfEngine
                    ( SpanStarted
                        ( SpanStart
                            (AgentRole "implementer")
                            (AgentRole "implementer")
                            (Harness "claude-code")
                            "build"
                            Nothing
                            Nothing
                            step
                            checkout
                            Fresh
                        )
                    )
            spawnedAt step = spawnedIn step NoRepo
            startedAs payload =
                eventOf (eventRow (line 1 (spawnedAt Nothing))) {Row.payload = payload}
        it "reads the step the run was at, and a line from before steps as none" $
            map
                startedAs
                [ "{\"agent_role\":\"implementer\",\"harness\":\"claude-code\",\"brief\":\"build\",\"step\":\"build/implement\"}"
                , "{\"agent_role\":\"implementer\",\"harness\":\"claude-code\",\"brief\":\"build\"}"
                ]
                `shouldBe` [ Right (spawnedAt (Just (StateName "build/implement")))
                           , Right (spawnedAt Nothing)
                           ]
        it
            "reads a worktree with its base revision, a line from before them in no repository, one alone refused"
            $ let spawned =
                    "{\"agent_role\":\"implementer\",\"harness\":\"claude-code\",\"brief\":\"build\""
                  base = "\"base_revision\":\"89abcdef0123456789abcdef0123456789abcdef\""
                  worktree = "\"worktree\":\"/work/p3-parser\""
               in ( map
                        startedAs
                        [spawned <> "," <> worktree <> "," <> base <> "}", spawned <> "}"]
                  , map
                        (isRight . startedAs)
                        [spawned <> "," <> worktree <> "}", spawned <> "," <> base <> "}"]
                  )
                    `shouldBe` (
                                   [ Right
                                        ( spawnedIn
                                            Nothing
                                            ( InRepo
                                                (absolutePath "/work/p3-parser")
                                                (Sha "89abcdef0123456789abcdef0123456789abcdef")
                                            )
                                        )
                                   , Right (spawnedAt Nothing)
                                   ]
                               , [False, False]
                               )

    describe "finding" $ do
        let raised =
                Review.findingAt
                    "1.blockers.1"
                    (atLine (Review.path "src/Main.hs") (Review.line 42))
                    Review.Blocker
            range = Review.spanning (Review.line 42) (Review.line 44)
            ranged = raised {Review.location = AtLines (Review.path "src/Main.hs") range}
            thisRound = OfReview . FindingRaised (Log.At (Log.ThisRound Log.WholeDiff Nothing))
            row = eventRow (line 2 (thisRound raised))
            decoded payload = eventOf row {Row.payload = payload}
            fields =
                "\"finding\":\"1.blockers.1\",\"location\":\"src/Main.hs:42\",\"severity\":\"blocker\",\"title\":\"the limiter resets on restart\",\"why\":\"its count lives in memory\",\"fix\":\"keep the count in the store\""
        it
            "reads a finding logged before the posted and from_concern keys as raised this round by a reviewer"
            $ decoded ("{" <> fields <> "}") `shouldBe` Right (thisRound raised)
        it
            "reads a finding logged before the exposure key as Unstated, and the key as the Exposure stated"
            $ map
                decoded
                ["{" <> fields <> "}", "{" <> fields <> ",\"exposure\":\"stored\"}"]
                `shouldBe` map
                    (Right . thisRound)
                    [ raised {Review.exposure = Review.Unstated}
                    , raised {Review.exposure = Review.Stated Review.Stored}
                    ]
        it "reads the span of the reviewer that raised a finding this round" $
            decoded ("{" <> fields <> ",\"shard\":\"api\",\"span\":5}")
                `shouldBe` Right
                    ( OfReview
                        ( FindingRaised
                            (Log.At (Log.ThisRound (Log.Planned (shardId "api")) (Just (SpanId 5))))
                            raised
                        )
                    )
        it "refuses a span beside a posted round or a concern" $
            map
                (isRight . decoded)
                [ "{" <> fields <> ",\"posted\":3,\"span\":5}"
                , "{" <> fields <> ",\"from_concern\":\"1.blockers.c2\",\"span\":5}"
                ]
                `shouldBe` [False, False]
        it
            "reads the concern a finding was raised from, a shard beside it as the first kernel to write it logged"
            $ map
                decoded
                [ "{" <> fields <> ",\"from_concern\":\"1.blockers.c2\"}"
                , "{" <> fields <> ",\"shard\":\"api\",\"from_concern\":\"1.blockers.c2\"}"
                ]
                `shouldBe` replicate
                    2
                    (Right (OfReview (FindingRaised (Log.FromConcern (Review.no 2)) raised)))
        it
            "refuses a concern of another round or reviewer than the finding's, or beside a posted round"
            $ map
                (isRight . decoded)
                [ "{" <> fields <> ",\"from_concern\":\"2.blockers.c2\"}"
                , "{" <> fields <> ",\"from_concern\":\"1.tests.c2\"}"
                , "{" <> fields <> ",\"posted\":3,\"from_concern\":\"1.blockers.c2\"}"
                ]
                `shouldBe` [False, False, False]
        it "reads a posted finding's round" $
            decoded ("{" <> fields <> ",\"posted\":3}")
                `shouldBe` Right
                    (OfReview (FindingRaised (Log.At (Log.PostedIn (Review.round' 3))) raised))
        it "refuses a posted finding that names a shard, or round 0" $
            map
                (isRight . decoded)
                [ "{" <> fields <> ",\"posted\":3,\"shard\":\"api\"}"
                , "{" <> fields <> ",\"posted\":0}"
                ]
                `shouldBe` [False, False]
        it "writes a range at its start line, with its end as end_line" $
            payloadValue (eventRow (line 2 (thisRound ranged))).payload
                `shouldBe` payloadValue ("{" <> fields <> ",\"end_line\":44}")
        it "reads end_line as the range's end" $
            decoded ("{" <> fields <> ",\"end_line\":44}")
                `shouldBe` Right (thisRound ranged)
        it "refuses an end_line not past the start, or on a whole file" $
            map
                (isRight . decoded)
                [ "{" <> fields <> ",\"end_line\":42}"
                , "{" <> fields <> ",\"end_line\":7}"
                , "{"
                    <> Text.replace "src/Main.hs:42" "src/Main.hs" fields
                    <> ",\"end_line\":44}"
                ]
                `shouldBe` [False, False, False]

    it
        "reads a slice or shard id that reads as none, as a kernel logged before refusing it"
        $ do
            let ids = ["none", "Nothing", "none.1"]
                decoded event key raw =
                    eventOf
                        (eventRow (line 2 event))
                            { Row.payload = "{\"" <> key <> "\":\"" <> raw <> "\"}"
                            }
            concat
                [ [ decoded (OfWorkgraph (SliceDropped (sliceId "s1"))) "slice" raw
                  , decoded (OfReview (ShardDropped (shardId "api"))) "shard" raw
                  ]
                | raw <- ids
                ]
                `shouldBe` concat
                    [ [ Right (OfWorkgraph (SliceDropped slice))
                      , Right (OfReview (ShardDropped shard))
                      ]
                    | raw <- ids
                    , Right slice <- [parseSliceId raw]
                    , Right shard <- [parseShardId raw]
                    ]

    it "reads a row of a newer payload version as unknown" $
        readsAsUnknown (eventRow refused) {Row.schemaVersion = 2}

    describe
        "a pick's payload, version 2 since its verdicts are keyed by requirement id"
        $ do
            it "writes a pick at version 2, scoped or not, and a type with no upcaster at 1" $
                map
                    (.schemaVersion)
                    [ eventRow picked
                    , eventRow
                        picked
                            { event =
                                Took (scopePath "security") (outcome (PickFinal (Picks Set.empty Map.empty)))
                            }
                    , eventRow refused
                    ]
                    `shouldBe` [2, 2, 1]

            it
                "reads a version 1 pick's verdicts by text as legacy ones (PickVerdictsByText)"
                $ eventOf
                    (eventRow picked)
                        { Row.schemaVersion = 1
                        , Row.payload =
                            "{\"rows\":[\"A\"],\"verdicts\":[{\"requirement\":\"tests pass\",\"outcome\":\"not_met\"}]}"
                        }
                    `shouldBe` Right
                        ( stepTook
                            ( PickLoop
                                (Picks (Set.singleton (Label "A")) (Map.singleton (Legacy "tests pass") NotMet))
                            )
                        )

            it "reads a pick of a version past 2 as unknown" $
                readsAsUnknown (eventRow picked) {Row.schemaVersion = 3}

    describe
        "a triage's payload, version 2 since a keep names its category and a discard its closed reason"
        $ do
            let fid = Review.findingId "1.blockers.1"
                triaged =
                    reviewRows
                        { event = OfReview (FindingTriaged fid (Review.Kept Review.Major Review.Other))
                        }
                -- A row as a version 1 kernel wrote it, after its finding id.
                v1Row fields =
                    (eventRow triaged)
                        { Row.schemaVersion = 1
                        , Row.payload = "{\"finding\":\"1.blockers.1\"," <> fields <> "}"
                        }
                discarded reason = Review.Dropped (Review.Discarded (Review.Discard reason Nothing))
                disputed = discarded . Review.Disputed . titled
                genKept = do
                    severity <- Gen.enumBounded
                    pure
                        ( "\"decision\":\"kept\",\"severity\":\"" <> severityName severity <> "\""
                        , Review.Kept severity Review.Other
                        )
                genDropped = do
                    (word, decision) <-
                        Gen.element
                            [ ("out_of_scope", discarded Review.OutsideDiff)
                            , ("no_rule", disputed "no_rule")
                            , ("not_reproduced", disputed "not_reproduced")
                            , ("duplicate", disputed "duplicate")
                            , ("fixed", Review.Dropped Review.Fixed)
                            , ("refuted", Review.Dropped Review.Refuted)
                            ]
                    pure ("\"decision\":\"dropped\",\"reason\":\"" <> word <> "\"", decision)
            it "writes a triage at version 2" $
                (eventRow triaged).schemaVersion `shouldBe` 2

            it
                "law: reads every version 1 triage as its version 2 decision (TriagedWithCategory)"
                . hedgehog
                $ do
                    (fields, decision) <- forAll (Gen.choice [genKept, genDropped])
                    eventOf (v1Row fields) === Right (OfReview (FindingTriaged fid decision))

            it "reads a version 1 triage with a word no kernel wrote as unknown"
                . readsAsUnknown
                . v1Row
                $ "\"decision\":\"dropped\",\"reason\":\"stale\""

            it "refuses a version 2 duplicate that names no finding it duplicates" $
                eventOf
                    (eventRow triaged)
                        { Row.payload =
                            "{\"finding\":\"1.blockers.1\",\"decision\":\"dropped\",\"reason\":\"duplicate\"}"
                        }
                    `shouldSatisfy` malformed

    it
        "reads a version 1 diff index's generated flags as the generated filter, or none (FilesFiltered)"
        $ let gatheredDiff files = gatheredIndex files Nothing
              file raw filtered = Review.diffFile (Review.path raw) Log.Modified filtered []
           in eventOf
                (eventRow (gatheredDiff []))
                    { Row.schemaVersion = 1
                    , Row.payload =
                        "{\"source\":\"diff_index\",\"origin\":\"gathered\",\"files\":["
                            <> "{\"path\":\"a.lock\",\"status\":\"modified\",\"generated\":true,\"hunks\":[]},"
                            <> "{\"path\":\"src/A.hs\",\"status\":\"modified\",\"generated\":false,\"hunks\":[]}]}"
                    }
                `shouldBe` Right
                    (gatheredDiff [file "a.lock" (Just Generated), file "src/A.hs" Nothing]).event

    describe "a diff index's line counts" $ do
        let gatheredDiff = gatheredIndex []
            decodedWith payload =
                eventOf (eventRow (gatheredDiff Nothing)) {Row.payload = payload}
        it "reads lines added and removed" $
            decodedWith
                "{\"source\":\"diff_index\",\"origin\":\"gathered\",\"files\":[],\"lines_added\":7,\"lines_removed\":2}"
                `shouldBe` Right (gatheredDiff (Just (Lines 7 2))).event
        it "reads a diff index an older kernel wrote, with no counts, as none" $
            decodedWith "{\"source\":\"diff_index\",\"origin\":\"gathered\",\"files\":[]}"
                `shouldBe` Right (gatheredDiff Nothing).event
        it
            "refuses lines added with no lines removed, and lines removed with no lines added"
            $ map
                decodedWith
                [ "{\"source\":\"diff_index\",\"origin\":\"gathered\",\"files\":[],\"lines_added\":7}"
                , "{\"source\":\"diff_index\",\"origin\":\"gathered\",\"files\":[],\"lines_removed\":2}"
                ]
                `shouldSatisfy` all malformed

    describe "a diff file's test marks" $ do
        let gatheredFile file = gatheredIndex [file] Nothing
            unmarked = Review.diffFile (Review.path "src/lib.rs") Log.Modified Nothing []
            decodedWith fileJson =
                eventOf
                    (eventRow (gatheredFile unmarked))
                        { Row.payload =
                            "{\"source\":\"diff_index\",\"origin\":\"gathered\",\"files\":["
                                <> fileJson
                                <> "]}"
                        }
        it "reads a file an older kernel wrote, with no test keys, as unmarked" $
            decodedWith "{\"path\":\"src/lib.rs\",\"status\":\"modified\",\"hunks\":[]}"
                `shouldBe` Right (gatheredFile unmarked).event
        it
            "refuses a test span that ends before its start, and an unspecified test attr"
            $ map
                decodedWith
                [ "{\"path\":\"src/lib.rs\",\"status\":\"modified\",\"test_spans\":[{\"start\":9,\"end\":3}],\"hunks\":[]}"
                , "{\"path\":\"src/lib.rs\",\"status\":\"modified\",\"test_attr\":\"unspecified\",\"hunks\":[]}"
                ]
                `shouldSatisfy` all malformed

    describe "a gathered conversation" $ do
        let row = eventRow (gatheredAs (Log.Conversation limiterConversation))
            decodedWith payload = eventOf row {Row.payload = payload}
            withoutConversation = without "conversation" row.payload
        it "reads the earlier threads text an older kernel wrote as that text" $
            decodedWith
                "{\"source\":\"earlier_threads\",\"origin\":\"gathered\",\"body\":\"## Old thread\"}"
                `shouldBe` Right (gatheredAs (Log.Body Log.EarlierThreads "## Old thread")).event
        it
            "keeps the earlier threads source and the rendered body, so a kernel that reads no conversation reads the text"
            $ ( parseEither (withObject "payload" (.: "source")) withoutConversation
              , decodedWith (jsonText withoutConversation)
              )
                `shouldBe` ( Right ("earlier_threads" :: Text)
                           , Right
                                (gatheredAs (Log.Body Log.EarlierThreads (render limiterConversation))).event
                           )
        it "refuses a conversation comment the gather would not trust" $
            decodedWith
                ( Text.replace
                    "\"association\":\"MEMBER\""
                    "\"association\":\"CONTRIBUTOR\""
                    row.payload
                )
                `shouldSatisfy` malformed

    describe "a gathered description" $ do
        let description = Log.Description (Conversation.Login "dev") Conversation.Contributor "# Limit"
            row = eventRow (gatheredAs description)
            decodedWith payload = eventOf row {Row.payload = payload}
            withoutAuthor = without "author" row.payload
        it "reads its author and their tie to the repository back" $
            decodedWith row.payload `shouldBe` Right (gatheredAs description).event
        it "reads the PR body an older kernel wrote, with no author, as that text" $
            decodedWith
                "{\"source\":\"pr_body\",\"origin\":\"gathered\",\"body\":\"# Old\"}"
                `shouldBe` Right (gatheredAs (Log.Body Log.PrBody "# Old")).event
        it
            "keeps the pr_body source and its body, so a kernel that reads no author reads the text"
            $ ( parseEither (withObject "payload" (.: "source")) withoutAuthor
              , decodedWith (jsonText withoutAuthor)
              )
                `shouldBe` ( Right ("pr_body" :: Text)
                           , Right (gatheredAs (Log.Body Log.PrBody "# Limit")).event
                           )
        it "refuses an author on any kind but the PR body" $
            decodedWith
                "{\"source\":\"risk\",\"origin\":\"gathered\",\"body\":\"x\",\"author\":{\"viewer\":true,\"association\":\"NONE\"}}"
                `shouldSatisfy` malformed

    describe "a gathered conversation with app bots' comments" $ do
        let bot =
                Conversation.BotComment
                    "renovate"
                    (UTCTime (fromGregorian 2026 1 3) 0)
                    "Bumps express."
                    (Conversation.Hidden (Just (Conversation.Reason "outdated")))
            withBots = limiterConversation {Conversation.bots = [bot]}
            row = eventRow (gatheredAs (Log.Conversation withBots))
            decodedWith payload = eventOf row {Row.payload = payload}
            withoutBots = without "bots" row.payload
            botsIn = fmap $ \case
                OfReview (ReviewGathered _ (Log.Conversation c)) -> c.bots
                _ -> []
        it "reads its bots back, and none from a line without the key" $
            (botsIn (decodedWith row.payload), botsIn (decodedWith (jsonText withoutBots)))
                `shouldBe` (Right [bot], Right [])
        it
            "writes the rest as before, so an older kernel reads the line as the conversation without them"
            $ withoutBots
                `shouldBe` payloadValue
                    (eventRow (gatheredAs (Log.Conversation limiterConversation))).payload

    describe "a shard's scope" $ do
        let shard scope =
                OfReview
                    ( ShardPlanned
                        ( Log.Shard
                            (shardId "api")
                            (titled "the API")
                            (titled "it changes")
                            (Review.path "src" :| [])
                            []
                            []
                            scope
                        )
                    )
            decodedWith keys =
                eventOf
                    (eventRow (line 2 (shard Log.Whole)))
                        { Row.payload =
                            "{\"shard\":\"api\",\"title\":\"the API\",\"why\":\"it changes\",\"assigned\":[\"src\"],\"context\":[]"
                                <> keys
                                <> "}"
                        }
        it
            "reads a shard an older kernel wrote, with no tests key, and one of tests false, as whole"
            $ map decodedWith ["", ",\"tests\":false", ",\"tests\":true"]
                `shouldBe` map (Right . shard) [Log.Whole, Log.Whole, Log.TestsOnly]

    describe
        "a shard's and a planted reviewer's payload, version 2 since their after key is retired"
        $ do
            it "writes a shard and a planted reviewer at version 2" $
                map
                    (\event -> (eventRow (line 2 event)).schemaVersion)
                    [ OfReview (ShardPlanned (plannedShard (shardId "api")))
                    , OfReview (ReviewerPlanted (Placed (Locked DataModel) Log.WholeDiff))
                    ]
                    `shouldBe` [2, 2]

            it
                "law: reads every version 1 shard and planted reviewer, whatever its after, as the same event (AfterRetired)"
                . hedgehog
                $ do
                    event <-
                        forAll
                            ( Gen.choice
                                [ OfReview . ShardPlanned <$> genShard
                                , OfReview . ReviewerPlanted <$> genPlaced
                                ]
                            )
                    after <- forAll (Gen.list (Range.linear 0 3) genText)
                    let row = eventRow (line 2 event)
                        v1Payload =
                            "{\"after\":" <> jsonText (toJSON after) <> "," <> Text.drop 1 row.payload
                    eventOf row {Row.schemaVersion = 1, Row.payload = v1Payload} === Right event

    describe "a review plan's payload, version 2 since its trivial key is retired" $ do
        it "writes a review plan at version 2" $
            (eventRow (line 2 (stepTook (ReviewPlanDone (Tiered Code noFacts) [])))).schemaVersion
                `shouldBe` 2

        it
            "law: reads every version 1 review plan, at every tier, trivial or not, as the same event (TrivialRetired)"
            . hedgehog
            $ do
                event <-
                    forAll
                        ( stepTook
                            <$> (ReviewPlanDone <$> (Tiered <$> genTier <*> genFacts) <*> pure [])
                        )
                trivial <- forAll Gen.bool
                let row = eventRow (line 2 event)
                    v1Payload =
                        "{\"trivial\":" <> jsonText (Bool trivial) <> "," <> Text.drop 1 row.payload
                eventOf row {Row.schemaVersion = 1, Row.payload = v1Payload} === Right event

    describe "a slice's worktree and size" $ do
        let merged counted = OfWorkgraph (SliceMoved (sliceId "s1") (SliceMerged mergeHead counted))
            mergeHead = Sha "0123456789abcdef0123456789abcdef01234567"
            cut =
                OfWorkgraph
                    (SliceMoved (sliceId "s1") (WorktreeCut (absolutePath "/work/p3-parser")))
            decodedAs event payload = eventOf (eventRow (line 2 event)) {Row.payload = payload}
            mergedWith keys =
                decodedAs
                    (merged Nothing)
                    ( "{\"slice\":\"s1\",\"head_sha\":\"0123456789abcdef0123456789abcdef01234567\""
                        <> keys
                        <> "}"
                    )
        it "reads a slice's worktree as the lead cut it, and refuses a relative one" $
            ( decodedAs cut "{\"slice\":\"s1\",\"worktree\":\"/work/p3-parser\"}"
            , isRight (decodedAs cut "{\"slice\":\"s1\",\"worktree\":\"p3-parser\"}")
            )
                `shouldBe` (Right cut, False)
        it "reads a merge's files and lines, and one an older kernel wrote as unsized" $
            map
                mergedWith
                [",\"files\":3,\"lines_added\":7,\"lines_removed\":2", ""]
                `shouldBe` [ Right (merged (Just (LineCounts 3 (Lines 7 2))))
                           , Right (merged Nothing)
                           ]
        it "refuses files with no lines, and lines with no files" $
            map
                (isRight . mergedWith)
                [ ",\"files\":3"
                , ",\"lines_added\":7,\"lines_removed\":2"
                , ",\"files\":3,\"lines_added\":7"
                ]
                `shouldBe` [False, False, False]

    it "reads a verifier group from 1, and refuses group 0" $
        let planted =
                OfReview
                    ( VerifierPlanted
                        (Verification.VerifierGroup 1)
                        (Review.findingId "1.blockers.1" :| [])
                    )
            decodedAs group =
                eventOf
                    (eventRow (line 2 planted))
                        { Row.payload = "{\"group\":" <> group <> ",\"findings\":[\"1.blockers.1\"]}"
                        }
         in (decodedAs "1", isRight (decodedAs "0")) `shouldBe` (Right planted, False)

    describe "a slice's job" $ do
        let added = OfWorkgraph . SliceAdded . Slice (sliceId "s1") [] (titled "build s1")
            withRows keys =
                eventOf
                    (eventRow (line 2 (added Builds)))
                        { Row.payload =
                            "{\"slice\":\"s1\",\"deps\":[],\"brief\":\"build s1\"" <> keys <> "}"
                        }
        it "reads a slice with no rows key, as written before the key, as building" $
            withRows "" `shouldBe` Right (added Builds)
        it "reads rows as the review rows and unmet requirements a fix slice fixes" $
            withRows
                ",\"rows\":[{\"kind\":\"row\",\"label\":\"A\"},{\"kind\":\"unmet\",\"key\":{\"kind\":\"keyed\",\"requirement\":\"R2\",\"version\":1}}]"
                `shouldBe` Right
                    (added (Fixes (Row (Label "A") :| [Unmet (Keyed (requirementId 2) (Version 1))])))
        it "refuses rows [], which no fix slice has" $
            isRight (withRows ",\"rows\":[]") `shouldBe` False
        it "refuses a failing check in rows: a fix slice fixes what a review pick names" $
            isRight (withRows ",\"rows\":[{\"kind\":\"failing\",\"check\":\"build\"}]")
                `shouldBe` False

    it
        "reads a review plan's sweep hit off docs-only, as a tier before its refusal held it, as dropped"
        $ let plannedTier =
                reviewRows
                    { event = stepTook (ReviewPlanDone (Tiered Code noFacts) [])
                    }
           in eventOf
                (eventRow plannedTier)
                    { Row.schemaVersion = 1
                    , Row.payload =
                        "{\"tier\":\"code\",\"changes_model\":false,\"changes_tests\":false,\"sweep_hit\":true,\"trivial\":false,\"groups\":[]}"
                    }
                `shouldBe` Right plannedTier.event

    it
        "reads a tier, group or judge row, steps the review run dropped, and a cleanup row, the step the engineer dropped, as retired"
        $ map
            ( \kind ->
                case decodeRow
                    shipped
                    (eventRow reviewRows) {Row.eventType = kind, Row.payload = "{}"} of
                    Retired _ -> True
                    Known _ -> False
                    Unknown _ -> False
            )
            ["tier.done", "group.done", "judge.done", "cleanup.done"]
            `shouldBe` [True, True, True, True]

    it "reads a gap logged before gaps named their source as the harness's" $
        let gap = OfGap (Gapped (bareGap "slow"))
         in eventOf
                (eventRow (line 1 gap))
                    { Row.payload =
                        "{\"gap_kind\":\"other\",\"severity\":\"slowdown\",\"area\":\"plan\",\"text\":\"slow\",\"reporter\":\"engineer\",\"evidence\":[]}"
                    }
                `shouldBe` Right gap

    it "reads a row whose type it does not know as unknown" $
        readsAsUnknown (eventRow refused) {Row.eventType = "no_such_event"}

    describe "reads a row of a dropped version as unknown, for the drop's reason"
        $ for_
            [ ("every column fits", id)
            , ("a column does not fit", \row -> row {Row.time = "yesterday"})
            ]
        $ \(name, change) ->
            it name $
                let row = change (eventRow refused) {Row.eventType = "no_such_event"}
                 in decodeRow dropping row
                        `shouldBe` Unknown
                            (unknownFor (DroppedFor (DropReason "its shape held no owner")) row)

    it "reads a row whose payload does not fit its type as unknown" $
        readsAsUnknown (eventRow refused) {Row.payload = "{}"}

    it
        "reads an artifact whose kind fits not its location, or a relative path, as unknown"
        $ let file kind path =
                "{\"artifact_kind\":\""
                    <> kind
                    <> "\",\"location\":{\"kind\":\"file\",\"path\":\""
                    <> path
                    <> "\",\"sha256\":\""
                    <> Text.replicate 64 "a"
                    <> "\",\"size_bytes\":1}}"
              url kind =
                "{\"artifact_kind\":\""
                    <> kind
                    <> "\",\"location\":{\"kind\":\"url\",\"url\":\"https://x.org\"}}"
           in for_ [file "pr" "/a", url "plan", file "plan" "a/b"] $
                readsAsUnknown . stored "artifact"

    it
        "reads a cause_owned row naming a group's slot as unknown: an owner is a lane's"
        . readsAsUnknown
        . stored "cause_owned"
        $ "{\"cause\":\"C1\",\"reviewer\":\"G1\"}"

    it
        "reads a line of chief's inbox that names no item, a key of another shape or an unknown act as unknown"
        $ traverse_
            readsAsUnknown
            [ stored "items_shown" "{\"items\":[]}"
            , stored "items_shown" "{\"items\":[{\"key\":\"K52\",\"about\":[\"question\"]}]}"
            , stored "items_shown" "{\"items\":[{\"key\":\"0123456789abcdef\"}]}"
            , stored "chief_acted" "{\"act\":\"shouted\",\"items\":[\"0123456789abcdef\"]}"
            ]

    describe "a merge's record" $ do
        let mergedRow keys =
                stored "chief_acted" $
                    "{\"act\":\"merged\",\"items\":[],\"pr_url\":\"https://github.com/o/r/pull/1\",\"sha\":\"0123456789abcdef0123456789abcdef01234567\""
                        <> keys
                        <> "}"
            approved = ",\"approved_sha\":\"89abcdef0123456789abcdef0123456789abcdef\""
            mode = ",\"mode\":{\"kind\":\"with_user\"}"
        it "refuses a roadmap_item with no record beside it" $
            readsAsUnknown (mergedRow ",\"roadmap_item\":\"ci-speed\"")
        it "refuses an approved commit with no mode, and a mode with no approved commit" $
            traverse_ (readsAsUnknown . mergedRow) [approved, mode]

    it "reads a ruling and a READY logged before weights came as routine" $
        map
            eventOf
            [ stored
                "ruled"
                "{\"qid\":\"c1:3\",\"answer\":\"v2\",\"reason\":\"why\",\"cost\":\"none\",\"basis\":{\"kind\":\"none\"}}"
            , stored
                "handed_back"
                "{\"child\":\"c1\",\"kind\":\"finished\",\"summary\":\"READY\"}"
            ]
            `shouldBe` [ Right
                            ( OfQuestion
                                ( RuledOn
                                    (QId (runId "c1") 3)
                                    (Proposal (oneLine "v2") (oneLine "why") (oneLine "none") Nothing Routine)
                                )
                            )
                       , Right
                            ( OfWorkgraph
                                (HandedBack (runId "c1") Nothing (Finished (oneLine "READY") Routine))
                            )
                       ]

    it "reads an aliased type as the type it names" $
        decodeRow retiring (eventRow refused) {Row.eventType = "refusal"}
            `shouldBe` Known refused

    it
        "reads a context_warned row, the hard stop's name before, as hard_stop_crossed"
        $ let crossed = refused {event = SelfResumed (HardStopCrossed (Tokens 600000))}
           in decodeRow shipped (eventRow crossed) {Row.eventType = "context_warned"}
                `shouldBe` Known crossed

    it "reads a row of a retired type as retired, its hook digest kept" $
        decodeRow
            retiring
            (eventRow refused)
                { Row.eventType = "legacy.note"
                , Row.payload = "{\"old\":1}"
                , Row.hookDigest = Just "0123456789abcdef"
                }
            `shouldBe` Retired
                RetiredEvent
                    { eventType = "legacy.note"
                    , payload = "{\"old\":1}"
                    , digest = Just (Digest "0123456789abcdef")
                    }

    it "reads a retired type as unknown to a kernel that never retired it" $
        readsAsUnknown (eventRow refused) {Row.eventType = "legacy.note"}

    it "dumps a row as one JSON object, null for NULL, data verbatim" $
        dumpLine (eventRow refused) {Row.payload = "{\"b\":1,\"a\":2,\"a\":3}"}
            `shouldBe` "{\"run_id\":\"00010203\",\"seq\":2,\"schema_version\":1,\"type\":\"refused\",\"time\":\"2026-11-13T00:00:00.000Z\",\"session_id\":null,\"head_sha\":null,\"hook_digest\":null,\"data\":{\"b\":1,\"a\":2,\"a\":3}}"

    it "dumps the row #360 documents, its columns in the table's order" $
        encodeLine reviewRows
            `shouldBe` "{\"run_id\":\"r7f2\",\"seq\":12,\"schema_version\":1,\"type\":\"review.rows\",\"time\":\"2026-11-12T10:00:00.000Z\",\"session_id\":null,\"head_sha\":\"0123456789abcdef0123456789abcdef01234567\",\"hook_digest\":null,\"data\":{\"head_sha\":\"abc123\"}}"

    it "reads a row of run h, whose CLI ids read as hook ids, as unknown" $
        decodeLine
            (encodeLine reviewRows `replacing` ("\"run_id\":\"r7f2\"", "\"run_id\":\"h\""))
            `shouldSatisfy` malformed

    it "refuses a parent run h" $
        decodeLine
            ( encodeLine parentRun
                `replacing` ("\"run\":\"r7f2\",\"link\"", "\"run\":\"h\",\"link\"")
            )
            `shouldSatisfy` malformed

    it "reads a step's outcome inside a scope under its qualified type" $
        decodeLine
            ( encodeLine reviewRows
                `replacing` ("\"type\":\"review.rows\"", "\"type\":\"security/review.rows\"")
            )
            `shouldBe` Right reviewRows {event = tookIn securityScope (ReviewRows (Sha "abc123"))}

    it "reads a choice's enough inside a scope under its qualified type" $
        decodeLine
            ( dumped (Took mempty (pickOf "gather" "enough"))
                `replacing` ("\"type\":\"gather.enough\"", "\"type\":\"x/gather.enough\"")
            )
            `shouldBe` Right reviewRows {event = Took (scopePath "x") (pickOf "gather" "enough")}

    it "writes a flow's picks under their choice's and branch's names" $
        map ((.eventType) . eventRow) flowPicks
            `shouldBe` ["architect.prompt", "prompt_kind.10x"]

    it
        "reads a pick no flow draws any more typed, as an old log's architect.issue and architect.engineer"
        $ map
            ( \old ->
                (.eventType) . eventRow
                    <$> decodeLine
                        ( dumped (Took mempty (pickOf "architect" "finalize"))
                            `replacing` ("\"type\":\"architect.finalize\"", "\"type\":\"" <> old <> "\"")
                        )
            )
            ["architect.issue", "architect.engineer"]
            `shouldBe` [Right "architect.issue", Right "architect.engineer"]

    it "refuses a run's event inside a scope: only a step's outcome is named so" $
        decodeLine
            ( dumped (OfEngine (Extended "why"))
                `replacing` ("\"type\":\"extend\"", "\"type\":\"security/extend\"")
            )
            `shouldSatisfy` malformed

    it "refuses a started run whose flow and review target disagree" $
        let started flowKeys =
                decodeLine
                    (encodeLine parentRun `replacing` ("\"flow\":\"engineer\"", flowKeys))
         in map
                started
                [ "\"flow\":\"review\""
                , "\"flow\":\"review\",\"review_pr\":\"https://github.com/o/r/pull/7\",\"review_base\":\"main\""
                , "\"flow\":\"engineer\",\"review_base\":\"main\""
                ]
                `shouldSatisfy` all malformed

    it "refuses a red CI result with no failing check" $
        decodeLine
            ( encodeLine reviewRows
                `replacing` ("review.rows", "await_ci.red")
                `replacing` ("{\"head_sha\":\"abc123\"}", "{\"head_sha\":\"abc123\",\"failing\":[]}")
            )
            `shouldSatisfy` malformed

    it "refuses a session start whose harness is empty" $
        decodeLine
            ( dumped (sessionOf "opencode" (ByHarness Trigger.Resumed) Nothing)
                `replacing` ("\"harness\":\"opencode\"", "\"harness\":\"\"")
            )
            `shouldSatisfy` malformed

    it "refuses a session start whose provider names no model" $
        decodeLine
            ( dumped
                ( sessionOf
                    "opencode"
                    (ByHarness Trigger.Resumed)
                    (Just (Model "glm-5" (Just (Provider "zhipuai"))))
                )
                `replacing` ("\"request_model\":\"glm-5\",", "")
            )
            `shouldSatisfy` malformed

    it "refuses a harness's session start naming an agent, as only a bind names one" $
        decodeLine
            ( dumped (sessionOf "claude-code" (ByInit (Just (AgentId "a1"))) Nothing)
                `replacing` ("\"source\":\"init\"", "\"source\":\"resume\"")
            )
            `shouldSatisfy` malformed

    it "refuses a handover whose summary or a next step is blank" $
        let handedOver =
                dumped . HandedOver $
                    Handover Context (verbatim "built") (verbatim "ship" :| []) mempty
         in map
                (decodeLine . replacing handedOver)
                [("\"summary\":\"built\"", "\"summary\":\" \""), ("[\"ship\"]", "[\" \"]")]
                `shouldSatisfy` all malformed

    it "reads a tier stored before a retier could fix or merge as chosen by sorting" $
        eventOf (stored "retiered" "{\"target\":12,\"tier\":\"useful\"}")
            `shouldBe` Right (OfNote (Retiered 12 (Ranked Useful BySorting)))

    it "refuses a retier whose keys mix a tier, a fix, a merge and the last resort" $
        map
            (eventOf . retieredTo)
            [ ""
            , ",\"text\":\"fixed\""
            , ",\"rest\":true"
            , ",\"tier\":\"core\",\"merged_into\":14"
            , ",\"tier\":\"core\",\"text\":\"fixed\",\"rest\":true"
            , ",\"text\":\"fixed\",\"merged_into\":14"
            , ",\"merged_into\":14,\"rest\":true"
            , ",\"tier\":\"core\",\"rest\":false"
            , ",\"tier\":\"core\",\"text\":\" \""
            ]
            `shouldSatisfy` all malformed

    it
        "refuses a fact that names a span or a piece alone, or a piece it does not know"
        $ map
            (eventOf . factWith)
            [ "\"span\":9"
            , "\"piece\":\"line\""
            , "\"span\":9,\"piece\":\"half\""
            ]
            `shouldSatisfy` all malformed

    it "refuses a fact's cited lines that end before they start or count from 0" $
        map
            (eventOf . citing)
            [(34, 33), (0, 3)]
            `shouldSatisfy` all malformed

    it "takes a fact's cited lines that are one line" $
        eventOf (citing (33, 33)) `shouldSatisfy` isRight

    it "refuses picks naming a row twice" $
        decodeLine
            (encodeLine picked `replacing` ("\"rows\":[\"A\"]", "\"rows\":[\"A\",\"A\"]"))
            `shouldSatisfy` malformed

    it "refuses picks judging a requirement twice" $
        decodeLine
            ( encodeLine picked
                `replacing` ( metR1
                            , metR1
                                <> ",{\"kind\":\"keyed\",\"requirement\":\"R1\",\"version\":1,\"outcome\":\"not_met\"}"
                            )
            )
            `shouldSatisfy` malformed

    it "reads a voided seq of 2^53 - 1, I-JSON's largest integer" $
        (.event) <$> decodeLine (voidingSeq "9007199254740991")
            `shouldBe` Right (OfEngine (Voided 9007199254740991 "r"))

    it "reads a voided seq of 2^53, past I-JSON's integers, as unknown" $
        decodeLine (voidingSeq "9007199254740992") `shouldSatisfy` malformed

    it "refuses a ruling whose answer breaks the line" $
        decodeLine
            ( dumped
                ( OfQuestion
                    ( RuledOn
                        (QId (runId "c1") 3)
                        (Proposal (oneLine "v2") (oneLine "why") (oneLine "cost") Nothing Routine)
                    )
                )
                `replacing` ("\"answer\":\"v2\"", "\"answer\":\"v2\\nREADY\"")
            )
            `shouldSatisfy` malformed

    it "refuses an instruction whose words are blank" $
        decodeLine
            ( dumped
                (OfNote (Instructed (Instruction RuleInstruction (verbatim "x") Nothing) Nothing))
                `replacing` ("\"text\":\"x\"", "\"text\":\" \\n \"")
            )
            `shouldSatisfy` malformed

    it "refuses an AWAIT that names nothing it awaits" $
        decodeLine
            ( dumped
                ( OfWorkgraph
                    (HandedBack (runId "c1") Nothing (Awaits Merge (oneLine "https://pr/1")))
                )
                `replacing` (",\"on\":\"merge\"", "")
            )
            `shouldSatisfy` malformed

    it "refuses a retag to any kind but security" $
        decodeLine
            ( dumped (OfQuestion (RetaggedSecurity (QId (runId "c1") 3)))
                `replacing` ("\"question_kind\":\"security\"", "\"question_kind\":\"design\"")
            )
            `shouldSatisfy` malformed

    describe "a base change's dependencies" $ do
        let row deps =
                stored "task_base_changed" $
                    "{\"task\":\"t1\",\"breakdown\":9,\"base\":{\"kind\":\"on_default\"},\"reason\":\"r\""
                        <> deps
                        <> "}"
            based deps =
                Known
                    refused
                        { event =
                            OfWorkgraph
                                (TaskBaseChanged (TaskRef (TaskId "t1") 9) OnDefault (titled "r") deps)
                        }
        it "reads a row with no deps key, as written before the key, as kept" $
            decodeRow shipped (row "") `shouldBe` based DepsKept
        it "reads deps [] as none, never as kept" $
            decodeRow shipped (row ",\"deps\":[]") `shouldBe` based (DepsSet Set.empty)
        it "reads a repeated dependency once" $
            decodeRow shipped (row ",\"deps\":[\"t2\",\"t2\"]")
                `shouldBe` based (DepsSet (Set.fromList [TaskId "t2"]))
    describe "a reviewer's hand-back" $ do
        let row = stored "reviewer_handed_back"
            textless handback =
                OfReview
                    ( ReviewerMoved
                        (Slot (GroupId 1) Log.WholeDiff)
                        (ReviewerHandedBack handback Nothing)
                    )
        it
            "reads a row with no handback key, as written before the key, as one with no text"
            $ decodeRow shipped (row "{\"reviewer\":\"G1\",\"handback_token\":\"ready\"}")
                `shouldBe` Known refused {event = textless (Told ReadyWord)}
        it
            "reads handback_error beside failed as the kernel's rejection, and refuses it beside ready"
            $ map
                (either (const Nothing) Just . eventOf . row)
                [ "{\"reviewer\":\"G1\",\"handback_token\":\"failed\",\"handback_error\":\"no Coverage\"}"
                , "{\"reviewer\":\"G1\",\"handback_token\":\"ready\",\"handback_error\":\"no Coverage\"}"
                ]
                `shouldBe` [Just (textless (Rejected (titled "no Coverage"))), Nothing]
  where
    -- A row as stored under this type, its other columns those of @refused@.
    stored kind payload = (eventRow refused) {Row.eventType = kind, Row.payload = payload}
    retieredTo keys =
        (stored "retiered" ("{\"target\":12" <> keys <> "}")) {Row.schemaVersion = 2}
    factWith keys = stored "fact" ("{\"text\":\"a find\"," <> keys <> "}")
    citing :: (Int, Int) -> EventRow
    citing (start, end) =
        factWith $
            "\"cited\":[{\"path\":\"a.hs\",\"start_line\":"
                <> Text.pack (show start)
                <> ",\"end_line\":"
                <> Text.pack (show end)
                <> ",\"text\":\"x\"}]"
    -- A session start that names no transcript and no directory.
    sessionOf harness origin model =
        OfEngine
            (SessionStarted (Session (Harness harness) Nothing Nothing origin model))
    refused =
        Envelope
            { source = Cli
            , seq = 2
            , ts = UTCTime (fromGregorian 2026 11 13) 0
            , run = runId "00010203"
            , head = Nothing
            , session = Nothing
            , event = OfEngine (Refused (Note (RefusalCode "no_edge") "n" "f"))
            }
    begun =
        refused
            { seq = 1
            , run = runId "0a0b0c0d"
            , event =
                OfEngine
                    ( Started
                        Start
                            { flow = Leads Engineer
                            , notes = "/child"
                            , principal =
                                ByRole (Parent (runId "00010203") (InFan (Tasked (TaskId "t1")))) OwnPr minBound
                            , interface = Set.empty
                            , worktree = absolutePath "/work"
                            , repo = Nothing
                            , deadline = Nothing
                            }
                    )
            }

-- | The envelope a row decodes to, or why not.
known :: Decoded -> Either Decoded Envelope
known = \case
    Known e -> Right e
    other -> Left other

-- | The event a row decodes to, or why not.
eventOf :: EventRow -> Either Decoded Event
eventOf = fmap (.event) . known . decodeRow shipped

-- | This kernel does not know the row, and keeps its type, version and data.
readsAsUnknown :: (HasCallStack) => EventRow -> Expectation
readsAsUnknown row = decodeRow shipped row `shouldBe` Unknown (unknownOf row)

-- | The row as not readable by this kernel.
unknownOf :: EventRow -> UnknownEvent
unknownOf = unknownFor NotReadable

-- | The row as unknown for this cause: its type, version and data as stored.
unknownFor :: Cause -> EventRow -> UnknownEvent
unknownFor cause row =
    UnknownEvent
        { eventType = row.eventType
        , schemaVersion = row.schemaVersion
        , payload = row.payload
        , cause
        }

-- | The event's type, out of any scope: one label per type a property draws.
typeOf :: Envelope -> LabelName
typeOf e = fromString (Text.unpack (snd (unqualify (eventType e.event))))

{- | The value with one of its objects, at any depth, changed by @change@:
the codec's objects only, never inside a stopgap's @value@, the user's data.
-}
atSomeObject :: (Object -> Gen Object) -> Value -> Gen Value
atSomeObject change = \case
    Object o ->
        Gen.choice $
            (Object <$> change o)
                : [ Object . (\v' -> KeyMap.insert k v' o) <$> atSomeObject change v
                  | (k, v) <- KeyMap.toList o
                  , k /= "value"
                  , holdsObject v
                  ]
    Array vs ->
        Gen.choice
            [ (\v' -> toJSON (before <> (v' : after))) <$> atSomeObject change v
            | i <- [0 .. length vs - 1]
            , (before, v : after) <- [splitAt i (toList vs)]
            , holdsObject v
            ]
    other -> pure other
  where
    holdsObject = \case
        Object _ -> True
        Array vs -> any holdsObject vs
        _ -> False

-- | An object one change from this one: a key added, its value replaced, or dropped.
nearby :: Object -> Gen Object
nearby o =
    Gen.choice $
        ( KeyMap.insert
            <$> Gen.choice (keyOf : [Gen.element keys | not (null keys)])
            <*> genJson
            <*> pure o
        )
            : [(`KeyMap.delete` o) <$> Gen.element keys | not (null keys)]
  where
    keys = KeyMap.keys o

keyOf :: Gen Key.Key
keyOf = Key.fromText <$> genText

-- | The payload as an event written before this key was.
without :: Key.Key -> Text -> Value
without key payload = case payloadValue payload of
    Object o -> Object (KeyMap.delete key o)
    other -> other

payloadValue :: Text -> Value
payloadValue =
    either (error . ("a payload that is no JSON: " <>)) id
        . Aeson.eitherDecodeStrictText

jsonText :: Value -> Text
jsonText = Lazy.toStrict . Lazy.decodeUtf8 . encode

-- | A plan chief confirmed, as it read it.
confirmedPlan :: Chief.PlanFile
confirmedPlan = Chief.PlanFile (absolutePath "/w/plan.md") (sha256Of "abc")

inboxItem :: Text -> Chief.ItemKey
inboxItem = Chief.ItemKey . Digest

{- | Every case of each nullary enum a payload holds, as the log spells it.
A flow's name is not one: like a role's (@review-lead@), it is the name
@state init --flow@ takes, so it is kebab-case ('kebabCase').
-}
enumSpellings :: [Text]
enumSpellings =
    concat
        [ map questionKindName [minBound ..]
        , map areaName [minBound ..]
        , map judgementName [minBound ..]
        , map planName [minBound ..]
        , map causeText [minBound ..]
        , map waitingText [minBound ..]
        , map fuelName [minBound ..]
        , map topicText [minBound ..]
        , map fileKindText [minBound ..]
        , map urlKindText [minBound ..]
        , map handoverReasonText [minBound ..]
        , map Chief.actCaseText [minBound ..]
        , map gapKindText [minBound ..]
        , map gapSourceText [minBound ..]
        , map severityText [minBound ..]
        , map tokenWordName [minBound ..]
        , map errorKindText [minBound ..]
        , map sessionEndReasonText [minBound ..]
        , map spawnRefusalText [minBound ..]
        , map relayRefusalText [minBound ..]
        , map refusalCaseText [minBound ..]
        , map repairCaseText [minBound ..]
        , map sourceOriginText [minBound ..]
        , map sourceKindText [minBound ..]
        , map changeCaseText [minBound ..]
        , map severityName [minBound ..]
        , map Review.exposureName [minBound ..]
        , map dropReasonCaseText [minBound ..]
        , map categoryCaseText [minBound ..]
        , map confidenceText [minBound ..]
        , map Verification.verificationCaseText [minBound ..]
        , map Verification.fixVerdictCaseText [minBound ..]
        ]

-- | Lowercase snake_case: words of @a-z@ and @0-9@, joined by single underscores.
snakeCase :: Text -> Bool
snakeCase = lowerWordsJoinedBy "_"

-- | Lowercase kebab-case: words of @a-z@ and @0-9@, joined by single hyphens.
kebabCase :: Text -> Bool
kebabCase = lowerWordsJoinedBy "-"

lowerWordsJoinedBy :: Text -> Text -> Bool
lowerWordsJoinedBy separator = all isWord . Text.splitOn separator
  where
    isWord word = not (Text.null word) && Text.all (\c -> isAsciiLower c || isDigit c) word

-- | These events' payloads as one JSON array, a payload a line, each verbatim.
payloads :: NonEmpty Event -> Text
payloads events =
    "[\n"
        <> Text.intercalate ",\n" [(eventRow (line 1 e)).payload | e <- toList events]
        <> "\n]\n"

{- | An event of each type but a step's outcome, in each case of the unions
it holds, but a merge's record ('recordedMerges'): its golden is
@payload/<type>.json@.
-}
eventGoldens :: [NonEmpty Event]
eventGoldens =
    [ OfEngine
        ( Started
            ( Start
                (Leads Engineer)
                "/notes/r7f2"
                (ByUser OwnPr)
                (Set.fromList [minBound ..])
                (absolutePath "/work/r7f2")
                (Just (Repo "o" "r"))
                (Just (UTCTime (fromGregorian 2026 12 10) 43200))
            )
        )
        :| [ OfEngine
                ( Started
                    ( Start
                        (Leads Architect)
                        "/n"
                        (ByCaller (RoundOn pr))
                        Set.empty
                        (absolutePath "/w")
                        Nothing
                        Nothing
                    )
                )
           , OfEngine
                ( Started
                    ( Start
                        (Leads TenX)
                        "/n"
                        (ByRole (Parent parent (InFan (Tasked (TaskId "t1")))) OwnPr ChildConfirms)
                        (Set.singleton Await)
                        (absolutePath "/w")
                        Nothing
                        Nothing
                    )
                )
           , OfEngine
                ( Started
                    ( Start
                        (Leads Engineer)
                        "/n"
                        (ByRole (Parent parent (InFan Untasked)) (RoundOn pr) ParentDecided)
                        Set.empty
                        (absolutePath "/w")
                        Nothing
                        Nothing
                    )
                )
           , OfEngine
                ( Started
                    ( Start
                        (Leads Architect)
                        "/n"
                        (ByRole (Parent parent Direct) OwnPr ChildConfirms)
                        Set.empty
                        (absolutePath "/w")
                        Nothing
                        Nothing
                    )
                )
           , OfEngine
                ( Started
                    ( Start
                        (Reviews Review (ReviewsPr pr))
                        "/n"
                        (ByUser OwnPr)
                        Set.empty
                        (absolutePath "/w")
                        (Just (Repo "o" "r"))
                        Nothing
                    )
                )
           , OfEngine
                ( Started
                    ( Start
                        (Reviews Review (ReviewsFrom (Branch "main")))
                        "/n"
                        (ByRole (Parent parent Direct) OwnPr ChildConfirms)
                        Set.empty
                        (absolutePath "/w")
                        Nothing
                        Nothing
                    )
                )
           ]
    , OfEngine (Extended "the plan grew a slice") :| []
    , OfEngine (Reopened "the blocker is fixed") :| []
    , OfFeedback (FedBack Negative (titled "the button reads Save, not Submit"))
        :| [ OfFeedback (FedBack Neutral (titled "the copy is fine"))
           , OfFeedback (FedBack Positive (titled "fast and clean"))
           ]
    , OfGap
        ( Gapped
            ( Gap
                Gap.Harness
                Kernel
                Blocker
                (GapArea (oneLine "implement"))
                (gapText "no test drives the CLI's --help")
                implementer
                [OfEvent (EventRef parent 4), OfUrl (uri "https://github.com/o/r/issues/9")]
            )
        )
        :| [ OfGap
                ( Gapped
                    ( Gap
                        Gap.Code
                        Gap.Other
                        Slowdown
                        (GapArea (oneLine "plan"))
                        (gapText "slow")
                        (AgentRole "engineer")
                        []
                    )
                )
           ]
    , OfGap (GapMoved 3 (Propose (uri "https://github.com/o/r/pull/8"))) :| []
    , OfGap (GapMoved 3 (Close (Fixed (uri "https://github.com/o/r/pull/8")))) :| []
    , OfGap (GapMoved 3 (Close (WontFix (oneLine "out of scope")))) :| []
    , OfGap (GapSourced 3 Gap.Code)
        :| [OfGap (GapSourced 3 Gap.Setup), OfGap (GapSourced 3 Gap.Harness)]
    , OfGap (GapSame 3 (EventRef (runId "a1b2") 4)) :| []
    , OfEngine (Stopped (Stop (Gave Blocked) "no access to the repo"))
        :| [OfEngine (Stopped (Stop ClosedByChief "its session is gone"))]
    , OfEngine (Overridden (StateName "review") "the user said so") :| []
    , OfEngine
        (Refused (Note (RefusalCode "no_edge") "no such step" "run state next"))
        :| []
    , OfQuestion
        ( Asked
            (Asking (Question qid Design (oneLine "v1 or v2?")) (StateName "plan") Itself)
            mempty
        )
        :| [ OfQuestion
                ( Asked
                    ( Asking
                        (Question qid Fact (oneLine "which port?"))
                        (StateName "plan")
                        (Subagent researcher)
                    )
                    mempty
                )
           , OfQuestion
                ( Asked
                    ( Asking
                        (Question qid Stuck (oneLine "what now?"))
                        (StateName "plan")
                        (ChildRun child)
                    )
                    mempty
                )
           , OfQuestion
                ( Asked
                    (Asking (Question qid Design (oneLine "v1 or v2?")) (StateName "plan") Itself)
                    (runLabels ["code", "Design"])
                )
           ]
    , OfQuestion (RetaggedSecurity qid) :| []
    , ruled Nothing Routine
        :| [ ruled (Just (AnsweredBy (Numbered parent 4))) Routine
           , ruled (Just (AnsweredBy (Hashed (Digest "0123456789abcdef")))) Routine
           , ruled (Just (Obvious (oneLine "the docs say so"))) Routine
           , ruled Nothing Important
           ]
    , OfQuestion (Forwarded qid TheUser)
        :| [ OfQuestion (Forwarded qid (ParentRun parent))
           , OfQuestion (Forwarded qid TheCaller)
           ]
    , answeredHere qid (Chose "v2") TheUser
        :| [ answeredHere qid (Other "neither") (ParentRun parent)
           , answeredHere qid (Chose "v1") TheCaller
           , OfQuestion
                (Answered qid (Chose "v1") TheUser (UserSaid (verbatim "K52 A,\nN7 3")))
           , OfQuestion
                (Answered qid (Chose "v1") TheUser (provenBy "no new verb" (InstructedLine 3)))
           , OfQuestion
                ( Answered
                    qid
                    (Chose "v1")
                    TheUser
                    ( provenBy
                        "no new verb"
                        ( RepoFile
                            (Repo "o" "r")
                            (Sha "0123456789abcdef0123456789abcdef01234567")
                            (Review.path "docs/x.md")
                            (Review.line 12)
                        )
                    )
                )
           , OfQuestion
                ( Answered
                    qid
                    (Chose "v1")
                    TheUser
                    (provenBy "small plans" (PermittedPlan 3 confirmedPlan))
                )
           , (OfQuestion . Answered qid (Chose "v1") TheUser) . ByProof $
                Proof
                    (runId "f1")
                    (PermittedPlan 3 confirmedPlan)
                    (Verification.Quote (titled "small plans"))
                    Nothing
           ]
    , OfQuestion (QuestionParked qid (oneLine "waits on the user")) :| []
    , OfWorkgraph (Spawning t1) :| []
    , OfWorkgraph (Spawned (Child child (Tasked t1) "/wt/t1"))
        :| [OfWorkgraph (Spawned (Child child Untasked "/wt/c1"))]
    , OfWorkgraph (Resumed child (Just t1)) :| [OfWorkgraph (Resumed child Nothing)]
    , OfWorkgraph (Gone child (HandoverBy User))
        :| [ OfWorkgraph (Gone child (HandoverBy Context))
           , OfWorkgraph (Gone child (HandoverBy Crash))
           , OfWorkgraph (Gone child (Released (oneLine "its session closed")))
           ]
    , OfWorkgraph
        ( HandedBack
            child
            (Just t1)
            (Finished (oneLine "READY https://github.com/o/r/pull/7") Routine)
        )
        :| [ OfWorkgraph (HandedBack child (Just t1) (AsksUp qid))
           , OfWorkgraph
                (HandedBack child (Just t1) (Awaits Ci (oneLine "https://github.com/o/r/pull/7")))
           , OfWorkgraph
                ( HandedBack
                    child
                    (Just t1)
                    (Awaits Merge (oneLine "https://github.com/o/r/pull/7"))
                )
           , OfWorkgraph
                ( HandedBack
                    child
                    (Just t1)
                    (Ended (Stop OutOfRounds "three rounds, still red"))
                )
           , OfWorkgraph
                ( HandedBack
                    child
                    Nothing
                    (Finished (oneLine "READY https://github.com/o/r/pull/7") Routine)
                )
           , OfWorkgraph
                ( HandedBack
                    child
                    (Just t1)
                    (Finished (oneLine "READY https://github.com/o/r/pull/7") Important)
                )
           ]
    , OfWorkgraph (TaskMoved t1 (InCi pr))
        :| [ OfWorkgraph (TaskMoved t1 (InReview pr))
           , OfWorkgraph (TaskMoved t1 (Merged pr))
           , OfWorkgraph (TaskMoved t1 (Kept pr))
           , OfWorkgraph (TaskMoved t1 (Round pr))
           , OfWorkgraph (TaskMoved t1 (Parked "waits on a decision" (Just pr)))
           , OfWorkgraph (TaskMoved t1 (Parked "waits on a decision" Nothing))
           , OfWorkgraph (TaskMoved t1 (Delivered pr))
           ]
    , OfWorkgraph (Held t1 pr) :| []
    , OfWorkgraph (ActedOn t1 pr) :| []
    , OfWorkgraph (TaskAdded 9 everyKey)
        :| [ OfWorkgraph
                (TaskAdded 9 (plainTask "t1" []) {Artifact.base = OnEpic (epicNamed "payments")})
           ]
    , OfEngine Restarted :| []
    , OfEngine (WorkerHandedBack implementer (oneLine "READY abc123")) :| []
    , OfEngine (AgentEnded agent) :| []
    , OfEngine (Voided 7 "logged in the wrong run") :| []
    , OfEngine (WorktreeMoved (absolutePath "/work/b") (Just (Repo "o" "r")))
        :| [OfEngine (WorktreeMoved (absolutePath "/work/c") Nothing)]
    , OfNote
        ( ArtifactLogged
            ( File
                ( FileArtifact
                    Plan
                    (FileRef (absolutePath "/notes/r7f2/plan.md") (sha256Of "abc") (Size 3))
                )
            )
            (Just 4)
            (Just (SpanId 9))
            mempty
            Core
        )
        :| [ OfNote
                ( ArtifactLogged
                    (Registry.Url Pr (uri "https://github.com/o/r/pull/7"))
                    Nothing
                    Nothing
                    mempty
                    Useful
                )
           , OfNote
                ( ArtifactLogged
                    (Registry.Url Pr (uri "https://github.com/o/r/pull/7"))
                    Nothing
                    Nothing
                    (runLabels ["design", "v2.1_draft-B"])
                    Archive
                )
           ]
    , OfNote (Noted "decisions" "the cap stays at 1 MiB" mempty Core)
        :| [ OfNote
                (Noted "decisions" "the cap stays at 1 MiB" (runLabels ["design"]) Useful)
           ]
    , OfNote (Retiered 12 (Ranked Core BySorting))
        :| map
            (OfNote . Retiered 12)
            [ Ranked Useful BySorting
            , Ranked Archive BySorting
            , Ranked Core ByRest
            , Note.Fixed Core (verbatim "make it read only, dumb models too")
            , MergedUnder 14
            ]
    , OfNote
        ( UserMessage
            ( Message
                (MessageId (titled "3f1c5b1e-0d0a-4c43-9f0e-2b7f0a1f6a11"))
                (verbatim "make it read only\n[image]")
                (UTCTime (fromGregorian 2027 1 2) 52810.931)
            )
        )
        :| []
    , OfNote
        (FactLogged (Note.Fact (verbatim "Pages are 25,000 bytes") Nothing ByLead []))
        :| map
            (OfNote . FactLogged)
            [ Note.Fact
                (verbatim "1. No hook saves the prompt - hooks.nix:33 - verified")
                (Just (titled "hooks.nix:33"))
                (FromReport (SpanId 9) NumberedLine)
                [ Cited
                    (spelled "not a path" parsePath "nix/hooks.nix")
                    ( spelled
                        "not a span"
                        (\(from, to) -> join (lineSpan <$> lineFrom from <*> lineFrom to))
                        (33, 34)
                    )
                    (verbatim "a = 1;\nb = 2;")
                ]
            , Note.Fact (verbatim "## Notes") Nothing (FromReport (SpanId 9) Remainder) []
            ]
    , OfPlanning (PlanChanged (verbatim "use Postgres instead\nkeep the rest")) :| []
    , HandedOver
        ( Handover
            Context
            (verbatim "slice A built")
            (verbatim "build slice B" :| [verbatim "open the PR"])
            mempty
        )
        :| [ HandedOver
                ( Handover
                    Context
                    (verbatim "slice A built")
                    (verbatim "build slice B" :| [])
                    (Set.fromList [7, 12])
                )
           ]
    , OfEngine
        ( SessionStarted
            ( Session
                (Harness "claude-code")
                (Just (absolutePath "/home/u/t.jsonl"))
                (Just (absolutePath "/home/u/repo"))
                (ByHarness Startup)
                (Just (Model "opus" (Just (Provider "anthropic"))))
            )
        )
        :| [ OfEngine
                ( SessionStarted
                    ( Session
                        (Harness "opencode")
                        Nothing
                        Nothing
                        (ByHarness Trigger.Resumed)
                        Nothing
                    )
                )
           , OfEngine
                ( SessionStarted
                    ( Session
                        (Harness "opencode")
                        Nothing
                        Nothing
                        (ByHarness Trigger.Resumed)
                        (Just (Model "glm-5" Nothing))
                    )
                )
           , OfEngine
                ( SessionStarted
                    ( Session
                        (Harness "claude-code")
                        Nothing
                        Nothing
                        (ByInit (Just (AgentId "a1b2c3")))
                        Nothing
                    )
                )
           ]
    , OfEngine
        ( SpanStarted
            ( SpanStart
                implementer
                implementer
                (Harness "claude-code")
                "Build slice A.\nFuel: Max."
                (Just (SpanId 3))
                (Just (Model "opus" (Just (Provider "anthropic"))))
                (Just (StateName "build/implement"))
                ( InRepo
                    (absolutePath "/work/p3-parser")
                    (Sha "89abcdef0123456789abcdef0123456789abcdef")
                )
                Fresh
            )
        )
        :| [ OfEngine
                ( SpanStarted
                    ( SpanStart
                        (AgentRole "Explore")
                        (AgentRole "Explore")
                        (Harness "opencode")
                        "find the codec"
                        Nothing
                        Nothing
                        Nothing
                        NoRepo
                        Fresh
                    )
                )
           , OfEngine
                ( SpanStarted
                    ( SpanStart
                        (AgentRole "Explore")
                        (AgentRole "Explore")
                        (Harness "opencode")
                        "find the codec"
                        Nothing
                        (Just (Model "deepseek-v4" Nothing))
                        Nothing
                        NoRepo
                        Fresh
                    )
                )
           ]
    , OfEngine
        ( SpanEnded
            (SpanId 5)
            (WithHandback (Told ReadyWord) "READY built\nTouches: none")
            ( Response
                (Usage (Just 1200) (Just 300) (Just 800) (Just 100) (Just 900))
                (Just (ModelId "claude-opus-4-5"))
            )
            (Just (Sha "0123456789abcdef0123456789abcdef01234567"))
        )
        :| [ OfEngine
                ( SpanEnded
                    (SpanId 5)
                    (WithHandback (Told BlockedWord) "BLOCKED no access")
                    (Response (Usage (Just 10) Nothing Nothing Nothing Nothing) Nothing)
                    Nothing
                )
           , OfEngine
                ( SpanEnded
                    (SpanId 8)
                    (WithHandback (Rejected (titled "no ## Coverage section")) "READY\nOk.")
                    unreported
                    Nothing
                )
           , OfEngine
                ( SpanEnded
                    (SpanId 9)
                    ( WithHandback
                        (Trimmed ReadyWord ("F2 :3 Major no path\n   Why.\n   Fix: Fix." :| []))
                        "READY\n## Coverage\nsrc/Main.hs\n## Findings\nF2 :3 Major no path\n   Why.\n   Fix: Fix."
                    )
                    unreported
                    Nothing
                )
           , OfEngine
                ( SpanEnded
                    (SpanId 10)
                    ( WithHandback
                        ( Concerned
                            BlockedWord
                            (Concern ("Unread above every section: No shell." :| ["No verdict on R1."]))
                        )
                        "BLOCKED no access\nNo shell."
                    )
                    unreported
                    Nothing
                )
           , OfEngine (SpanEnded (SpanId 6) (NoHandback Nothing) unreported Nothing)
           , OfEngine
                ( SpanEnded
                    (SpanId 7)
                    (NoHandback (Just "Built it.\nAll green."))
                    (Response (Usage (Just 50) Nothing Nothing Nothing Nothing) Nothing)
                    Nothing
                )
           ]
    , OfEngine (SpanBound (SpanId 5) agent) :| []
    , OfWorkgraph (EpicMoved payments (Opens (Repo "o" "r") (Branch "epic/payments")))
        :| []
    , OfWorkgraph (EpicMoved payments (Readies pr)) :| []
    , OfWorkgraph (EpicMoved payments Merges) :| []
    , OfWorkgraph (TaskHead t1 (Sha "0123456789abcdef0123456789abcdef01234567")) :| []
    , OfWorkgraph (TaskBaseChanged t1 OnDefault (titled "t2 merged") DepsKept)
        :| [ OfWorkgraph (TaskBaseChanged t1 (OnEpic payments) (titled "restack") DepsKept)
           , OfWorkgraph
                (TaskBaseChanged t1 (OnTask (TaskId "t2")) (titled "restack onto t2") DepsKept)
           , OfWorkgraph
                ( TaskBaseChanged
                    t1
                    (OnTask (TaskId "t3"))
                    (titled "restack onto a later task")
                    (DepsSet (Set.fromList [TaskId "t3", TaskId "t2"]))
                )
           , OfWorkgraph
                ( TaskBaseChanged
                    t1
                    OnDefault
                    (titled "its dependency dropped")
                    (DepsSet Set.empty)
                )
           ]
    , OfNote
        ( Instructed
            ( Instruction
                GoalInstruction
                (verbatim "Ship the stopgap rows.\nKeep it small.")
                Nothing
            )
            Nothing
        )
        :| [ OfNote
                ( Instructed
                    (Instruction ScopeInstruction (verbatim "only the kernel") Nothing)
                    (Just 4)
                )
           , OfNote
                ( Instructed
                    (Instruction RuleInstruction (verbatim "no new verb") Nothing)
                    Nothing
                )
           , OfNote
                ( Instructed
                    (Instruction PermissionInstruction (verbatim "you may rebase the epic") Nothing)
                    Nothing
                )
           , OfNote
                ( Instructed
                    ( Instruction
                        RuleInstruction
                        (verbatim "K52 B")
                        (Just (About qid (Chose "B")))
                    )
                    (Just 4)
                )
           , OfNote
                ( Instructed
                    ( Instruction
                        AutonomousInstruction
                        (verbatim "run the roadmap without me")
                        Nothing
                    )
                    Nothing
                )
           ]
    , OfEngine (Launched (launchIn (SessionId "s1"))) :| []
    , OfQuestion
        ( UserNeeded
            ( Need
                (titled "add the deploy key")
                (Set.fromList [t1, TaskRef (TaskId "t2") 9])
                (Just (uri "https://github.com/o/r/settings/keys"))
            )
        )
        :| [OfQuestion (UserNeeded (Need (titled "approve the app") Set.empty Nothing))]
    , OfQuestion (UserNeededDone 5 (Just (titled "added it")))
        :| [OfQuestion (UserNeededDone 5 Nothing)]
    , OfNote
        ( StopgapSet
            (StopgapAt Nothing (stopgapKey "deploy.window"))
            (ijson "{\"from\": \"09:00\", \"days\": [1, 2], \"note\": null}")
            (titled "no typed event holds it")
        )
        :| [ OfNote
                ( StopgapSet
                    (StopgapAt (Just t1) (stopgapKey "review.focus_area"))
                    (ijson "\"x\"")
                    (titled "the reviewer asked")
                )
           ]
    , OfNote
        ( StopgapUnset
            (StopgapAt Nothing (stopgapKey "deploy.window"))
            (titled "deployed")
        )
        :| [ OfNote
                ( StopgapUnset
                    (StopgapAt (Just t1) (stopgapKey "review.focus_area"))
                    (titled "reviewed")
                )
           ]
    , Observed (AgentErrored Main RateLimited "You've hit your limit")
        :| [ Observed (AgentErrored (AgentKey agent) kind "the error text")
           | kind <- [AuthFailed ..]
           ]
    , Observed (SessionEnded EndedByClear (Just 180000))
        :| [Observed (SessionEnded reason Nothing) | reason <- [EndedByResume ..]]
    , Observed (WatchdogWaited waited) :| []
    , Observed (WakeArmed (Quiet 1800)) :| []
    , Observed (WakeChecked (Woke Silent) (Quiet 1925))
        :| [Observed (WakeChecked (Woke UsageLimit) (Quiet 1860))]
        <> [Observed (WakeChecked (Slept reason) (Quiet 300)) | reason <- [minBound ..]]
    , Observed (HandoverContext (Tokens 312480)) :| []
    , Observed (ResumeContext (Tokens 41210)) :| []
    , Observed (ItemLoaded 17 (Tokens 2304)) :| []
    , Observed
        ( HandbackRefused
            (AgentKey agent)
            implementer
            (Just (SpanId 191))
            (NoArea "kernel src")
            "READY fixed"
        )
        :| [ Observed (HandbackRefused Main implementer Nothing refusal "AWAIT a review")
           | refusal <-
                [ NoToken
                , NoSimplified Nothing
                , NoSimplified (Just (Sha "0123456789abcdef0123456789abcdef01234567"))
                , NotAwaitable "a review" Nothing
                , NotAwaitable "a review" (Just child)
                , Why "the run stopped"
                ]
           ]
    , Observed
        ( HandbackRepaired
            (AgentRole "blockers-reviewer")
            (Review.findingId "1.blockers.4")
            (ExposureUnread "publik")
        )
        :| [ Observed
                ( HandbackRepaired
                    (AgentRole "verifier")
                    (Review.findingId "1.blockers.4")
                    (VerdictReread "1.blockers.4 unproven no caller reaches it")
                )
           , Observed
                ( HandbackRepaired
                    (AgentRole "blockers-reviewer")
                    (Review.findingId "1.blockers.4")
                    (PlaceReread "src/a.ts:12:5")
                )
           , Observed
                ( HandbackRepaired
                    (AgentRole "blockers-reviewer")
                    (Review.findingId "1.blockers.4")
                    (PlaceUnread "src/a.ts:x")
                )
           ]
    , Observed
        ( DecisionMade
            (Decision Lead Important (verbatim "Kept SQLite, a server adds a service"))
        )
        :| [ Observed
                ( DecisionMade
                    (Decision (Worker implementer) Routine (verbatim "One table\nper fact"))
                )
           ]
    , Observed
        ( CallDenied
            ( Denial
                (AgentKey agent)
                (Just (ToolCallId "toolu_1"))
                (ShellCall "git push")
                (Guard (GuardName "wait-guard"))
                "that blocker's own text"
            )
        )
        :| [ Observed
                (CallDenied (Denial Main Nothing (OtherCall (ToolName "WebFetch")) denier "no"))
           | denier <-
                [ Reviewer (Denied (Just (RuleName "Push To Main")))
                , Reviewer (Denied Nothing)
                , Reviewer NoVerdict
                , Reviewer Unavailable
                ]
           ]
    , Observed
        ( InputRepaired
            InputRepair {flag = FlagName "--tasks", given = "t1, t2", readAs = "t1,t2"}
        )
        :| []
    , SelfResumed (HardStopCrossed (Tokens 300000)) :| []
    , SelfResumed (DrainStarted (Tokens 400123)) :| []
    , SelfResumed (SpawnRefused (Just (AgentRole "engineer")) Draining)
        :| [ SelfResumed (SpawnRefused Nothing AtCap)
           , SelfResumed (SpawnRefused (Just (AgentRole "reviewer")) SpawnerOnly)
           , SelfResumed (SpawnRefused (Just (AgentRole "researcher")) NotReady)
           , SelfResumed (SpawnRefused (Just (AgentRole "verifier")) OffBrief)
           ]
    , SelfResumed DrainFinished :| []
    , SelfResumed
        ( SuccessorLaunched
            ( Launch
                (Successor (titled "run-0a1b-2") (titled "run-0a1b") (titled "linux-systemd"))
                2
            )
        )
        :| []
    , SelfResumed (RelayRefused StoppedRun)
        :| map (SelfResumed . RelayRefused) [FinishedRun ..]
    , SelfResumed PredecessorEnded :| []
    , SelfResumed Revived :| []
    , HandedOut TakenOver :| []
    , HandedOut PageOut :| []
    , HandedOut PageRefused :| []
    , HandedOut LastPageOut :| []
    , OfEngine (Titled (oneLine "Add the title event")) :| []
    , Chief
        ( Chief.ItemsShown
            ( Chief.Shown
                (inboxItem "0123456789abcdef")
                ["question", "r1", "3"]
                (Just (runId "r1"))
                Nothing
                :| [ Chief.Shown
                        (inboxItem "00000000000000ff")
                        ["main_red", "acme/api", "0a1b"]
                        Nothing
                        Nothing
                   , Chief.Shown
                        (inboxItem "00000000000000fe")
                        ["pr_red", "https://github.com/acme/api/pull/1", "0a1b"]
                        (Just (runId "r1"))
                        (Just (Url "https://github.com/acme/api/pull/1"))
                   ]
            )
        )
        :| []
    , Chief
        ( Chief.Acted
            ( actOn
                (inboxItem "0123456789abcdef" :| [inboxItem "00000000000000ff"])
                Chief.AnsweredCase
            )
        )
        :| map
            (Chief . Chief.Acted)
            ( map
                (actOn (inboxItem "0123456789abcdef" :| []))
                (filter (/= Chief.AnsweredCase) [minBound ..])
                <> [ Chief.Did
                        ( Chief.Answered
                            ( Chief.AnswerGiven
                                qid
                                (oneLine "Confirm the plan?")
                                reply
                                (EventRef (runId "a1") 9)
                                giver
                            )
                        )
                        []
                   | (reply, giver) <-
                        [ (Chose "v1", Chief.ChiefsProof)
                        , (Chose "v1", Chief.PlanPermission confirmedPlan)
                        , (Other "neither", Chief.UsersWords)
                        ]
                   ]
                <> [ Chief.Did
                        (Chief.Told (Chief.SentTo (Chief.Recipient "worker")) (verbatim "go\non"))
                        []
                   ]
            )
    , OfReview
        ( ReviewGathered
            Log.Gathered
            ( Log.DiffIndex
                ( Log.Diff
                    (Just (Branch "origin/main"))
                    (Just (Sha "0123456789abcdef0123456789abcdef01234567"))
                    (Just (Review.round' 2))
                    [Review.diffFile (Review.path "src/new.hs") Log.Added Nothing [Hunk 1 12]]
                    (Just (Lines 12 0))
                )
            )
        )
        :| OfReview
            ( ReviewGathered
                Log.Gathered
                ( diffIndex
                    [ Review.diffFile (Review.path "src/new.hs") Log.Added Nothing [Hunk 1 12]
                    , Review.diffFile
                        (Review.path "src/Main.hs")
                        Log.Modified
                        Nothing
                        [Hunk 3 2, Hunk 40 0]
                    , Review.diffFile (Review.path "src/old.hs") Log.Deleted Nothing []
                    , Review.diffFile
                        (Review.path "src/To.hs")
                        (Log.Renamed (Review.path "src/From.hs"))
                        Nothing
                        [Hunk 7 1]
                    , Review.diffFile
                        (Review.path "src/Copy.hs")
                        (Log.Copied (Review.path "src/Main.hs"))
                        Nothing
                        []
                    , Review.diffFile (Review.path "bin/run") Log.TypeChanged Nothing []
                    , Review.diffFile
                        (Review.path "package-lock.json")
                        Log.Modified
                        (Just Generated)
                        [Hunk 1 300]
                    , Review.diffFile
                        (Review.path "vendor/lib.js")
                        Log.Added
                        (Just Vendored)
                        [Hunk 1 80]
                    , Review.diffFile
                        (Review.path "fixtures/big.json")
                        Log.Added
                        (Just Noise)
                        [Hunk 1 900]
                    , (Review.diffFile (Review.path "src/lib.rs") Log.Modified Nothing [Hunk 1 40])
                        { Log.marks =
                            noMarks {testSpans = [Review.spanning (Review.line 20) (Review.line 38)]}
                        }
                    , (Review.diffFile (Review.path "src/Helpers.hs") Log.Added Nothing [Hunk 1 9])
                        { Log.marks = noMarks {testAttr = Set}
                        }
                    , (Review.diffFile (Review.path "tests/real.rs") Log.Modified Nothing [Hunk 2 3])
                        { Log.marks = noMarks {testAttr = Unset}
                        }
                    ]
                    Nothing
                )
            )
        : [ OfReview (ReviewGathered origin (Log.Body kind body))
          | (origin, kind, body) <-
                (Log.Inherited, Log.EarlierThreads, "")
                    : [(Log.Gathered, kind, "the text gathered") | kind <- [minBound ..]]
          ]
            <> [OfReview (ReviewGathered Log.Gathered (Log.Conversation limiterConversation))]
    , OfReview
        ( CausesListed
            ( Cause.Listing
                [titled "an empty body drops the request - verified, src/Api.hs:40"]
                1
            )
        )
        :| [OfReview (CausesListed (Cause.Listing [] 0))]
    , OfReview
        ( CauseOwned
            (causeId 1)
            (Cause.OwnedBy (Cause.LaneSlot BlockersLane (Log.Planned (shardId "api"))))
        )
        :| [ OfReview
                ( CauseOwned
                    (causeId 2)
                    (Cause.OwnedBy (Cause.LaneSlot BlockersLane Log.WholeDiff))
                )
           , OfReview
                ( CauseOwned
                    (causeId 3)
                    (Cause.Settled (titled "no lane reads the deploy script"))
                )
           ]
    , OfReview
        ( ShardPlanned
            ( Log.Shard
                (shardId "api")
                (titled "the HTTP layer")
                (titled "its handlers change together")
                (Review.path "src/Api.hs" :| [Review.path "src/Api/Auth.hs"])
                [Review.path "src/Db.hs"]
                [Review.path "src/OldApi.hs"]
                Log.Whole
            )
        )
        :| [ OfReview
                ( ShardPlanned
                    ( Log.Shard
                        (shardId "specs")
                        (titled "the API's tests")
                        (titled "they pin the handlers")
                        (Review.path "test/Api" :| [])
                        []
                        []
                        Log.TestsOnly
                    )
                )
           ]
    , OfReview (ShardDropped (shardId "api")) :| []
    , OfReview
        ( FileDeferred
            (Review.path "vendor")
            (titled "third-party code, reviewed where it comes from")
        )
        :| []
    , OfReview
        (FileReviewed (LaneId BlockersLane) Log.WholeDiff (Review.path "src/Main.hs"))
        :| [ OfReview
                ( FileReviewed
                    (GroupId 2)
                    (Log.Planned (shardId "api"))
                    (Review.path "src/Api.hs")
                )
           ]
    , OfReview
        ( FindingRaised
            (Log.At (Log.ThisRound Log.WholeDiff Nothing))
            (raisedAt "1.blockers.1" (atLine (Review.path "src/Main.hs") (Review.line 42)))
        )
        :| [ OfReview
                ( FindingRaised
                    (Log.At (Log.ThisRound Log.WholeDiff Nothing))
                    ( raisedAt
                        "1.blockers.2"
                        ( AtLines
                            (Review.path "src/Main.hs")
                            (Review.spanning (Review.line 64) (Review.line 72))
                        )
                    )
                )
           , OfReview
                ( FindingRaised
                    (Log.At (Log.ThisRound (Log.Planned (shardId "api")) Nothing))
                    (raisedAt "2.G1.3" (InFile (Review.path "src/Api.hs")))
                )
           , OfReview
                ( FindingRaised
                    (Log.At (Log.PostedIn (Review.round' 2)))
                    (raisedAt "1.tests.1" (InFile (Review.path "src/Api.hs")))
                )
           , OfReview
                ( FindingRaised
                    (Log.FromConcern (Review.no 1))
                    (raisedAt "1.blockers.3" (InFile (Review.path "src/Main.hs")))
                )
           ]
        <> [ OfReview
                ( FindingRaised
                    (Log.At (Log.ThisRound Log.WholeDiff Nothing))
                    (raisedAt fid (InFile (Review.path "src/Main.hs")))
                        { Review.exposure = Review.Stated exposure
                        }
                )
           | (fid, exposure) <-
                zip
                    ["1.blockers.4", "1.blockers.5", "1.blockers.6", "1.blockers.7", "1.blockers.8"]
                    [minBound .. maxBound]
           ]
    , OfReview
        ( FindingTriaged
            (Review.findingId "1.blockers.1")
            (Review.Kept Review.Major (Review.Bug Review.Confirmed))
        )
        :| [ OfReview
                ( FindingTriaged
                    (Review.findingId "1.blockers.1")
                    (Review.Kept Review.Minor category)
                )
           | category <-
                [ Review.Security Review.Potential (Review.cweIdFrom 79)
                , Review.Security Review.Confirmed Nothing
                , Review.DataIntegrity Review.Potential
                , Review.Requirement (requirementId 2)
                , Review.Performance
                , Review.Design
                , Review.Rule (Review.path ".claude/rules/haskell.md")
                , Review.TestGap
                , Review.Other
                ]
           ]
        <> [ OfReview
                (FindingTriaged (Review.findingId "1.blockers.1") (Review.Dropped reason))
           | reason <- map Review.Discarded discards <> [Review.Fixed, Review.Refuted]
           ]
    , OfReview
        ( FindingVerified
            (Review.findingId "1.blockers.1")
            ( Verification.Proven
                Review.Blocker
                (Review.quoted "src/Api.hs" 42 "token == expected")
                ( Just
                    ( Verification.Reach
                        ( atLine (Review.path "src/Main.hs") (Review.line 9)
                            :| [ AtLines
                                    (Review.path "src/Api.hs")
                                    (Review.spanning (Review.line 40) (Review.line 42))
                               , InFile (Review.path "src/Token.hs")
                               ]
                        )
                    )
                )
                Verification.FixKept
            )
        )
        :| [ OfReview
                ( FindingVerified
                    (Review.findingId "1.blockers.1")
                    ( Verification.Proven
                        Review.Minor
                        (Review.quoted "src/Api.hs" 42 "expected")
                        Nothing
                        fix
                    )
                )
           | fix <-
                [ Verification.FixImproved (titled "compare in constant time")
                , Verification.FixDropped
                    (Review.reason "the fix breaks the old clients")
                ]
           ]
        <> [ OfReview
                ( FindingVerified
                    (Review.findingId "1.blockers.2")
                    ( Verification.Unproven
                        (Review.reason "no caller reaches the handler")
                    )
                )
           , OfReview
                ( FindingVerified
                    (Review.findingId "1.blockers.3")
                    ( Verification.Disproven
                        (Review.reason "the token is checked first")
                        (Review.quoted "src/Main.hs" 12 "checkToken req")
                    )
                )
           ]
    , OfReview
        ( VerifierPlanted
            (Verification.VerifierGroup 1)
            (Review.findingId "1.blockers.1" :| [Review.findingId "1.blockers.2"])
        )
        :| []
    , OfReview (VerifiersPastCap (Review.findingId "2.blockers.3" :| []))
        :| []
    , OfReview
        ( ConcernDropped
            (Review.concernId "1.blockers.c1")
            ( Review.Discard
                Review.OutsideDiff
                (Just (titled "the concern is about the old handler"))
            )
        )
        :| [ OfReview (ConcernDropped (Review.concernId "1.blockers.c1") discard)
           | discard <- discards
           ]
    , OfReview
        ( RequirementJudged
            (Slot (GroupId 1) (Log.Planned (shardId "api")))
            (requirementId 2)
            Met
            (titled "the handler checks the token")
        )
        :| [ OfReview
                ( RequirementJudged
                    (Slot (GroupId 1) Log.WholeDiff)
                    (requirementId 3)
                    judgement
                    (titled "no test reads the expiry")
                )
           | judgement <- [NotMet, Unverified]
           ]
    ]
        <> map (fmap Roadmap) roadmapGoldens
  where
    raisedAt fid location = Review.findingAt fid location Review.Blocker
    -- Each discard reason, the false positive's with a note.
    discards =
        [ Review.Discard (Review.Duplicate (Review.findingId "1.blockers.2")) Nothing
        , Review.Discard
            (Review.FalsePositive (Review.path "src/Main.hs") (Review.line 40))
            (Just (titled "line 40 resets the count first"))
        , Review.Discard Review.OutsideDiff Nothing
        , Review.Discard
            (Review.Disputed (titled "the limit is per process by design"))
            Nothing
        ]
    qid = QId child 3
    parent = runId "r7f2"
    child = runId "c1"
    t1 = TaskRef (TaskId "t1") 9
    researcher = AgentRole "researcher"
    implementer = AgentRole "implementer"
    agent = AgentId "a1b2"
    waited = aWait (on 36000) (on 36150.25) 5 429
    on = UTCTime (fromGregorian 2026 12 4)
    payments = epicNamed "payments"
    ruled basis =
        (OfQuestion . RuledOn qid)
            . Proposal (oneLine "v2") (oneLine "the docs say so") (oneLine "an hour") basis

-- | The roadmap's part of 'eventGoldens'.
roadmapGoldens :: [NonEmpty Roadmap.RoadmapEvent]
roadmapGoldens =
    [ Roadmap.ItemAdded
        ( Roadmap.itemWith
            Roadmap.TenXEngineer
            [Roadmap.lower, Roadmap.other]
            Roadmap.upper
        )
            { Roadmap.issues = [issue]
            , Roadmap.pr = Just Roadmap.onePr
            , Roadmap.source = Roadmap.TakenFrom (EventRef (runId "a1") 9)
            }
        :| [ Roadmap.ItemAdded
                (Roadmap.itemOf Roadmap.lower)
                    { Roadmap.until = Roadmap.UntilMerged
                    , Roadmap.source = Roadmap.AddedHere
                    }
           ]
    , Roadmap.ItemChanged
        Roadmap.upper
        ( Roadmap.Change
            (Just [issue])
            (Just (EventRef (runId "r7f2") 14))
            (Just Roadmap.TenXEngineer)
            (Just (Set.fromList [Roadmap.lower, Roadmap.other]))
            (Just Roadmap.UntilLive)
        )
        :| [ Roadmap.ItemChanged
                Roadmap.upper
                ( Roadmap.Change
                    (Just [])
                    Nothing
                    (Just Roadmap.Engineer)
                    (Just Set.empty)
                    (Just Roadmap.UntilMerged)
                )
           ]
    , Roadmap.ItemDropped Roadmap.lower :| []
    , Roadmap.ItemMovedFirst Roadmap.lower :| []
    , Roadmap.prSet :| []
    , Roadmap.takenOut :| []
    , Roadmap.building "s1" Roadmap.upper [Roadmap.lower, Roadmap.other]
        :| [Roadmap.building "s1" Roadmap.lower []]
    , Roadmap.PrSeen Roadmap.lower Roadmap.onePr Roadmap.sha
        <$> Roadmap.Merged
            :| map
                Roadmap.SeenUnmerged
                ( map Roadmap.Unfinished [minBound ..]
                    <> [ Roadmap.CanMerge
                       , Roadmap.Closed
                       , Roadmap.Cannot
                            (Roadmap.LacksHeadOf (Roadmap.lower :| [Roadmap.other]))
                       ]
                    <> map (Roadmap.Cannot . Roadmap.HasObstacle) [minBound ..]
                )
    , Roadmap.leftOpenThere :| []
    , Roadmap.needsUser :| [Roadmap.failed]
    , Roadmap.userDid :| [Roadmap.changed]
    , Roadmap.DeployRequested Roadmap.lower :| []
    , Roadmap.DeployLive Roadmap.lower :| []
    ]
  where
    issue = Url "https://github.com/acme/widgets/issues/272"

{- | A merge with a record of why it was right, in each case of the record's
unions. The golden is apart from @payload/chief_acted.json@, which holds the
acts from before merges told more.
-}
recordedMerges :: NonEmpty Event
recordedMerges =
    merged (Chief.AsItem Roadmap.lower) Chief.WithUser
        :| [merged Chief.OutsideRoadmap (Chief.Autonomous 12)]
  where
    merged mergedAs mode =
        Chief . Chief.Acted $
            Chief.Did
                ( Chief.Merged
                    (Url "https://github.com/acme/widgets/pull/1")
                    Roadmap.sha
                    ( Chief.Recorded
                        Chief.MergeRecord
                            { Chief.approved = Roadmap.otherSha
                            , Chief.mergedAs
                            , Chief.mode
                            }
                    )
                )
                [inboxItem "0123456789abcdef"]

{- | A step outcome of each payload shape, named by the shape: its golden
is @payload/outcome-<shape>.json@. Outcomes of one shape write the same keys.
-}
outcomeGoldens :: [(String, NonEmpty AnyOutcome)]
outcomeGoldens =
    [ ("none", outcome NotesDone :| [])
    , ("level", outcome (LevelSet Max) :| [])
    , ("path", outcome (PlanDone "/notes/r7f2/plan.md") :| [])
    ,
        ( "draft"
        , outcome (DraftDone (DraftPr pr (Branch "main") (Branch "feature"))) :| []
        )
    ,
        ( "commit"
        , outcome (ImplementDone (Commit sha (Set.fromList [minBound ..]))) :| []
        )
    , ("head", outcome (ReviewRows sha) :| [])
    ,
        ( "picks"
        , outcome
            ( PickLoop
                ( Picks
                    (Set.fromList [Label "A", Label "B"])
                    ( Map.fromList
                        [ (Keyed (requirementId 1) (Version 1), Met)
                        , (Keyed (requirementId 2) (Version 2), NotMet)
                        , (Legacy "the docs build", Unverified)
                        ]
                    )
                )
            )
            :| [outcome (PickFinal (Picks Set.empty Map.empty))]
        )
    , ("failing", outcome (AwaitCiRed sha (Check "lint" :| [Check "test"])) :| [])
    , ("url", outcome (TicketWritten ticket) :| [])
    ,
        ( "correction"
        , outcome (AdjustDone (corrected "keep the retry, drop the cache")) :| []
        )
    ,
        ( "tasks"
        , outcome (BreakdownDone engineers (listedOf (plainTask "t1" [] :| [everyKey])))
            :| []
        )
    ]
  where
    sha = Sha "0123456789abcdef0123456789abcdef01234567"

pr :: Url
pr = Url "https://github.com/o/r/pull/7"

ticket :: Url
ticket = Url "https://github.com/o/r/issues/3"

-- | A task that writes every key a task has, its tagged shape a round's.
everyKey :: Task
everyKey =
    (plainTask "t2" ["t1"])
        { fuel = Max
        , qa = True
        , heavy = True
        , security = Set.fromList [minBound ..]
        , shape = RoundOn pr
        , plan = ParentDecided
        , repo = Just (Repo "o" "r")
        , worktree = shellPath "/wt/t2"
        , Artifact.flow = TenXFlow
        , Artifact.base = OnTask (TaskId "t1")
        }

-- | #360's example line.
reviewRows :: Envelope
reviewRows =
    Envelope
        { source = Cli
        , seq = 12
        , ts = UTCTime (fromGregorian 2026 11 12) 36000
        , run = runId "r7f2"
        , head = Just (Sha "0123456789abcdef0123456789abcdef01234567")
        , session = Nothing
        , event = stepTook (ReviewRows (Sha "abc123"))
        }

-- | 'reviewRows' as a gathered diff index of these files and line counts.
gatheredIndex :: [Log.DiffFile] -> Maybe Lines -> Envelope
gatheredIndex files = gatheredAs . diffIndex files

-- | A diff index of these files and line counts, its base and round not known.
diffIndex :: [Log.DiffFile] -> Maybe Lines -> Log.Source
diffIndex files = Log.DiffIndex . Log.Diff Nothing Nothing Nothing files

-- | 'reviewRows' as this source, gathered by the run itself.
gatheredAs :: Log.Source -> Envelope
gatheredAs source = reviewRows {event = OfReview (ReviewGathered Log.Gathered source)}

-- | Picks of row A, with R1 met.
picked :: Envelope
picked =
    reviewRows
        { event =
            stepTook
                ( PickLoop
                    ( Picks
                        (Set.singleton (Label "A"))
                        (Map.singleton (Keyed (requirementId 1) (Version 1)) Met)
                    )
                )
        }

metR1 :: Text
metR1 =
    "{\"kind\":\"keyed\",\"requirement\":\"R1\",\"version\":1,\"outcome\":\"met\"}"

-- | The architect's picks of two of its actions.
flowPicks :: [Envelope]
flowPicks =
    [ reviewRows {event = Took mempty (pickOf "architect" "prompt")}
    , reviewRows {event = Took mempty (pickOf "prompt_kind" "10x")}
    ]

-- | A dumped void, reason @r@, of the seq this JSON number spells.
voidingSeq :: Text -> Text
voidingSeq n =
    dumped (OfEngine (Voided 7 "r")) `replacing` ("\"seq\":7", "\"seq\":" <> n)

-- | A started line naming parent run r7f2.
parentRun :: Envelope
parentRun =
    reviewRows
        { event =
            OfEngine
                ( Started
                    ( Start
                        (Leads Engineer)
                        "notes"
                        ( ByRole
                            (Parent (runId "r7f2") (InFan (Tasked (TaskId "t1"))))
                            OwnPr
                            ChildConfirms
                        )
                        mempty
                        (absolutePath "/work")
                        Nothing
                        Nothing
                    )
                )
        }

-- | 'reviewRows' with this event, as @state dump@ prints it.
dumped :: Event -> Text
dumped event = encodeLine reviewRows {event = event}

-- | An envelope's row as @state dump@ prints it.
encodeLine :: Envelope -> Text
encodeLine = dumpLine . eventRow

-- | A dumped row read back: its envelope, or the row this kernel does not read.
decodeLine :: Text -> Either Decoded Envelope
decodeLine raw =
    either (error . ("not a dumped row: " <>)) (known . decodeRow shipped) $
        Aeson.eitherDecodeStrictText raw >>= parseEither (withObject "row" rowOf)
  where
    rowOf o =
        EventRow
            <$> o .: "run_id"
            <*> o .: "seq"
            <*> o .: "schema_version"
            <*> o .: "type"
            <*> o .: "time"
            <*> o .: "session_id"
            <*> o .: "head_sha"
            <*> o .: "hook_digest"
            <*> (jsonText <$> o .: "data")

malformed :: Either Decoded a -> Bool
malformed = \case
    Left (Unknown _) -> True
    Left (Retired _) -> False
    Left (Known _) -> False
    Right _ -> False

-- | A row as any writer could leave it: a real one, any column changed.
genAnyRow :: Gen EventRow
genAnyRow = do
    row <- eventRow <$> genEnvelope
    kind <- Gen.element [row.eventType, "no_such_event", "legacy.note", "refusal"]
    version <- Gen.element [row.schemaVersion, 0, 2, maxBound]
    payload <- Gen.element [row.payload, "{}", "not json", "{\"message\":1}"]
    n <- Gen.element [row.seq, -1, 0]
    time <- Gen.element [row.time, "yesterday"]
    digest <- Gen.element [row.hookDigest, Just "XYZ", Just (Text.replicate 16 "0")]
    pure
        row
            { Row.eventType = kind
            , Row.schemaVersion = version
            , Row.payload = payload
            , Row.seq = n
            , Row.time = time
            , Row.hookDigest = digest
            }
