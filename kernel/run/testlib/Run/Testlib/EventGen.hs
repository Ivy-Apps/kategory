-- | Generators of any event and its line, which join every area, and lines on a log's questions.
module Run.Testlib.EventGen (
    genEnvelope,
    genEvent,
    genInstruction,
    genDecider,
    answeredHere,
    userAnswered,
    userSaid,
    told,
    goalTold,
    ruleTold,
    drafted,
    ticketWritten,
    provenBy,
    ruleAbout,
    asksWhich,
    asksText,
    asksAt,
    genStopgapEvent,
    genOutcomeNamed,
    outcomeNames,
    genItem,
    corrected,
    actOn,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Graph.Flow (ScopePath)
import Engine.Graph.Step (EventName, Outcome, SomeOutcome (..))
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Graph.Stored.Step.Fuel (Outcome (..))
import Engine.Graph.Stored.Step.Pick qualified as Pick
import Engine.Run.Stored.Event (EngineEvent (..), Note (..), RefusalCode (..))
import Engine.Testlib.ChildGen (genChild, genSaid, genStop)
import Engine.Testlib.SpanGen (
    genAgentGone,
    genResponse,
    genSpanEnding,
    genSpanStart,
    genTold,
 )
import Facts.Delivery.Api (Outcome (..))
import Facts.Feedback.Api (FeedbackEvent (..))
import Facts.Gaps.Api (GapEvent (..))
import Facts.Gaps.Testlib.GapGen (genGap, genGapMove)
import Facts.Notes.Api (
    About (..),
    Instruction (..),
    InstructionKind (..),
    NoteEvent (..),
 )
import Facts.Notes.Testlib.NotesGen (genFact, genMessage, genRetier)
import Facts.Notes.Testlib.StopgapGen (genStopgapAt)
import Facts.Planning.Api (
    Correction,
    Outcome (..),
    PlanningEvent (..),
    parseCorrection,
 )
import Facts.Questions.Api (
    Above (..),
    Asker (..),
    Asking (..),
    Decider (..),
    Kind,
    Proof (..),
    ProofSource (..),
    Question (..),
    QuestionEvent (..),
 )
import Facts.Questions.Testlib.QuestionGen (
    genAbove,
    genAsker,
    genNeed,
    genProposal,
    genQuestion,
    genReply,
 )
import Facts.Requirements.Api (RequirementEvent (..))
import Facts.Requirements.Testlib.RequirementGen (genRequirement)
import Facts.Review.Api (
    Outcome (..),
    ReviewEvent (..),
    ReviewerMove (..),
    Tier (..),
    Tiered (..),
    VerifierGroup (..),
    noFacts,
 )
import Facts.Review.Testlib.CauseGen (genCauseId, genListing, genOwner)
import Facts.Review.Testlib.FindingGen qualified as Review
import Facts.Review.Testlib.ReviewerGen (genFacts, genPlaced, genSlot, genTier)
import Facts.Review.Testlib.ShardGen (genRaise, genShard, genShardRef)
import Facts.Review.Testlib.SourceGen (genSource)
import Facts.Roadmap.Testlib.RoadmapGen (genRoadmapEvent)
import Facts.Workgraph.Api (Outcome (..), WorkgraphEvent (..), fanOuts)
import Facts.Workgraph.Testlib.EpicGen (genEpicMove)
import Facts.Workgraph.Testlib.SliceGen (
    genDepsEdit,
    genSlice,
    genSliceMove,
    genTaskState,
 )
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Chief.Data.Stored.Event qualified as Chief
import Run.Catalog (AnyOutcome (..), Layer (..), outcome, outcomeEvent)
import Run.Event
import Run.Role (drawnOutcomes)
import Run.Testlib.ChiefGen (genAct, genPlanFile, genShown)
import Run.Testlib.FlowGen (genScopePath)
import Run.Testlib.ObservationGen (genObservation, genSelfResume)
import Run.Testlib.SessionGen (
    genAgentLaunch,
    genHandover,
    genRunLabels,
    genSession,
    genStart,
 )
import Shared.Stored.FlowName (FlowName (..))
import Shared.Stored.Fuel (Fuel (..))
import Shared.Stored.Id (
    AgentId (..),
    EventRef (..),
    SessionId (..),
    SpanId (..),
    parseSessionId,
 )
import Shared.Stored.QId (QId (..))
import Shared.Stored.Quote (Quote (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.StepArtifact (
    Base (..),
    Branch (..),
    BreakdownTasks (..),
    Check (..),
    Commit (..),
    DraftPr (..),
    Picks (..),
    PlanCall (..),
    Sha (..),
    Shape (..),
    Task (..),
    TaskId (..),
    Url (..),
    nonBlankText,
 )
import Shared.Testlib.ArtifactGen (genEpicName, genSha)
import Shared.Testlib.IdGen (
    genDigest,
    genEventRef,
    genPicks,
    genQId,
    genRequirementId,
    genRunId,
    genSeq,
    genShardId,
    genSliceId,
    genTaskRef,
    genTime,
    genVerdicts,
 )
import Shared.Testlib.JsonGen (genIJson, genIJsonNatural)
import Shared.Testlib.PathGen (genAbsPath, genArtifact, genCommit)
import Shared.Testlib.Spelled (listedOf, oneLine, runId, titled, verbatim)
import Shared.Testlib.TaskGen (
    genBaseAt,
    genRepo,
    genTaskAt,
    genTaskNumber,
    genTasks,
 )
import Shared.Testlib.TextGen (genNonBlank, genOneLine, genText, genVerbatim)

genEnvelope :: Gen Envelope
genEnvelope =
    Envelope
        <$> Gen.choice [pure Cli, Hook <$> genDigest]
        <*> Gen.integral (Range.linear 1 100000)
        <*> genTime
        <*> genRunId
        <*> Gen.maybe genSha
        <*> Gen.maybe (Gen.mapMaybe parseSessionId genText)
        <*> genEvent

genEvent :: Gen Event
genEvent =
    Gen.choice
        [ OfEngine . Started <$> genStart
        , OfEngine . Extended <$> genText
        , OfGap . Gapped <$> genGap
        , Took <$> genScopePath <*> (Gen.element templates >>= like)
        , OfEngine . Stopped <$> genStop
        , OfEngine . Reopened <$> genText
        , OfEngine <$> (Overridden . StateName <$> genText <*> genText)
        , OfEngine . Refused
            <$> (Note . RefusalCode <$> genText <*> genText <*> genText)
        , OfQuestion
            <$> ( Asked
                    <$> (Asking <$> genQuestion <*> (StateName <$> genText) <*> genAsker)
                    <*> genRunLabels
                )
        , OfQuestion . RetaggedSecurity <$> genQId
        , OfQuestion <$> (RuledOn <$> genQId <*> genProposal)
        , OfQuestion <$> (Forwarded <$> genQId <*> genAbove)
        , OfQuestion
            <$> ( Answered
                    <$> genQId
                    <*> genReply
                    <*> genAbove
                    <*> genDecider
                )
        , OfQuestion <$> (QuestionParked <$> genQId <*> genOneLine)
        , OfWorkgraph . Spawning <$> genTaskRef
        , OfWorkgraph . Spawned <$> genChild
        , OfWorkgraph <$> (Resumed <$> genRunId <*> Gen.maybe genTaskRef)
        , OfWorkgraph <$> (Gone <$> genRunId <*> genAgentGone)
        , OfWorkgraph
            <$> ( HandedBack
                    <$> genRunId
                    <*> Gen.maybe genTaskRef
                    <*> genSaid
                )
        , OfWorkgraph <$> (TaskMoved <$> genTaskRef <*> genTaskState)
        , OfWorkgraph <$> (Held <$> genTaskRef <*> (Url <$> genText))
        , OfWorkgraph <$> (ActedOn <$> genTaskRef <*> (Url <$> genText))
        , OfWorkgraph
            <$> ( TaskAdded
                    <$> genSeq
                    <*> (genTaskNumber >>= genTaskAt)
                )
        , OfWorkgraph
            <$> ( TaskChanged
                    <$> genSeq
                    <*> (genTaskNumber >>= genTaskAt)
                )
        , pure (OfEngine Restarted)
        , OfEngine <$> (WorkerHandedBack . AgentRole <$> genText <*> genOneLine)
        , OfEngine . AgentEnded . AgentId <$> genText
        , OfEngine <$> (Voided <$> genIJsonNatural <*> genText)
        , OfEngine <$> (WorktreeMoved <$> genAbsPath <*> Gen.maybe genRepo)
        , genItem
        , OfNote <$> (Retiered <$> genIJsonNatural <*> genRetier genIJsonNatural)
        , OfNote . UserMessage <$> genMessage
        , OfNote . FactLogged <$> genFact
        , OfPlanning . PlanChanged <$> genVerbatim
        , HandedOver <$> genHandover
        , OfEngine . SessionStarted <$> genSession
        , OfGap <$> (GapMoved <$> genIJsonNatural <*> genGapMove)
        , OfGap <$> (GapSourced <$> genIJsonNatural <*> Gen.enumBounded)
        , OfGap <$> (GapSame <$> genIJsonNatural <*> genEventRef)
        , OfEngine . SpanStarted <$> genSpanStart
        , OfEngine
            <$> ( SpanEnded . SpanId
                    <$> genIJsonNatural
                    <*> genSpanEnding
                    <*> genResponse
                    <*> Gen.maybe genSha
                )
        , OfEngine
            <$> ( SpanBound . SpanId
                    <$> genIJsonNatural
                    <*> (AgentId <$> genText)
                )
        , OfWorkgraph <$> (EpicMoved <$> genEpicName <*> genEpicMove)
        , OfWorkgraph <$> (TaskHead <$> genTaskRef <*> genSha)
        , OfWorkgraph . TaskDropped <$> genTaskRef
        , OfWorkgraph
            <$> ( TaskBaseChanged
                    <$> genTaskRef
                    <*> (genTaskNumber >>= genBaseAt)
                    <*> genNonBlank
                    <*> genDepsEdit
                )
        , OfNote <$> (Instructed <$> genInstruction <*> Gen.maybe genSeq)
        , OfEngine . Launched <$> genAgentLaunch
        , OfQuestion . UserNeeded <$> genNeed
        , OfQuestion <$> (UserNeededDone <$> genSeq <*> Gen.maybe genNonBlank)
        , genStopgapEvent
        , OfWorkgraph . SliceAdded <$> genSlice
        , OfWorkgraph . SliceChanged <$> genSlice
        , OfWorkgraph . SliceDropped <$> genSliceId
        , OfWorkgraph <$> (SliceMoved <$> genSliceId <*> genSliceMove)
        , OfRequirement
            <$> ( RequirementAdded
                    <$> genRequirementId
                    <*> genRequirement
                )
        , OfRequirement
            <$> ( RequirementChanged
                    <$> genRequirementId
                    <*> genNonBlank
                )
        , OfRequirement . RequirementDropped <$> genRequirementId
        , OfFeedback <$> (FedBack <$> Gen.enumBounded <*> genNonBlank)
        , OfReview . ReviewerPlanted <$> genPlaced
        , OfReview . ReviewerDropped <$> genSlot
        , OfReview <$> (ReviewerMoved <$> genSlot <*> genReviewerMove)
        , OfReview <$> (ReviewGathered <$> Gen.enumBounded <*> genSource)
        , OfReview . CausesListed <$> genListing
        , OfReview <$> (CauseOwned <$> genCauseId <*> genOwner)
        , OfReview . ShardPlanned <$> genShard
        , OfReview . ShardDropped <$> genShardId
        , OfReview <$> (FileDeferred <$> Review.genPath <*> genNonBlank)
        , OfReview
            <$> ( FileReviewed
                    <$> Review.genReviewerId
                    <*> genShardRef
                    <*> Review.genPath
                )
        , OfReview
            <$> ( FindingRaised
                    <$> genRaise
                    <*> Review.genFinding Review.genFindingId Review.genLocation
                )
        , OfReview
            <$> ( FindingTriaged
                    <$> Review.genFindingId
                    <*> Review.genDecision
                )
        , OfReview
            <$> ( FindingVerified
                    <$> Review.genFindingId
                    <*> Review.genVerification
                )
        , OfReview
            <$> ( VerifierPlanted . VerifierGroup
                    <$> Gen.integral (Range.linear 1 60)
                    <*> Gen.nonEmpty (Range.linear 1 25) Review.genFindingId
                )
        , OfReview . VerifiersPastCap
            <$> Gen.nonEmpty (Range.linear 1 25) Review.genFindingId
        , OfReview
            <$> ( ConcernDropped
                    <$> Review.genConcernId
                    <*> Review.genDiscard
                )
        , OfReview
            <$> ( RequirementJudged
                    <$> genSlot
                    <*> genRequirementId
                    <*> Gen.enumBounded
                    <*> genNonBlank
                )
        , Observed <$> genObservation
        , SelfResumed <$> genSelfResume
        , HandedOut <$> Gen.enumBounded
        , OfEngine . Titled <$> genOneLine
        , Chief
            <$> Gen.choice
                [ Chief.ItemsShown <$> Gen.nonEmpty (Range.linear 1 3) genShown
                , Chief.Acted <$> genAct
                ]
        , Roadmap <$> genRoadmapEvent
        ]

-- | Any reviewer move, of every case.
genReviewerMove :: Gen ReviewerMove
genReviewerMove =
    Gen.choice
        [ pure ReviewerSent
        , ReviewerHandedBack <$> genTold <*> Gen.maybe genText
        , pure ReviewerStopped
        ]

-- | A note or an artifact: a line a tier ranks.
genItem :: Gen Event
genItem =
    Gen.choice
        [ OfNote
            <$> ( ArtifactLogged
                    <$> genArtifact
                    <*> Gen.maybe genIJsonNatural
                    <*> Gen.maybe (SpanId <$> genIJsonNatural)
                    <*> genRunLabels
                    <*> Gen.enumBounded
                )
        , OfNote
            <$> ( Noted
                    <$> genText
                    <*> genText
                    <*> genRunLabels
                    <*> Gen.enumBounded
                )
        ]

-- | One act of this case on these items, its own data fixed.
actOn :: NonEmpty Chief.ItemKey -> Chief.ActCase -> Chief.Act
actOn items = \case
    Chief.SeenCase -> Chief.Marked Chief.Seen items
    Chief.TakenCase -> Chief.Marked Chief.Taken items
    Chief.RoundStartedCase -> Chief.Marked Chief.RoundStarted items
    Chief.AnsweredCase ->
        did
            ( Chief.Answered
                ( Chief.AnswerGiven
                    (QId other 3)
                    (oneLine "Which?")
                    (Chose "A")
                    (EventRef other 5)
                    Chief.UsersWords
                )
            )
    Chief.ToldCase ->
        did
            (Chief.Told (Chief.LeadOf other (Chief.Address "uds:/s2")) (verbatim "go on"))
    Chief.MergedCase -> did (Chief.Merged url sha Chief.NotRecorded)
    Chief.ArchivedCase -> did (Chief.Archived other (SessionId "s2"))
    Chief.RevivedCase -> did (Chief.Revived other (SessionId "s3"))
    Chief.IssueClosedCase -> did (Chief.IssueClosed (Url "https://github.com/o/r/issues/7"))
  where
    did deed = Chief.Did deed (toList items)
    other = runId "z9"
    url = Url "https://github.com/o/r/pull/1"
    sha = Sha "0123456789abcdef0123456789abcdef01234567"

-- | An instruction of any kind, its words not blank, or a rule about a question.
genInstruction :: Gen Instruction
genInstruction =
    Gen.choice
        [ Instruction <$> Gen.enumBounded <*> genVerbatim <*> pure Nothing
        , Instruction RuleInstruction
            <$> genVerbatim
            <*> (Just <$> (About <$> genQId <*> genReply))
        ]

-- | An answer given in the run's own session.
answeredHere :: QId -> Reply -> Above -> Event
answeredHere qid reply by = OfQuestion (Answered qid reply by InAgentSession)

-- | The user's answer to a question asked of them.
userAnswered :: QId -> Reply -> Event
userAnswered qid reply = answeredHere qid reply TheUser

-- | The user's answer that chief relayed, with their own words.
userSaid :: QId -> Reply -> Text -> Event
userSaid qid reply = OfQuestion . Answered qid reply TheUser . UserSaid . verbatim

-- | The user's instruction of this kind, which replaces no earlier one.
told :: InstructionKind -> Text -> Event
told kind text = OfNote (Instructed (Instruction kind (verbatim text) Nothing) Nothing)

goalTold, ruleTold :: Text -> Event
goalTold = told GoalInstruction
ruleTold = told RuleInstruction

-- | The draft PR a build step inside these scopes opened.
drafted :: ScopePath -> DraftPr -> Event
drafted scope = tookIn scope . DraftDone

-- | The ticket a step wrote.
ticketWritten :: Url -> Event
ticketWritten = stepTook . TicketWritten

-- | Chief on its own, on this quote of the user's, found there.
provenBy :: Text -> ProofSource -> Decider
provenBy quote foundIn = ByProof (Proof (runId "f1") foundIn (Quote (titled quote)) (Just 17))

-- | The user's words about a question, as this reply to it.
ruleAbout :: QId -> Reply -> Text -> Instruction
ruleAbout qid reply said =
    Instruction RuleInstruction (verbatim said) (Just (About qid reply))

-- | The question "Which?" of this kind, asked by this asker.
asksWhich :: QId -> Kind -> Asker -> Event
asksWhich = asksText "Which?"

-- | A question of this text, asked at @implement@.
asksText :: Text -> QId -> Kind -> Asker -> Event
asksText = asksAt (StateName "implement")

-- | A question of this text, asked at this step.
asksAt :: StateName -> Text -> QId -> Kind -> Asker -> Event
asksAt step text qid kind from =
    OfQuestion (Asked (Asking (Question qid kind (oneLine text)) step from) mempty)

-- | Who decided an answer: every case, a proof the likeliest, as it has every source to cover.
genDecider :: Gen Decider
genDecider =
    Gen.frequency
        [ (3, pure InAgentSession)
        , (3, UserSaid <$> genVerbatim)
        ,
            ( 4
            , ByProof
                <$> ( Proof
                        <$> genRunId
                        <*> genProofSource
                        <*> Review.genQuote
                        <*> Gen.maybe genSeq
                    )
            )
        ]

genProofSource :: Gen ProofSource
genProofSource =
    Gen.choice
        [ InstructedLine <$> genSeq
        , PermittedPlan <$> genSeq <*> genPlanFile
        , RepoFile <$> genRepo <*> genSha <*> Review.genPath <*> Review.genLine
        ]

-- | A stopgap set or unset, anywhere, with its reason.
genStopgapEvent :: Gen Event
genStopgapEvent =
    Gen.choice
        [ OfNote
            <$> ( StopgapSet
                    <$> genStopgapAt
                    <*> genIJson
                    <*> genNonBlank
                )
        , OfNote <$> (StopgapUnset <$> genStopgapAt <*> genNonBlank)
        ]

-- | A user's correction of a test's plan, which is one line and not blank.
corrected :: Text -> Correction
corrected = fromMaybe (error "a test's correction is one line") . parseCorrection

-- | An outcome taking this edge, if the edge is one of the engineer flow's.
genOutcomeNamed :: EventName -> Maybe (Gen AnyOutcome)
genOutcomeNamed name = case filter ((== name) . outcomeEvent) templates of
    [] -> Nothing
    named -> Just (Gen.element named >>= like)

-- | The edge every outcome takes.
outcomeNames :: Set EventName
outcomeNames = Set.fromList (map outcomeEvent templates)

-- | One of each outcome; 'like' fills in its data.
templates :: [AnyOutcome]
templates =
    [ outcome (LevelSet Balanced)
    , outcome ResearchSpawned
    , outcome ResearchHandedBack
    , outcome InterviewAsked
    , outcome DeriskResearchSpawned
    , outcome DeriskResearchHandedBack
    , outcome DeriskInterviewAsked
    , outcome DiscussAsked
    , outcome NotesDone
    , outcome DetectDone
    , outcome (PlanDone "")
    , outcome SimplifyPlanDone
    , outcome GeneralizePlanDone
    , outcome StandardsPlanDone
    , outcome AlignPlanDone
    , outcome PresentDone
    , outcome ConfirmConfirmed
    , outcome ConfirmAdjusted
    , outcome ConfirmQuestions
    , outcome AdoptDone
    , outcome (AdjustDone (corrected "x"))
    , outcome (DraftDone (DraftPr (Url "") (Branch "") (Branch "")))
    , outcome SliceDone
    , outcome ImplementSliceDone
    , outcome (ImplementDone (Commit (Sha "") Set.empty))
    , outcome (RefactorDone (Sha ""))
    , outcome (ReviewClean (Sha ""))
    , outcome (ReviewRows (Sha ""))
    , outcome JudgedDone
    , outcome (PickFinal (Picks Set.empty Map.empty))
    , outcome (PickLoop (Picks Set.empty Map.empty))
    , outcome FixSliceDone
    , outcome (FixDone (Commit (Sha "") Set.empty))
    , outcome (ReReviewClean (Sha ""))
    , outcome (ReReviewRows (Sha ""))
    , outcome (ReviewPlanDone (Tiered Code noFacts) [])
    , outcome ReviewGroupDone
    , outcome (TriageDone Map.empty)
    , outcome TriageRegroup
    , outcome (HandBackDone Nothing)
    , outcome (DescribeDone (Sha ""))
    , outcome (VisualDone (Sha ""))
    , outcome (SimplifyPrDone (Sha ""))
    , outcome (AwaitCiGreen (Sha ""))
    , outcome AwaitCiDeferred
    , outcome (AwaitCiRed (Sha "") (Check "" :| []))
    , outcome (FixPrDone (Sha ""))
    , outcome (ReadyDone (Url ""))
    , outcome (ReadySkipped (Url ""))
    , outcome GapsDone
    , outcome (TicketWritten (Url ""))
    , outcome ExplainDone
    , outcome (DocWritten "")
    , outcome (BriefWritten "")
    , outcome ReviewCodeSpawned
    , outcome ReviewCodeHandedBack
    ]
        <> concat
            [ [ outcome (BreakdownDone fan (listedOf (blankTask :| [])))
              , outcome (BreakdownDone fan TasksAdded)
              , outcome (MergeDone fan (Url ""))
              , outcome (MergeNextRound fan)
              ]
            | fan <- fanOuts
            ]
        <> drawnOutcomes
  where
    blankTask =
        Task
            { id = TaskId "t1"
            , title = titled "t1"
            , deps = []
            , base = OnDefault
            , branch = Branch ""
            , fuel = Balanced
            , qa = False
            , heavy = False
            , security = Set.empty
            , shape = OwnPr
            , plan = ChildConfirms
            , repo = Nothing
            , worktree = Nothing
            , flow = EngineerFlow
            }

-- | The same outcome, with generated data: of the same step, by the same leg.
like :: AnyOutcome -> Gen AnyOutcome
like (AnyOutcome layer (SomeOutcome s leg o)) = AnyOutcome layer . SomeOutcome s leg <$> likeIn layer o

likeIn :: Layer k -> Outcome (s :: k) l -> Gen (Outcome s l)
likeIn = \case
    GatherLayer -> \case
        ResearchSpawned -> pure ResearchSpawned
        ResearchHandedBack -> pure ResearchHandedBack
        InterviewAsked -> pure InterviewAsked
        DeriskResearchSpawned -> pure DeriskResearchSpawned
        DeriskResearchHandedBack -> pure DeriskResearchHandedBack
        DeriskInterviewAsked -> pure DeriskInterviewAsked
        DiscussAsked -> pure DiscussAsked
        NotesDone -> pure NotesDone
        DetectDone -> pure DetectDone
    PlanLayer -> \case
        PlanDone _ -> PlanDone <$> Gen.string (Range.linear 1 30) Gen.unicode
        SimplifyPlanDone -> pure SimplifyPlanDone
        GeneralizePlanDone -> pure GeneralizePlanDone
        StandardsPlanDone -> pure StandardsPlanDone
        AlignPlanDone -> pure AlignPlanDone
        PresentDone -> pure PresentDone
        ConfirmConfirmed -> pure ConfirmConfirmed
        ConfirmAdjusted -> pure ConfirmAdjusted
        ConfirmQuestions -> pure ConfirmQuestions
        AdoptDone -> pure AdoptDone
        AdjustDone _ -> AdjustDone . corrected . nonBlankText <$> genNonBlank
    BuildLayer -> \case
        DraftDone _ ->
            DraftDone
                <$> (DraftPr . Url <$> genText <*> (Branch <$> genText) <*> (Branch <$> genText))
        SliceDone -> pure SliceDone
        ImplementSliceDone -> pure ImplementSliceDone
        ImplementDone _ -> ImplementDone <$> genCommit
        RefactorDone _ -> RefactorDone <$> genSha
    ReviewLayer -> \case
        ReviewClean _ -> ReviewClean <$> genSha
        ReviewRows _ -> ReviewRows <$> genSha
        JudgedDone -> pure JudgedDone
        PickFinal _ -> PickFinal <$> genPicks
        PickLoop _ -> PickLoop <$> genPicks
        FixSliceDone -> pure FixSliceDone
        FixDone _ -> FixDone <$> genCommit
        ReReviewClean _ -> ReReviewClean <$> genSha
        ReReviewRows _ -> ReReviewRows <$> genSha
    ReviewRunLayer -> \case
        GatherSourcesDone -> pure GatherSourcesDone
        ReviewPlanDone _ _ ->
            ReviewPlanDone
                <$> (Tiered <$> genTier <*> genFacts)
                <*> Gen.list (Range.linear 0 3) (Gen.nonEmpty (Range.linear 1 3) genRequirementId)
        OwnersDone -> pure OwnersDone
        ReviewGroupDone -> pure ReviewGroupDone
        TriageDone _ -> TriageDone <$> genVerdicts
        TriageRegroup -> pure TriageRegroup
        VerifyPlanDone -> pure VerifyPlanDone
        VerifyDone -> pure VerifyDone
        VerifiedDone -> pure VerifiedDone
        HandBackDone _ -> HandBackDone <$> Gen.maybe genNonBlank
    ShipLayer -> \case
        DescribeDone _ -> DescribeDone <$> genSha
        VisualDone _ -> VisualDone <$> genSha
        SimplifyPrDone _ -> SimplifyPrDone <$> genSha
        AwaitCiGreen _ -> AwaitCiGreen <$> genSha
        AwaitCiDeferred -> pure AwaitCiDeferred
        AwaitCiRed _ _ ->
            AwaitCiRed
                <$> genSha
                <*> Gen.nonEmpty
                    (Range.linear 1 3)
                    (Check <$> Gen.element ["lint", "test", "build"])
        FixPrDone _ -> FixPrDone <$> genSha
        ReadyDone _ -> ReadyDone . Url <$> genText
        ReadySkipped _ -> ReadySkipped . Url <$> genText
        GapsDone -> pure GapsDone
    TicketLayer -> \case
        TicketWritten _ -> TicketWritten . Url <$> genText
        ExplainDone -> pure ExplainDone
        DocWritten _ -> DocWritten <$> Gen.string (Range.linear 1 30) Gen.unicode
        BriefWritten _ -> BriefWritten <$> Gen.string (Range.linear 1 30) Gen.unicode
        ReviewCodeSpawned -> pure ReviewCodeSpawned
        ReviewCodeHandedBack -> pure ReviewCodeHandedBack
    FanLayer -> \case
        BreakdownDone fan _ -> BreakdownDone fan <$> Gen.choice [pure TasksAdded, TasksListed <$> genTasks]
        MergeDone fan _ -> MergeDone fan . Url <$> genText
        MergeNextRound fan -> pure (MergeNextRound fan)
    PickLayer -> \case
        o@(Pick.Picked _) -> pure o
    FuelLayer -> \case
        LevelSet _ -> LevelSet <$> Gen.enumBounded
        o@(Skipping _) -> pure o
        o@(Running _) -> pure o
