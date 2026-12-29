{- | What the outcome of a gather, plan or ticket step changes in the run's
plan. The run's fold calls each where its change stands in the fold's own order.
-}
module Facts.Planning.Logic.Evolve (
    correctedBy,
    ticketOf,
    spawnOf,
    notesDone,
) where

import Engine.Graph.Step (Outcome)
import Facts.Planning.Data.Stored.Step.Gather (GatherStep, Outcome (..))
import Facts.Planning.Data.Stored.Step.Plan (Correction, Outcome (..), PlanStep)
import Facts.Planning.Data.Stored.Step.Ticket (Outcome (..), TicketStep)
import Shared.Stored.StepArtifact (Url)

-- | The correction an @adjust@ records.
correctedBy :: Outcome (s :: PlanStep) l -> Maybe Correction
correctedBy = \case
    AdjustDone c -> Just c
    PlanDone _ -> Nothing
    SimplifyPlanDone -> Nothing
    GeneralizePlanDone -> Nothing
    StandardsPlanDone -> Nothing
    AlignPlanDone -> Nothing
    PresentDone -> Nothing
    ConfirmConfirmed -> Nothing
    ConfirmAdjusted -> Nothing
    ConfirmQuestions -> Nothing
    AdoptDone -> Nothing

-- | The ticket written or edited.
ticketOf :: Outcome (s :: TicketStep) l -> Maybe Url
ticketOf = \case
    TicketWritten url -> Just url
    ExplainDone -> Nothing
    DocWritten _ -> Nothing
    BriefWritten _ -> Nothing
    ReviewCodeSpawned -> Nothing
    ReviewCodeHandedBack -> Nothing

-- | The spawn of a research loop's researcher.
spawnOf :: Outcome (s :: GatherStep) l -> Maybe ()
spawnOf = \case
    ResearchSpawned -> Just ()
    ResearchHandedBack -> Nothing
    InterviewAsked -> Nothing
    DeriskResearchSpawned -> Just ()
    DeriskResearchHandedBack -> Nothing
    DeriskInterviewAsked -> Nothing
    DiscussAsked -> Nothing
    NotesDone -> Nothing
    DetectDone -> Nothing

-- | The merge of a research loop's notes.
notesDone :: Outcome (s :: GatherStep) l -> Maybe ()
notesDone = \case
    NotesDone -> Just ()
    ResearchSpawned -> Nothing
    ResearchHandedBack -> Nothing
    InterviewAsked -> Nothing
    DeriskResearchSpawned -> Nothing
    DeriskResearchHandedBack -> Nothing
    DeriskInterviewAsked -> Nothing
    DiscussAsked -> Nothing
    DetectDone -> Nothing
