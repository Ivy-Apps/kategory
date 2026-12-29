{-# LANGUAGE TypeData #-}

{- | The actions of a task's gather, as the agent picks them
('Engine.Graph.Combinator.choiceLoop'): research a fact gap by a researcher, or
interview the user; or, at a design discussion, ask the user design
questions. Derisk repeats the gather's two actions as a pre-mortem, with
steps of its own so its prose and meters are its own. The researchers'
notes merge into the context once every one handed back. An upgrader run
first detects how far a repository is from the standard: the lead runs the
detector and keeps its report in the notes.
-}
module Facts.Planning.Data.Stored.Step.Gather (
    GatherStep (..),
    Sing (..),
    Outcome (..),
) where

import Engine.Graph.Effect (OpOf (Discusses))
import Engine.Graph.Meter (Meter (..), Spend (..))
import Engine.Graph.Step
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Graph.Ty (TyOf (..))

type data GatherStep
    = Research
    | Interview
    | DeriskResearch
    | DeriskInterview
    | Discuss
    | Notes
    | Detect

instance StepSet GatherStep where
    type Raises Research = '[]
    type Raises Interview = '[]
    type Raises DeriskResearch = '[]
    type Raises DeriskInterview = '[]
    type Raises Discuss = '[ 'Discusses]
    type Raises Notes = '[]
    type Raises Detect = '[]

    type Sig Research = '( 'Ctx, 'Nothing, 'Ctx)
    type Sig Interview = '( 'Ctx, 'Nothing, 'Ctx)
    type Sig DeriskResearch = '( 'Ctx, 'Nothing, 'Ctx)
    type Sig DeriskInterview = '( 'Ctx, 'Nothing, 'Ctx)
    type Sig Discuss = '( 'Ctx, 'Nothing, 'Ctx)
    type Sig Notes = '( 'List 'Ctx, 'Nothing, 'Ctx)
    type Sig Detect = '( 'Ctx, 'Nothing, 'Ctx)

    data Sing s where
        Research :: Sing Research
        Interview :: Sing Interview
        DeriskResearch :: Sing DeriskResearch
        DeriskInterview :: Sing DeriskInterview
        Discuss :: Sing Discuss
        Notes :: Sing Notes
        Detect :: Sing Detect

    data Outcome s l where
        -- \| A researcher is spawned.
        ResearchSpawned :: Outcome Research 'Opened
        -- \| A researcher handed back.
        ResearchHandedBack :: Outcome Research 'Closed
        -- \| The questions of this round are asked: back to the pick.
        InterviewAsked :: Outcome Interview 'Continued
        -- \| A skeptic or a researcher is spawned at derisk.
        DeriskResearchSpawned :: Outcome DeriskResearch 'Opened
        -- \| A derisk skeptic or researcher handed back.
        DeriskResearchHandedBack :: Outcome DeriskResearch 'Closed
        DeriskInterviewAsked :: Outcome DeriskInterview 'Continued
        DiscussAsked :: Outcome Discuss 'Continued
        -- \| The researchers' hand-backs are merged into the notes.
        NotesDone :: Outcome Notes 'Continued
        -- \| The detector's report is in the notes.
        DetectDone :: Outcome Detect 'Continued

    layerSteps =
        [ SomeStep Research
        , SomeStep Interview
        , SomeStep DeriskResearch
        , SomeStep DeriskInterview
        , SomeStep Discuss
        , SomeStep Notes
        , SomeStep Detect
        ]
      where
        _listsEvery :: Sing (s :: GatherStep) -> ()
        _listsEvery = \case
            Research -> ()
            Interview -> ()
            DeriskResearch -> ()
            DeriskInterview -> ()
            Discuss -> ()
            Notes -> ()
            Detect -> ()

    stepName =
        StateName . \case
            Research -> "research"
            Interview -> "interview"
            DeriskResearch -> "derisk_research"
            DeriskInterview -> "derisk_interview"
            Discuss -> "discuss"
            Notes -> "notes"
            Detect -> "detect"

    outcomes = \case
        Research -> OpensChildren
        Interview -> Continues (OutcomeName "asked")
        DeriskResearch -> OpensChildren
        DeriskInterview -> Continues (OutcomeName "asked")
        Discuss -> Continues (OutcomeName "asked")
        Notes -> Continues (OutcomeName "done")
        Detect -> Continues (OutcomeName "done")

    pack = \case
        o@ResearchSpawned -> packed Research o
        o@ResearchHandedBack -> packed Research o
        o@InterviewAsked -> packed Interview o
        o@DeriskResearchSpawned -> packed DeriskResearch o
        o@DeriskResearchHandedBack -> packed DeriskResearch o
        o@DeriskInterviewAsked -> packed DeriskInterview o
        o@DiscussAsked -> packed Discuss o
        o@NotesDone -> packed Notes o
        o@DetectDone -> packed Detect o

    encodeOutcome = \case
        ResearchSpawned -> mempty
        ResearchHandedBack -> mempty
        InterviewAsked -> mempty
        DeriskResearchSpawned -> mempty
        DeriskResearchHandedBack -> mempty
        DeriskInterviewAsked -> mempty
        DiscussAsked -> mempty
        NotesDone -> mempty
        DetectDone -> mempty

    decoders =
        [ Decoder Research (const (pure ResearchSpawned))
        , Decoder Research (const (pure ResearchHandedBack))
        , Decoder Interview (const (pure InterviewAsked))
        , Decoder DeriskResearch (const (pure DeriskResearchSpawned))
        , Decoder DeriskResearch (const (pure DeriskResearchHandedBack))
        , Decoder DeriskInterview (const (pure DeriskInterviewAsked))
        , Decoder Discuss (const (pure DiscussAsked))
        , Decoder Notes (const (pure NotesDone))
        , Decoder Detect (const (pure DetectDone))
        ]

deriving stock instance Show (Sing (s :: GatherStep))
deriving stock instance Show (Outcome (s :: GatherStep) l)
deriving stock instance Eq (Outcome (s :: GatherStep) l)

{- | Each researcher spawned, by the 'Engine.Graph.Flow.Fork' of this
step; each must return before the gather's 'Engine.Graph.Flow.Await'
goes on. A spawn names none: the run's ledger holds each from its bind,
by its agent id, and its hand-back closes nothing.
-}
instance Meter Research where
    type Owes Research = 'True
    meterName Research = "Researchers"
    spends Research = \case
        Ends _ ResearchSpawned -> 1
        Ends _ ResearchHandedBack -> 0
        Asks -> 0

-- | Each question asked at the gather.
instance Meter Interview where
    meterName Interview = "Interview questions"
    spends Interview = \case
        Ends _ InterviewAsked -> 0
        Asks -> 1

-- | Each skeptic or researcher spawned at derisk, owed back like 'Research'.
instance Meter DeriskResearch where
    type Owes DeriskResearch = 'True
    meterName DeriskResearch = "Derisk researchers"
    spends DeriskResearch = \case
        Ends _ DeriskResearchSpawned -> 1
        Ends _ DeriskResearchHandedBack -> 0
        Asks -> 0

-- | Each question asked at derisk.
instance Meter DeriskInterview where
    meterName DeriskInterview = "Derisk questions"
    spends DeriskInterview = \case
        Ends _ DeriskInterviewAsked -> 0
        Asks -> 1

-- | Each design question asked at a discussion.
instance Meter Discuss where
    meterName Discuss = "Discussion questions"
    spends Discuss = \case
        Ends _ DiscussAsked -> 0
        Asks -> 1
