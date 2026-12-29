{-# LANGUAGE TypeData #-}

{- | The steps of a review run ("Flows.Blocks.Logic.Block"'s 'Flows.Blocks.Logic.Block.reviewRun'):
the shell gathers the sources, the review-lead plans the review (the diff's
tier and the requirement groups), a reviewer reviews each group, the lead
triages their findings and hands back once. A pr-review run checks each
kept finding with a verifier before the hand-back.
-}
module Facts.Review.Data.Stored.Step.ReviewRun (
    ReviewRunStep (..),
    Sing (..),
    Outcome (..),
    riskLoop,
    reviewer,
    verifier,
    skeptic,
) where

import Data.Aeson (Object, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser)
import Data.Bool (bool)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Engine.Graph.Flow (Name)
import Engine.Graph.Meter (Meter (..), Spend (..))
import Engine.Graph.Step
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Graph.Ty (TyOf (..))
import Facts.Review.Data.Stored.Tier (
    DiffFacts (..),
    Sweep (..),
    Tiered (..),
    sweepOf,
    tierNamed,
    tierText,
 )
import Shared.Stored.Codec (
    requirementGroupData,
    requirementGroupOf,
    verdictsData,
    verdictsOf,
 )
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.StepArtifact (
    Judgement,
    NonBlank,
    VerdictKey,
    nonBlankText,
    parseNonBlank,
 )

type data ReviewRunStep
    = GatherSources
    | ReviewPlanS
    | Owners
    | ReviewGroup
    | TriageS
    | VerifyPlan
    | Verify
    | Verified
    | HandBack

instance StepSet ReviewRunStep where
    type Raises s = '[]

    type Sig GatherSources = '( 'Ctx, 'Nothing, 'Ctx)
    type Sig ReviewPlanS = '( 'Ctx, 'Nothing, 'List 'Diff)
    type Sig Owners = '( 'Ctx, 'Nothing, 'List 'Diff)
    type Sig ReviewGroup = '( 'Diff, 'Nothing, 'Findings)
    type Sig TriageS = '( 'List 'Findings, 'Just 'Findings, 'Ctx)
    type Sig VerifyPlan = '( 'Findings, 'Nothing, 'List 'Findings)
    type Sig Verify = '( 'Findings, 'Nothing, 'Findings)
    type Sig Verified = '( 'List 'Findings, 'Nothing, 'Findings)
    type Sig HandBack = '( 'Findings, 'Nothing, 'Findings)

    data Sing s where
        GatherSources :: Sing GatherSources
        ReviewPlanS :: Sing ReviewPlanS
        Owners :: Sing Owners
        ReviewGroup :: Sing ReviewGroup
        TriageS :: Sing TriageS
        VerifyPlan :: Sing VerifyPlan
        Verify :: Sing Verify
        Verified :: Sing Verified
        HandBack :: Sing HandBack

    data Outcome s l where
        {- \| Every source the shell reads is logged, in the same write
        ("Facts.Review.View.Github"): @state next@ takes it, no lead records it.
        -}
        GatherSourcesDone :: Outcome GatherSources 'Continued
        {- \| The diff's tier and the facts the seed rule reads
        ("Facts.Review.Logic.Seed"), and the requirement groups the lead drew, each
        one reviewer's: they partition the live requirements
        ("Facts.Requirements.Data.Stored.Requirement"). The kernel plants the reviewers in its write.
        -}
        ReviewPlanDone ::
            Tiered -> [NonEmpty RequirementId] -> Outcome ReviewPlanS 'Continued
        -- \| Each skeptic's cause has an owner reviewer among the planted slots.
        OwnersDone :: Outcome Owners 'Continued
        -- \| A reviewer handed back its findings: the forked child's own done, which no parent records.
        ReviewGroupDone :: Outcome ReviewGroup 'Continued
        {- \| Every finding decided, by the @triaged@ events logged in the same
        write, and a verdict per live requirement. The judgement's rows are
        the log's kept findings ('Run.Fold.picksFrom').
        -}
        TriageDone :: Map VerdictKey Judgement -> Outcome TriageS 'Exited
        -- \| Back to the plan: the groups no longer partition the live requirements.
        TriageRegroup :: Outcome TriageS 'Continued
        {- \| The kept findings, in their verifier groups: the kernel plants
        the groups before the @triage.done@ that leads here, and records this
        in the same write. No lead records it.
        -}
        VerifyPlanDone :: Outcome VerifyPlan 'Continued
        -- \| A verifier handed back its group's verdicts: the forked child's own done, which no parent records.
        VerifyDone :: Outcome Verify 'Continued
        -- \| Every verifier group settled: the join goes on at once, nobody records it.
        VerifiedDone :: Outcome Verified 'Continued
        -- \| The hand-back, with the lead's assessment the posted review shows, when given.
        HandBackDone :: Maybe NonBlank -> Outcome HandBack 'Continued

    layerSteps =
        [ SomeStep GatherSources
        , SomeStep ReviewPlanS
        , SomeStep Owners
        , SomeStep ReviewGroup
        , SomeStep TriageS
        , SomeStep VerifyPlan
        , SomeStep Verify
        , SomeStep Verified
        , SomeStep HandBack
        ]
      where
        _listsEvery :: Sing (s :: ReviewRunStep) -> ()
        _listsEvery = \case
            GatherSources -> ()
            ReviewPlanS -> ()
            Owners -> ()
            ReviewGroup -> ()
            TriageS -> ()
            VerifyPlan -> ()
            Verify -> ()
            Verified -> ()
            HandBack -> ()

    stepName =
        StateName . \case
            GatherSources -> "gather"
            -- Not @plan@, the engineer's step, nor @review@, the engineer's historical one.
            ReviewPlanS -> "review_plan"
            Owners -> "owners"
            ReviewGroup -> "review_group"
            TriageS -> "triage"
            VerifyPlan -> "verify_plan"
            Verify -> "verify"
            Verified -> "verified"
            HandBack -> "handback"

    outcomes = \case
        GatherSources -> Continues (OutcomeName "done")
        ReviewPlanS -> Continues (OutcomeName "done")
        Owners -> Continues (OutcomeName "done")
        ReviewGroup -> ChildDone (OutcomeName "done")
        TriageS -> ExitsOr (OutcomeName "done") (OutcomeName "regroup")
        VerifyPlan -> Continues (OutcomeName "done")
        Verify -> ChildDone (OutcomeName "done")
        Verified -> PureJoin (OutcomeName "done")
        HandBack -> Continues (OutcomeName "done")

    pack = \case
        o@GatherSourcesDone -> packed GatherSources o
        o@(ReviewPlanDone _ _) -> packed ReviewPlanS o
        o@OwnersDone -> packed Owners o
        o@ReviewGroupDone -> packed ReviewGroup o
        o@(TriageDone _) -> packed TriageS o
        o@TriageRegroup -> packed TriageS o
        o@VerifyPlanDone -> packed VerifyPlan o
        o@VerifyDone -> packed Verify o
        o@VerifiedDone -> packed Verified o
        o@(HandBackDone _) -> packed HandBack o

    encodeOutcome = \case
        GatherSourcesDone -> mempty
        ReviewPlanDone (Tiered tier facts) groups ->
            "tier" .= tierText tier
                <> "changes_model" .= facts.changesModel
                <> "changes_tests" .= facts.changesTests
                <> "sweep_hit" .= (sweepOf tier == SweepHit)
                <> "groups" .= map requirementGroupData groups
        OwnersDone -> mempty
        ReviewGroupDone -> mempty
        TriageDone verdicts -> verdictsData verdicts
        TriageRegroup -> mempty
        VerifyPlanDone -> mempty
        VerifyDone -> mempty
        VerifiedDone -> mempty
        HandBackDone assessment -> foldMap (("assessment" .=) . nonBlankText) assessment

    decoders =
        [ Decoder GatherSources (const (pure GatherSourcesDone))
        , Decoder ReviewPlanS reviewPlanOf
        , Decoder Owners (const (pure OwnersDone))
        , Decoder ReviewGroup (const (pure ReviewGroupDone))
        , Decoder TriageS (fmap TriageDone . verdictsOf)
        , Decoder TriageS (const (pure TriageRegroup))
        , Decoder VerifyPlan (const (pure VerifyPlanDone))
        , Decoder Verify (const (pure VerifyDone))
        , Decoder Verified (const (pure VerifiedDone))
        , Decoder HandBack handBackOf
        ]

reviewPlanOf :: Object -> Parser (Outcome ReviewPlanS 'Continued)
reviewPlanOf o =
    ReviewPlanDone
        <$> tierOf o
        <*> (o .: "groups" >>= traverse requirementGroupOf)

{- | A tier drops the @sweep_hit@ it cannot carry ('tierNamed'), as the
retired @tier.done@ did.
-}
tierOf :: Object -> Parser Tiered
tierOf o =
    Tiered
        <$> ( tierNamed . bool SweepClean SweepHit
                <$> o .: "sweep_hit"
                <*> o .: "tier"
                >>= maybe (fail "no such tier") pure
            )
        <*> ( DiffFacts
                <$> o .: "changes_model"
                <*> o .: "changes_tests"
            )

handBackOf :: Object -> Parser (Outcome HandBack 'Continued)
handBackOf o =
    HandBackDone
        <$> ( o .:? "assessment"
                >>= traverse
                    (maybe (fail "an assessment is one line, not blank") pure . parseNonBlank)
            )

{- | The pre-mortem loop of a review's gather, its one research loop: the
skeptic's and its researchers' hand-backs become its @risk@, and its notes
end the gather.
-}
riskLoop :: Name
riskLoop = "risk"

-- | The role of each of 'Facts.Workgraph.Data.Stored.Step.Fan.reviewAgents': the worker of a reviewer.
reviewer :: AgentRole
reviewer = AgentRole "reviewer"

-- | The worker of a pr-review run's verifier group: it checks the group's kept findings.
verifier :: AgentRole
verifier = AgentRole "verifier"

{- | The researcher a pre-mortem spawns first ("Flows.Blocks.Logic.Block"'s
'Flows.Blocks.Logic.Block.risk'): of the researchers' family (@flows/steps.nix@).
-}
skeptic :: AgentRole
skeptic = AgentRole "skeptic"

-- | A regroup: each @triage.regroup@ spends one.
instance Meter TriageS where
    meterName TriageS = "Regroups"
    spends TriageS = \case
        Ends _ TriageRegroup -> 1
        Ends _ (TriageDone _) -> 0
        Asks -> 0

deriving stock instance Show (Sing (s :: ReviewRunStep))
deriving stock instance Show (Outcome (s :: ReviewRunStep) l)
deriving stock instance Eq (Outcome (s :: ReviewRunStep) l)
