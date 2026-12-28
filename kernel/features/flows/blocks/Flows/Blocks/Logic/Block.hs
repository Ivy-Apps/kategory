{- | #351's flow library: the small typed flows the named flows compose. Each
is a flow the skills share today, and carries its own budgets as 'PerFuel'
values, so a flow names these flows rather than their steps.
-}
module Flows.Blocks.Logic.Block (
    agree,
    AgreeS,
    gather,
    gatherName,
    GatherS,
    derisk,
    deriskName,
    DeriskS,
    risk,
    RiskS,
    reviewRun,
    ReviewRunS,
    reviewCore,
    ReviewCoreS,
    prReview,
    PrReviewS,
    researchLoop,
    ResearchLoopS,
    discuss,
    DiscussS,
    propose,
    ProposeS,
    build,
    BuildS,
    sliced,
    SlicedS,
    fixReReview,
    review,
    ReviewS,
    describe,
    DescribeS,
    ship,
    ShipS,
    delegates,
) where

import Data.Typeable (Typeable)
import Engine.Graph.Combinator (
    ChoiceLoopS,
    ParallelS,
    SkippableS,
    choiceLoop,
    parallel,
    skippable,
    skippableBlock,
    upTo,
    upToByFuel,
 )
import Engine.Graph.Effect (Eff (PickE), Handler (PickHandler))
import Engine.Graph.Flow (
    Branch (..),
    Branches (..),
    CapTarget (..),
    Flow (..),
    Group (..),
    Join,
    Joins,
    Name (..),
    Runner (..),
    Shape (..),
 )
import Engine.Graph.Meter (AtCap (..), Limit (..), Meter)
import Engine.Graph.Step (Sig, StepSet)
import Engine.Graph.Stored.Step.Fuel (FuelStep (Fuel), Sing (Fuel))
import Engine.Graph.Stored.Step.Pick (Over, PickLabels)
import Engine.Graph.Ty (KnownTy, NotSum, Summands, Ty, TyOf (..))
import Facts.Delivery.Data.Stored.Step.Ship (ShipStep (..), Sing (..))
import Facts.Planning.Data.Stored.Step.Gather (GatherStep (..), Sing (..))
import Facts.Planning.Data.Stored.Step.Plan (
    PlanStep (..),
    Sing (..),
    refineName,
 )
import Facts.Review.Data.Stored.Step.Review (ReviewStep (..), Sing (..))
import Facts.Review.Data.Stored.Step.ReviewRun (
    ReviewRunStep (..),
    Sing (..),
    riskLoop,
 )
import Facts.Review.Logic.Roles qualified as Roles
import Facts.Workgraph.Data.Stored.Step.Build (BuildStep (..), Sing (..))
import Facts.Workgraph.Data.Stored.Step.Fan qualified as Fan
import GHC.TypeLits (Symbol)
import Numeric.Natural (Natural)
import Shared.Stored.FlowName (FlowName (EngineerFlow, ReviewFlow))
import Shared.Stored.Fuel (PerFuel (..), SkipWhen (..), lowSkips)

{- | Gather, derisk and propose until a plan is confirmed: both flows open
with it. An adjusted plan goes back round, so derisk reruns on it.
'settle' caps the adjusted plans by Fuel, then a stop: a plan that never
settles needs the user.
-}
agree :: Flow AgreeS 'Ctx 'Nothing 'Plan
agree = Loop "plan" (gather :> derisk :> propose)

type AgreeS = LoopS (GatherS :>> DeriskS :>> ProposeS)

{- | The agent's choice, until it has enough: spawn a researcher on a fact
gap, or interview the user. More researchers may follow any answer;
@enough@ waits for every researcher to hand back, then merges
their notes. Its meters are the researchers and the questions; at either cap
the user is asked whether to go on, and @extend@ grants both again.
-}
gather :: Flow GatherS 'Ctx 'Nothing 'Ctx
gather =
    researchLoop
        gatherName
        Research
        gatherResearchers
        Extend
        (#interview :-> Capped questionLimit Extend (Step Interview) :& End)
  where
    -- The questions the user is asked in an interview, by Fuel.
    questionLimit = upToByFuel 15 60 200

-- | The researchers a gathering spawns, by Fuel: one at Low, one per open fact group at Max.
gatherResearchers :: PerFuel Limit
gatherResearchers = PerFuel (UpTo 1) (UpTo 10) PerGroup

-- | The gathering's loop and pick state.
gatherName :: Name
gatherName = "gather"

type GatherS =
    ResearchLoopS Research '[ '("interview", 'Ctx)] '[CappedS (DoS Interview)]

{- | The gathering's 'risk' pre-mortem, plus an interview that asks what the
gathering's interview skipped. Low skips it ('lowSkips'), in every flow that
derisks, so Low runs no skeptic. The interview's cap is half the plan
questions ('halved'), so it cannot drift from its source.
-}
derisk :: Flow DeriskS 'Ctx 'Nothing 'Ctx
derisk =
    skippableBlock deriskName lowSkips $
        risk
            deriskName
            Extend
            ( #interview
                :-> Capped (halved 5 planQuestions) Extend (Step DeriskInterview)
                :& End
            )

-- | Derisk's loop and pick state.
deriskName :: Name
deriskName = "derisk"

type DeriskS =
    SkippableS
        'Ctx
        (RiskS '[ '("interview", 'Ctx)] '[CappedS (DoS DeriskInterview)])

{- | The pre-mortem named @name@: assume the work failed and ask why. Its
first spawn is a skeptic, then researchers for the facts it opens, then the
other actions. Its researcher cap is half the gathering's ('halved'), so it
cannot drift from its source; at that cap it acts as @atCap@ says.
-}
risk ::
    ( Summands ('("enough", 'Ctx) ': '("research", 'Ctx) ': ss)
    , Over 'Ctx ss
    , PickLabels
        ('("enough", 'Ctx) ': '("research", 'Ctx) ': ss)
        ('("enough", 'Ctx) ': '("research", 'Ctx) ': ss)
    , Typeable ss
    ) =>
    Name ->
    AtCap ->
    Branches bs ss 'Nothing 'Ctx ->
    Flow (RiskS ss bs) 'Ctx 'Nothing 'Ctx
risk name = researchLoop name DeriskResearch (halved 1 gatherResearchers)

type RiskS :: [(Symbol, Ty)] -> [Shape] -> Shape
type RiskS ss bs = ResearchLoopS DeriskResearch ss bs

{- | The review flow, led by the review-lead: on a PR or a diff from a base,
at the Fuel given it, @gather@, which @state next@ takes itself, logs every
source the shell reads, and a pre-mortem asks how the change could fail:
its notes log its researchers' hand-backs as the risk ("Run.Fold"'s
'Run.Fold.gatheredBy') and end the gather, every kind of source
logged. Its cap is half the engineer's gathering, and at the cap the run
stops: a review asks no user to extend, as a headless one has none to ask.
Then the 'reviewCore'. It stands alone or runs as a child ('review'), each
the same graph: a child of an engineer run inherits its parent's research,
and the kernel takes the pre-mortem's end in the gather's write. Its picks
are its own, handled here.
-}
reviewRun :: Flow ReviewRunS 'Ctx 'Nothing 'Findings
reviewRun =
    Handle PickHandler $
        Do Fuel
            :> Do GatherSources
            :> risk riskLoop Stop End
            :> reviewCore

type ReviewRunS =
    HandleS PickE (DoS Fuel :>> DoS GatherSources :>> RiskS '[] '[] :>> ReviewCoreS)

{- | The pr-review flow, led by the review-lead. One skeptic forks in the
risk scope as the run starts and works while the lead plans: its spawn is
the risk research's, so the skeptic comes first ("App.Ready").
Each regroup round awaits it, so its hand-back lists the causes at the risk
notes, then the @owners@ step names each cause's owner reviewer before the
reviewers spawn. On a later round the await passes at once. Once triage is
done a verifier checks each group of kept findings the kernel planted
("Facts.Review.Logic.Verifiers"), then the lead hands back.
-}
prReview :: Flow PrReviewS 'Ctx 'Nothing 'Findings
prReview =
    Handle PickHandler $
        Do Fuel
            :> Do GatherSources
            -- Outside the loop, so the skeptic's hand-back routes to this fork.
            :> Scope riskLoop (upTo 1 Stop (ForkOf researchers DeriskResearch))
            :> Loop
                "regroup"
                ( Do ReviewPlanS
                    :> Scope riskLoop (Await researchers :> Do Notes)
                    :> Do Owners
                    :> parallel reviewers (Do ReviewGroup)
                    -- Stop, as 'reviewCore' says.
                    :> Capped (upToByFuel 1 2 3) Stop (Step TriageS)
                )
            -- The kernel takes verify_plan in triage.done's write: the groups are its list.
            :> Do VerifyPlan
            :> parallel verifiers (Do Verify)
            :> Do Verified
            :> Do HandBack
  where
    reviewers = Group Fan.reviewAgents (Agents Roles.reviewer)
    -- The run's verifiers: the await waits on its planted groups too ('Fan.awaitedNamed').
    verifiers = Group Fan.verifiers (Agents Roles.verifier)

type PrReviewS =
    HandleS
        PickE
        ( DoS Fuel
            :>> DoS GatherSources
            :>> ResearchersS DeriskResearch
            :>> LoopS
                    ( DoS ReviewPlanS
                        :>> MergedS
                        :>> DoS Owners
                        :>> ParallelS (DoS ReviewGroup)
                        :>> CappedS (DoS TriageS)
                    )
            :>> DoS VerifyPlan
            :>> ParallelS (DoS Verify)
            :>> DoS Verified
            :>> DoS HandBack
        )

{- | A review once its sources are gathered: the lead plans it (the diff's
tier and facts, and the requirement groups, which seed the locked
reviewers, "Facts.Review.Logic.Seed"), a reviewer forks per locked lane and per
group, the lead triages their findings once every reviewer is done, and
hands back once.
-}
reviewCore :: Flow ReviewCoreS 'Ctx 'Nothing 'Findings
reviewCore =
    Loop
        "regroup"
        ( Do ReviewPlanS
            :> parallel reviewers (Do ReviewGroup)
            -- Stop, not Refuse: at the cap a stale plan's triage.done
            -- is refused too, so refusing the regroup is a dead end.
            :> Capped (upToByFuel 1 2 3) Stop (Step TriageS)
        )
        :> Do HandBack
  where
    -- The run's reviewers: the await waits on them too ('Fan.awaitedNamed').
    reviewers = Group Fan.reviewAgents (Agents Roles.reviewer)

type ReviewCoreS =
    LoopS
        ( DoS ReviewPlanS
            :>> ParallelS (DoS ReviewGroup)
            :>> CappedS (DoS TriageS)
        )
        :>> DoS HandBack

{- | Half of each level's cap, never below @least@. A per-group cap stays
per group: the kernel counts no groups, so its row's prose says the half.
-}
halved :: Natural -> PerFuel Limit -> PerFuel Limit
halved least = fmap $ \case
    UpTo most -> UpTo (max least (most `div` 2))
    PerGroup -> PerGroup

{- | The design discussion named @name@: spawn a researcher on a fact gap, or
ask the user design questions, each explained before it is asked, then the
other actions; @extend@ grants every budget again at the user's yes.
-}
discuss ::
    ( Summands ('("enough", 'Ctx) ': '("research", 'Ctx) ': '("discuss", 'Ctx) ': ss)
    , Over 'Ctx ss
    , PickLabels
        ('("enough", 'Ctx) ': '("research", 'Ctx) ': '("discuss", 'Ctx) ': ss)
        ('("enough", 'Ctx) ': '("research", 'Ctx) ': '("discuss", 'Ctx) ': ss)
    , Typeable ss
    ) =>
    Name ->
    Branches bs ss 'Nothing 'Ctx ->
    Flow (DiscussS ss bs) 'Ctx 'Nothing 'Ctx
discuss name actions =
    researchLoop
        name
        Research
        designResearcherLimit
        Extend
        (#discuss :-> Capped designQuestionLimit Extend (Step Discuss) :& actions)
  where
    -- The researchers a design spawns, by Fuel: the architect's discussion.
    designResearcherLimit = upToByFuel 10 60 200
    -- The design questions the user is asked in a discussion, by Fuel.
    designQuestionLimit = upToByFuel 50 200 500

type DiscussS :: [(Symbol, Ty)] -> [Shape] -> Shape
type DiscussS ss bs =
    ResearchLoopS Research ('("discuss", 'Ctx) ': ss) (CappedS (DoS Discuss) ': bs)

{- | A 'choiceLoop' named @name@ whose first action, @research@, spawns
researchers by the step @r@ up to the cap, where @atCap@ acts, and whose
@enough@ merges their notes, both in its scope, then the other actions. The name is the pick's
state and the researchers' scope; @r@ names the prose and the meter.
-}
researchLoop ::
    ( Meter r
    , Sig r ~ '( 'Ctx, 'Nothing, 'Ctx)
    , Summands ('("enough", 'Ctx) ': '("research", 'Ctx) ': ss)
    , Over 'Ctx ss
    , PickLabels
        ('("enough", 'Ctx) ': '("research", 'Ctx) ': ss)
        ('("enough", 'Ctx) ': '("research", 'Ctx) ': ss)
    , Typeable ss
    ) =>
    Name ->
    Sing (r :: GatherStep) ->
    PerFuel Limit ->
    AtCap ->
    Branches bs ss 'Nothing 'Ctx ->
    Flow (ResearchLoopS r ss bs) 'Ctx 'Nothing 'Ctx
researchLoop name research cap atCap actions =
    choiceLoop name merged (#research :-> researchersOf :& actions)
  where
    -- Researchers up to the cap: each spawn starts a child of the group. In
    -- the choice's scope, as one flow may hold two choices that research.
    researchersOf = Scope name (Capped cap atCap (ForkOf researchers research))
    -- Every researcher's hand-back, awaited, then merged into the notes: a choice's @enough@.
    merged = Scope name (Await researchers :> Do Notes)

{- | The researchers a choice spawns, each handing back its facts: the
group's state is its 'Await'. Run by @flows/steps.nix@'s runner of
@research@, which "Run.Table" checks. A skeptic is one too: its family is
researcher, so an await on this group holds for it.
-}
researchers :: Group 'Ctx
researchers = Group "researchers" (Agents Fan.researcher)

type ResearchLoopS :: GatherStep -> [(Symbol, Ty)] -> [Shape] -> Shape
type ResearchLoopS r ss bs =
    ChoiceLoopS 'Ctx ('("research", 'Ctx) ': ss) MergedS (ResearchersS r ': bs)

type ResearchersS r = ScopeS (CappedS (ForkS (DoS r)))

type MergedS = ScopeS (AwaitS :>> DoS Notes)

-- | Write the plan, refine it, then settle it with the user.
propose :: Flow ProposeS 'Ctx ('Just 'Plan) 'Ctx
propose = Do PlanS :> refine :> settle

type ProposeS = DoS PlanS :>> SkippableS 'Plan RefineS :>> SettleS

{- | Present the plan and confirm it, at every level. Questions about it
present it again, with the answers, up to a cap per plan round by Fuel;
then the user is asked whether to go on. A confirmed plan exits; an adjusted
one takes the user's correction and goes back round, up to a cap by Fuel,
then a stop.
-}
settle :: Flow SettleS 'Plan ('Just 'Plan) 'Ctx
settle =
    Loop "questions" (Do Present :> Capped planQuestions Extend (Step Confirm))
        :> Case
            (#confirmed :-> Exit :& #adjusted :-> Capped roundLimit Stop (Step Adjust) :& End)
  where
    roundLimit = upToByFuel 5 10 30

-- | The questions about a plan, per plan round, by Fuel.
planQuestions :: PerFuel Limit
planQuestions = upToByFuel 10 20 50

type SettleS =
    LoopS (DoS Present :>> CappedS (DoS Confirm))
        :>> CaseS '[ExitS, CappedS (DoS Adjust)]

{- | The passes that refine a plan, in order: add or drop one here. Each
hands back findings; the lead alone edits the plan. Balanced and Max run it,
on a plan settled without the user too; Low skips it ('lowSkips').
-}
refine :: Flow (SkippableS 'Plan RefineS) 'Plan 'Nothing 'Plan
refine =
    skippableBlock refineName lowSkips $
        Do SimplifyP :> Do GeneralizeP :> Do StandardsP :> Do AlignP

type RefineS =
    DoS SimplifyP :>> DoS GeneralizeP :>> DoS StandardsP :>> DoS AlignP

{- | @draft@ opens the draft PR before the first commit, so each slice's
branch starts off the PR branch. At @slice@ the lead draws the plan as a
graph of slices; an implementer builds each, and the group's await is left
by itself once every live slice is settled: merged or dropped. @implement@
joins the slices' diffs at once, and the refactor polishes it. Low skips
the refactor, Balanced at or below 100 changed lines.
-}
build :: Flow BuildS 'Plan 'Nothing 'Diff
build =
    Do Draft
        :> sliced (Do SliceS) implementers ImplementSlice Implement
        :> skippable Refactor (PerFuel Always (AtOrBelow 100) Never)
  where
    implementers = Group Fan.implementers (Agents Fan.implementer)

type BuildS =
    DoS Draft
        :>> SlicedS (DoS SliceS) ImplementSlice Implement
        :>> SkippableS 'Diff (DoS Refactor)

{- | The work drawn as slices, then one worker per slice, all at once,
then their diffs joined: @draw@ adds the slices (@state slice add@), the
group's await is left by itself once every live slice is settled, merged or
dropped, as 'Fan.awaitedNamed' names the group's work 'Fan.Slices'.
-}
sliced ::
    ( StepSet k
    , Sig work ~ '(p, 'Nothing, r)
    , Sig join ~ '( 'List r, 'Nothing, b)
    , KnownTy p
    , KnownTy r
    , KnownTy b
    , NotSum p
    , NotSum r
    , Joins e 'Nothing
    ) =>
    Flow draw a e ('List p) ->
    Group r ->
    Sing (work :: k) ->
    Sing (join :: k) ->
    Flow (SlicedS draw work join) a (Join e 'Nothing) b
sliced draw workers work join = draw :> parallel workers (Do work) :> Do join

type SlicedS :: Shape -> k -> k -> Shape
type SlicedS draw work join = draw :>> ParallelS (DoS work) :>> DoS join

{- | The review block, one 'Diff' in and one out, so another flow can glue it
in: whoever does supplies the requirements the diff must meet. It forks a
child review run (@state init --parent --flow review@), which reviews the
diff against the parent's requirements, and waits for its hand-back; the
judged join then hands its findings to pick, which reads the child's
judgement. A clean child review reaches pick with no rows: pick takes
@final@.
-}
review :: Flow ReviewS 'Diff 'Nothing 'Diff
review = Fork reviews reviewRun :> Await reviews :> Do Judged :> fixReReview
  where
    -- Named as the engineer's state was: the await's state is @review@, the fork's @spawn_review@.
    reviews = Group "review" (ChildRuns ReviewFlow)

type ReviewS = ForkS ReviewRunS :>> AwaitS :>> DoS Judged :>> FixReReviewS

{- | Pick, fix and re-review the fix until a pick is final or a re-review
clean. Each @pick.loop@ spends a re-review, #351's @n(m)@: once none is
left, pick offers only @pick.final@. Pick is the fix's draw: the lead adds
the fix slices there, a fixer fixes each, and @fix@ records the PR branch's
head once their branches are merged.
-}
fixReReview :: Flow FixReReviewS 'Findings 'Nothing 'Diff
fixReReview =
    Loop
        "fix"
        ( sliced (Capped (upToByFuel 1 6 8) Refuse (Step PickRows)) fixers FixSlice Fix
            :> Do ReReview
        )
  where
    fixers = Group Fan.fixers (Agents Fan.fixer)

type FixReReviewS =
    LoopS (SlicedS (CappedS (DoS PickRows)) FixSlice Fix :>> DoS ReReview)

{- | @describe@ writes the body, @visual@ fills a missing visual and @simplify_pr@
checks the result. @describe@ is never skipped (the Keep law); @visual@ and
@simplify_pr@ are one skippable block, @polish@, off the Low line
('lowSkips'). Its name lands in stored logs as @skip_polish@.
-}
describe :: Flow DescribeS 'Diff 'Nothing 'PR
describe = Do Describe :> skippableBlock "polish" lowSkips (Do Visual :> Do SimplifyPR)

type DescribeS = DoS Describe :>> SkippableS 'PR (DoS Visual :>> DoS SimplifyPR)

{- | CI ends green, or deferred when the PR goes into an epic: either way the PR
goes on to @ready@. No level skips @ready@: a round on an existing PR leaves its PR as it
is, by its task's shape, and records the url it keeps. @gaps@ runs last, so
it sees every gap the run hit, and delays nothing the user waits on.
-}
ship :: Flow ShipS 'PR 'Nothing 'PR
ship =
    Loop "ci" (Do AwaitCi :> upTo 5 Stop (Step FixPR))
        :> Case (#green :-> Id :& #deferred :-> Id :& End)
        :> Do Ready
        :> Case (#done :-> Id :& #skipped :-> Id :& End)
        :> Do Gaps

type ShipS =
    LoopS (DoS AwaitCi :>> CappedS (DoS FixPR))
        :>> CaseS '[IdS, IdS]
        :>> DoS Ready
        :>> CaseS '[IdS, IdS]
        :>> DoS Gaps

{- | The child engineer runs a lead hands a request to whole, each beside it:
its init (@state init --parent@) at the fork is its spawn. An engineer's, or a
10x's: the child's own init names its flow, as the body is not drawn.
-}
delegates :: Group 'PR
delegates = Group "delegates" (ChildRuns EngineerFlow)
