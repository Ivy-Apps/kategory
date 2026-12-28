{-# LANGUAGE PartialTypeSignatures #-}
{-# OPTIONS_GHC -fdefer-type-errors -Wno-deferred-type-errors -Wno-partial-type-signatures -dsuppress-module-prefixes #-}

{- | Typed gluing and typed outcomes, checked the only way a test can: each term below is
ill-typed, compiled here with its type error deferred to run time, and the
test sees that error raised. Nothing else lives in this module, so the
deferral hides no real mistake.

@-dsuppress-module-prefixes@ has GHC print a name without its unit id and
module, so a moved module changes no fragment below.
-}
module Engine.Graph.FlowSpec (spec) where

import Control.Exception (TypeError (..), evaluate, try)
import Data.List (isInfixOf)
import Data.Set qualified as Set
import Engine.Graph.Combinator (skippable, skippableBlock, upTo)
import Engine.Graph.Effect (Handler (..))
import Engine.Graph.Flow (
    Branch (..),
    Branches (..),
    CapTarget (..),
    Flow (..),
    Shape (..),
 )
import Engine.Graph.Graph (graph)
import Engine.Graph.Meter (AtCap (..))
import Engine.Graph.Step (Leg (..), Outcome, Sing, outcomeEvent, packed)
import Engine.Graph.Ty qualified as Ty
import Facts.Delivery.Data.Stored.Step.Ship (Sing (..))
import Facts.Planning.Data.Stored.Step.Gather (Sing (..))
import Facts.Planning.Data.Stored.Step.Plan (Sing (..))
import Facts.Review.Data.Stored.Step.Review (Outcome (..), Sing (..))
import Facts.Workgraph.Data.Stored.Step.Build (Sing (..))
import Flows.Architect.Logic.Flow (architect)
import Flows.Blocks.Logic.Block (gather)
import Flows.Blocks.Testlib.Triage (Sing (..))
import Flows.Engineer.Logic.Flow (engineer)
import Flows.Tenx.Logic.Flow (tenX)
import Run.Role (SomeFlow (..), flowOut)
import Shared.Stored.Fuel (SkipWhen (..), always)
import Shared.Stored.StepArtifact (Commit (..), Sha (..))
import Test.Hspec (Expectation, Spec, describe, expectationFailure, it)

spec :: Spec
spec = describe "Flow" $ do
    describe "ill_typed_terms_do_not_compile" $ do
        it "a block whose out is not the next block's in" $
            rejected
                "Couldn't match type: Ctx with: Diff"
                (Do ImplementSlice :> Do Research)

        it "an optional step that changes the type" $
            rejected
                "Couldn't match type: Diff with: Plan"
                (skippable ImplementSlice (always Never))

        it "an optional step with an exit" $
            rejected
                "Couldn't match type: Just (Sum ['(\"green\", PR), '(\"deferred\", PR)]) with: Nothing"
                (skippable AwaitCi (always Never))

        it "a loop whose body never exits" $
            rejected
                "Couldn't match type: Nothing with: Just Diff"
                ( Loop "review" (Do Refactor) ::
                    Flow _ 'Ty.Diff 'Nothing 'Ty.Diff
                )

        it "a loop whose body ends at another type than its in" $
            rejected
                "Couldn't match type: Findings with: Plan"
                ( Loop "review" (Do ImplementSlice :> Do Review) ::
                    Flow _ 'Ty.Plan 'Nothing 'Ty.Diff
                )

        it "capping a step with no meter" $
            rejectedShown
                "Could not deduce ‘Meter ImplementSlice’"
                (graph (upTo 1 Stop (Step ImplementSlice)))

        -- The exit is pinned: left free, nothing asks GHC to reduce the clashing 'Join'.
        it "a series whose two sides exit with different types" $
            rejected
                "Both sides of :> exit, with different types: Diff and Sum ['(\"green\", PR), '(\"deferred\", PR)]"
                ( Do Review :> Do FixSlice :> Do Describe :> Do AwaitCi ::
                    Flow
                        _
                        'Ty.Diff
                        ('Just 'Ty.Diff)
                        'Ty.PR
                )

        it "capping a flow that is neither a step nor a fork of one" $
            rejected
                "Couldn't match expected type: CapTarget"
                ( upTo 1 Stop (Do Fix) ::
                    Flow _ 'Ty.Findings 'Nothing 'Ty.Diff
                )

        it "a case after a step whose out is not a sum" $
            rejected
                "Couldn't match type: Diff with: Sum"
                ( Do Fix
                    :> Case
                        (#small :-> Do Describe :& #big :-> Do ImplementSlice :> Do Describe :& End)
                )

        it "a case branch under another summand's label" $
            rejected
                "Couldn't match type ‘\"small\"’ with ‘\"big\"’"
                ( Do Triage
                    :> Case
                        (#big :-> Do Describe :& #small :-> Do ImplementSlice :> Do Describe :& End)
                )

        it "a case missing a summand's branch" $
            rejected
                "Couldn't match type: '[ '(\"big\", Plan)] with: '[]"
                (Do Triage :> Case (#small :-> Do Describe :& End))

        it "a whole flow with an uncaught exit" $
            rejectedShown
                "Couldn't match type: Just Ctx with: Nothing"
                (flowOut (SomeFlow (Exit :> Do PlanS)))

        {- A class constraint, unlike an equality, is evidence the term only
        carries: 'graph' forces it where it draws the skip.
        -}
        it "an optional block over a sum: its skip would be one edge for two summands" $
            rejectedShown
                "A sum Sum"
                ( graph
                    ( Do Triage
                        :> skippableBlock "refactor" (always Never) Id
                        :> Case
                            (#small :-> Do Describe :& #big :-> Do ImplementSlice :> Do Describe :& End)
                    )
                )

        {- A sum exit comes only from a step's labelled exits: an 'Exit' of
        a sum would not say which summand it leaves as.
        -}
        it "an exit of a sum" $
            rejectedShown
                "A sum Sum"
                ( graph
                    ( Catch (Do Triage :> Exit)
                        :> Case
                            (#small :-> Do Describe :& #big :-> Do ImplementSlice :> Do Describe :& End)
                    )
                )

    -- 'Unhandled' names the effects left, in 'Eff''s order.
    describe "a_whole_flow_with_an_unhandled_effect_does_not_compile" $ do
        it "a pick no handler takes" $
            rejectedShown
                "A whole flow leaves effects unhandled: '[PickE]"
                (flowOut (SomeFlow (Handle AskHandler gather)))

        it "a question no handler takes" $
            rejectedShown
                "A whole flow leaves effects unhandled: '[AskE]"
                (flowOut (SomeFlow (Handle PickHandler gather)))

        it "each registered flow, its pick handler removed" $ do
            let fragment = "A whole flow leaves effects unhandled: '[PickE]"
            rejectedShown
                fragment
                ( flowOut
                    (SomeFlow (Handle AskHandler (Handle AwaitHandler (unhandled engineer))))
                )
            rejectedShown
                fragment
                (flowOut (SomeFlow (Handle AskHandler (Handle AwaitHandler (unhandled tenX)))))
            rejectedShown
                fragment
                ( flowOut
                    (SomeFlow (Handle AskHandler (Handle AwaitHandler (unhandled architect))))
                )

        it
            "each registered flow, its principal's handler removed: its questions bubble out"
            $ do
                let fragment = "A whole flow leaves effects unhandled: '[AskE]"
                rejectedShown fragment (flowOut (SomeFlow (Handle AwaitHandler engineer)))
                rejectedShown fragment (flowOut (SomeFlow (Handle AwaitHandler tenX)))
                rejectedShown fragment (flowOut (SomeFlow (Handle AwaitHandler architect)))

        it
            "each flow that ships or forks a PR, its wait handler removed: its waits bubble out"
            $ do
                let fragment = "A whole flow leaves effects unhandled: '[AwaitE]"
                rejectedShown fragment (flowOut (SomeFlow (Handle AskHandler engineer)))
                rejectedShown fragment (flowOut (SomeFlow (Handle AskHandler tenX)))
                rejectedShown fragment (flowOut (SomeFlow (Handle AskHandler architect)))

    describe "ill_typed_outcomes_do_not_compile" $ do
        it "an exit of a step with none" $
            rejectedShown
                "Outcome leg Exited does not fit step signature '(List Diff, Nothing, Diff)"
                (outcomeEvent (packed Fix (by @'Exited Fix)))

        it "an outcome into a summand the sum lacks" $
            rejectedShown
                "No summand labelled \"huge\""
                (outcomeEvent (packed Triage (by @('Took "huge") Triage)))

        it "an outcome packed as another step's" $
            rejectedShown
                "Couldn't match type ‘Fix’ with ‘Review’"
                (outcomeEvent (packed Review (FixDone (Commit (Sha "") Set.empty))))

{- | The deferred error fires when the term is built, which 'show' forces.
The trivial constraint keeps GHC from binding the error outside the term,
where it would fire as the spec is built (the trick of should-not-typecheck).
The fragment is part of GHC's headline, so an unrelated error does not pass;
the lines after it quote the call, fragment included, so they are left out.
-}
rejected :: String -> ((() ~ ()) => Flow s i e o) -> Expectation
rejected = rejectedShown

-- | The flow under its outermost handler: a registered flow's is the agent's picks.
unhandled :: Flow (HandleS eff s) i e o -> Flow s i e o
unhandled (Handle _ flow) = flow

-- | An outcome of this step by this leg, which no constructor need declare: the test never forces it.
by :: forall l k (s :: k). Sing s -> Outcome s l
by _ = error "never forced"

-- | As 'rejected', for any term 'show' forces: an outcome's event forces its leg.
rejectedShown :: (Show a) => String -> ((() ~ ()) => a) -> Expectation
rejectedShown fragment term =
    try (evaluate (length (show term))) >>= \case
        Left (TypeError message)
            | fragment `isInfixOf` headline message -> pure ()
            | otherwise -> expectationFailure ("another type error:\n" <> message)
        Right _ -> expectationFailure "the term type-checked"

-- | Its words one space apart: GHC wraps a long type over lines.
headline :: String -> String
headline =
    unwords
        . foldMap words
        . takeWhile (not . ("In the " `isInfixOf`))
        . lines
