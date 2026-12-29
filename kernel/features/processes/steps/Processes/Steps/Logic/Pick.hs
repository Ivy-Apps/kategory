{- | The rules a review's pick meets as a command records it, beyond the
fold's own: the fold takes a pick that breaks one, so a log that holds one
still replays.
-}
module Processes.Steps.Logic.Pick (
    unmetWithReReviewLeft,
    FixSlicing (..),
    fixSlicing,
    oneFixerUpTo,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Engine.Graph.Graph (OpenGraph)
import Engine.Graph.Step (Outcome, SomeOutcome (..))
import Facts.Requirements.Api qualified as Requirement
import Facts.Review.Api (Outcome (..), ReviewStep, Sing (PickRows))
import Facts.Workgraph.Api qualified as Slice
import Run.Catalog (AnyOutcome (..), Layer (..))
import Run.Event (Event)
import Run.Fold qualified as Fold
import Run.State (RunState (..))
import Shared.Stored.Id (SliceId)
import Shared.Stored.Problem (Problem)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.StepArtifact (Judgement (..), Picks (..), VerdictKey (..))

{- | The requirements a @pick.final@ judges not met while a Re-review is
left: the engineer's "Not met always" sends each to @pick.loop@, which a
fixer fixes and a @re_review@ checks. None for another event, once the
Re-reviews are used up (the pr-describer fixes it), or once the stuck guard
asked here, which ends the loop early. The shell refuses such a pick; the
fold takes it, so a log that recorded one still replays.
-}
unmetWithReReviewLeft :: OpenGraph -> RunState -> Event -> [RequirementId]
unmetWithReReviewLeft g state event =
    [ rid
    | reReviewsLeft g state
    , not (Fold.askedStuck state.askedHere)
    , Just (_, AnyOutcome ReviewLayer (SomeOutcome PickRows _ (PickFinal picks))) <-
        [Fold.outcomeOf event]
    , (Keyed rid _, NotMet) <- Map.toList picks.verdicts
    ]

-- | Whether the loop around the run's state has a Re-review left to spend.
reReviewsLeft :: OpenGraph -> RunState -> Bool
reReviewsLeft g state = not (all Fold.usedUp (Fold.budgetsHere g state))

-- | Why a pick does not fit the fix slices live now ('Slice.liveFixes').
data FixSlicing
    = {- | A @pick.loop@ whose problems the live fix slices, each with its
      problems, do not partition, or split too finely ('fixPartition').
      -}
      Unsliced [(SliceId, NonEmpty Problem)] (Requirement.GroupingRefusal Problem)
    | -- | A @pick.final@ while these fix slices are live: a final pick fixes nothing.
      FixSlicesLive (NonEmpty SliceId)
    deriving stock (Eq, Show)

{- | Why the shell refuses this pick, by the fix slices live now: a
@pick.loop@'s problems sit each in exactly one ('fixPartition'), and a
@pick.final@ takes none. None for another event, and none for a
@pick.loop@ once the Re-reviews are used up: the fold refuses that loop
itself, with its spend's fix. The fold takes such a pick, so a log that
recorded one, or one older than fix slices, still replays.
-}
fixSlicing :: OpenGraph -> RunState -> Event -> Maybe FixSlicing
fixSlicing g state event =
    listToMaybe
        [ refusal
        | Just (_, AnyOutcome ReviewLayer (SomeOutcome _ _ outcome)) <-
            [Fold.outcomeOf event]
        , Just refusal <-
            [pickSlicing (reReviewsLeft g state) (Slice.liveFixes state.slices) outcome]
        ]

pickSlicing ::
    Bool ->
    [(SliceId, NonEmpty Problem)] ->
    Outcome (s :: ReviewStep) l ->
    Maybe FixSlicing
pickSlicing loopLeft live = \case
    PickLoop picks
        | loopLeft ->
            either
                (Just . Unsliced live)
                (const Nothing)
                (fixPartition (Fold.pickedProblems picks) (map snd live))
        | otherwise -> Nothing
    PickFinal _ -> FixSlicesLive <$> NonEmpty.nonEmpty (map fst live)
    ReviewClean _ -> Nothing
    ReviewRows _ -> Nothing
    JudgedDone -> Nothing
    FixSliceDone -> Nothing
    FixDone _ -> Nothing
    ReReviewClean _ -> Nothing
    ReReviewRows _ -> Nothing

{- | The fix slices' problems partition the picked ones, and 'oneFixerUpTo'
problems or fewer take one fix slice.
-}
fixPartition ::
    Set Problem ->
    [NonEmpty Problem] ->
    Either (Requirement.GroupingRefusal Problem) ()
fixPartition picked groups
    | Set.size picked <= oneFixerUpTo = Requirement.cappedPartition 1 picked groups
    | otherwise = Requirement.partition picked groups

-- | The most picked problems one fixer takes alone: a fixer's start costs more than their split saves.
oneFixerUpTo :: Int
oneFixerUpTo = 2
