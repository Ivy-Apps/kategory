-- | Why a hand-back records nothing or logs no gap, with the fix.
module Processes.Handbacks.View.Refusal (
    unloggedGaps,
    handbackFailure,
) where

import Control.Applicative ((<|>))
import Data.List (find)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..), roleText)
import Facts.Gaps.Api (recordGapCommand)
import Facts.Gaps.Api qualified as Gap
import Facts.Workgraph.Api (recordGone)
import Processes.Handbacks.Data.Stored.Refusal (Refusal (..))
import Processes.Handbacks.Data.Stored.Refusal qualified as Handback (
    Refusal (..),
 )
import Processes.Handbacks.Logic.Refusal (areaNames, refusalText)
import Run.Commands (failedHandback)
import Run.Fold qualified as Fold
import Run.State (RunState (..))
import Run.Strictness (strictness)
import Shared.Console (Exit (..), Failure (..))
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.StepArtifact (shaText)

{- | Each malformed @Gap:@ line, which logs no gap and never refuses its
hand-back: its text, the words it lacks and the fix that logs it.
-}
unloggedGaps :: [Gap.GapLine] -> Text
unloggedGaps gapLines =
    Text.concat
        [ "gap not logged: "
            <> Gap.gapTextText text
            <> ", its words not "
            <> Gap.gapLineRule
            <> "\nfix: "
            <> recordGapCommand text
            <> "\n"
        | Gap.Malformed text <- gapLines
        ]

-- | Why this role's hand-back records nothing, with its fix: the hook and @state handback@ both tell it.
handbackFailure ::
    RunState -> AgentRole -> Maybe RunId -> Handback.Refusal -> Failure
handbackFailure state role child refusal =
    Failure BadInput "the hand-back" (refusalText refusal) (pure (fixOf refusal))
  where
    fixOf = \case
        NoToken -> again "a token added as line 1"
        NoArea _ -> again ("its Touches: line bare names only, comma-separated: " <> areaNames)
        -- The shape the simplify_pr row's task asks for (flows/steps.nix), the sha
        -- filled in. A Shell MainSpec test fails when the two differ.
        NoSimplified head' ->
            again
                ( "READY on line 1, then a blank line, then Simplified: "
                    <> maybe "<head sha>" shaText head'
                    <> " as the last line"
                )
        {- A tasked child awaits only CI or a merge: an AWAIT of anything else
        (its own handover) reads as its agent gone. An untasked child's hand-back ends it. -}
        NotAwaitable _ named ->
            maybe
                "state help"
                recordGone
                (find (isJust . Fold.childRefIn state) (named <|> child))
        Why _ -> "state help"
    -- The hook calls this too: a strict run's fix pipes nothing in.
    again what =
        failedHandback
            (strictness state.start)
            ( "state handback "
                <> roleText role
                <> foldMap ((" --child " <>) . runIdText) child
                <> " < <the hand-back, "
                <> what
                <> ">"
            )
