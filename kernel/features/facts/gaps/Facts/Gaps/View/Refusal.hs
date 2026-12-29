-- | Why a gap's change or link is refused, in words, and the gap commands that fix it.
module Facts.Gaps.View.Refusal (
    explainUnknownGap,
    explainClosedGap,
    explainLinkedGap,
    explainPendingGap,
    linkRefused,
    gapSameLine,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Gaps.Data.Derived.Cluster (LinkRefusal (..))
import Facts.Gaps.Data.Derived.State (GapChange (..), StatusChange)
import Facts.Gaps.Data.Stored.Gap (
    Closure (..),
    GapMove (..),
    GapSource,
    gapSourceText,
 )
import Facts.Gaps.Logic.Status (statusGapChange)
import Numeric.Natural (Natural)
import Shared.Console (Exit (BadInput), Failure (..), choose, refused)
import Shared.FixLine (Slot (..), commented, orNext, slot)
import Shared.Stored.Artifact (Uri, uriText)
import Shared.Stored.Id (EventRef, eventRefText)
import Shared.Stored.StepArtifact (quotedWord)
import Shared.Stored.Text (oneLineText)
import Shared.Stored.Words (tshow)

-- | A change naming a seq that is no gap of the run, which has these open.
explainUnknownGap :: Natural -> GapChange -> [EventRef] -> Failure
explainUnknownGap n change open =
    choose
        ("gap " <> tshow n)
        "the run logged no gap at this seq"
        (orNext "the run has no open gap" (map (`gapChangeLine` change) open))

-- | A change of a gap closed already so, its source kept for the gap that comes back.
explainClosedGap :: EventRef -> GapSource -> Closure -> Failure
explainClosedGap ref source closure =
    refused
        ("gap " <> eventRefText ref)
        ("it closed already, " <> closureText closure)
        ( "state record gap "
            <> slot TextSlot
            <> " --source "
            <> gapSourceText source
            <> " --evidence "
            <> eventRefText ref
                `commented` "only if it came back"
        )

-- | A change of a gap linked to this root: the root takes it.
explainLinkedGap :: EventRef -> EventRef -> StatusChange -> Failure
explainLinkedGap ref root change =
    refused
        ("gap " <> eventRefText ref)
        ("it is linked to gap " <> eventRefText root <> ", whose fix is its fix")
        (gapChangeLine root (statusGapChange change))

-- | A link of a gap with a fix proposed in this PR.
explainPendingGap :: EventRef -> Uri -> Failure
explainPendingGap ref pr =
    refused
        ("the link of gap " <> eventRefText ref)
        ("a fix is proposed already in " <> uriText pr <> ": only an open gap links")
        (gapMoveLine ref (Close (Fixed pr)) `commented` "once that PR merged")

-- | Why the runs refuse a link of gap @dup@ to the gap @root@ names, with the fix.
linkRefused :: EventRef -> EventRef -> LinkRefusal -> Failure
linkRefused dup root = \case
    UnknownRoot ->
        unlinked
            ("no run in the store has a gap at " <> eventRefText root)
            ("state report gaps" `commented` "link it to a gap this lists, named run:seq")
    ClosedRoot resolved closure ->
        unlinked
            ( "its cluster's root, gap "
                <> eventRefText resolved
                <> ", closed already, "
                <> closureText closure
                <> ": only a gap not closed takes a duplicate"
            )
            (gapMoveLine dup (Close closure) `commented` "if that close holds for it too")
    Cycle ->
        unlinked
            ( "gap "
                <> eventRefText root
                <> " is gap "
                <> eventRefText dup
                <> " or links to it: the link would close a cycle"
            )
            ( "state report gaps"
                `commented` "link it to a gap of another cluster, named run:seq"
            )
  where
    unlinked why fix = Failure BadInput ("the link of gap " <> eventRefText dup) why (pure fix)

-- | How a gap closed, as a refusal tells it.
closureText :: Closure -> Text
closureText = \case
    Fixed pr -> "fixed by " <> uriText pr
    WontFix why -> "won't fix: " <> oneLineText why

-- | The gap command that changes the gap of this @run:seq@ so.
gapChangeLine :: EventRef -> GapChange -> Text
gapChangeLine ref = \case
    Moves move -> gapMoveLine ref move
    Sources source ->
        Text.unwords ["state gap source", eventRefText ref, gapSourceText source]
    SameAs root -> gapSameLine ref root

-- | The gap command that links the gap of this @run:seq@ to the root it duplicates.
gapSameLine :: EventRef -> EventRef -> Text
gapSameLine ref root = Text.unwords ["state gap same", eventRefText ref, eventRefText root]

-- | The gap command that moves the gap of this @run:seq@ so.
gapMoveLine :: EventRef -> GapMove -> Text
gapMoveLine ref = \case
    Propose pr -> byPr "proposed" pr
    Close (Fixed pr) -> byPr "fixed" pr
    Close (WontFix why) ->
        "state gap wontfix "
            <> eventRefText ref
            <> " "
            <> quotedWord (oneLineText why)
  where
    byPr move pr =
        Text.unwords
            ["state gap", move, eventRefText ref, "--pr", quotedWord (uriText pr)]
