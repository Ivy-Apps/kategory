-- | The awaits of a review's workers as the lead reads them: its reviewers', then its verifiers'.
module Facts.Review.View.Workers (
    atReviewersLine,
    atVerifiersLine,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)
import Data.Text (Text)
import Engine.Plan.Work qualified as Work
import Facts.Review.Data.Derived.ReviewLog (ReviewLog)
import Facts.Review.Data.Derived.Work (ReviewerWork, VerifierWork)
import Facts.Review.Data.Stored.Finding (FindingId)
import Facts.Review.Data.Stored.Shard (Shard (..))
import Facts.Review.Logic.Evolve qualified as Reviewer
import Facts.Review.Logic.Log qualified as Log
import Facts.Review.Logic.Verifiers qualified as Verifier
import Shared.Stored.Fuel (Fuel)
import Shared.Stored.Words (tshow)

{- | The lines at a reviewers' await, then how to record by hand what a hook
missed there.
-}
atReviewersLine ::
    -- | A line that opens with the await's name.
    (Text -> Text) ->
    -- | How the ready reviewers are spawned, all at once.
    [Text] ->
    -- | The hint for a missed hook, by the spawn's command and the hand-back's words.
    (Text -> Text -> Text) ->
    -- | The role SPAWN names, or the slot to fill.
    Text ->
    -- | The slot of an id the lead fills.
    Text ->
    -- | The reviewer SPAWN names, or the slot to fill.
    Text ->
    Fuel ->
    ReviewLog ->
    ReviewerWork ->
    (NonEmpty Text, Maybe Text)
atReviewersLine atPlace batch missedHook role idSlot reviewerWord fuel review work =
    ( atPlace
        (tshow (total - unsettled) <> " of " <> tshow total <> " reviewers done")
        :| "next: the await ends by itself once every reviewer is done"
        : batch
            <> [ "each reviewer's brief holds, after the shared block, the line "
                    <> Reviewer.briefPrefix
                    <> " "
                    <> idSlot
                    <> ", the id SPAWN names: its spawn and hand-back move that reviewer"
               ]
            <> [ "a reviewer that reads two shards needs the files and causes of both in its prompt: "
                    <> Log.slotReadsText slot (Just ((.id) <$> shards))
               | slot <- Reviewer.liveSlots work
               , Just shards@(_ :| _ : _) <- [Log.slotShards review slot]
               ]
    , Just $
        missedHook
            ("state reviewer spawned " <> reviewerWord)
            (role <> " --reviewer " <> reviewerWord)
    )
  where
    total = length (Work.nodesOf Reviewer.kind work)
    unsettled = length (Reviewer.unsettled fuel work)

{- | The lines at a verifiers' await, then how to record by hand a hand-back
a hook missed there.
-}
atVerifiersLine ::
    -- | A line that opens with the await's name.
    (Text -> Text) ->
    -- | How the ready verifiers are spawned, all at once.
    [Text] ->
    -- | The hint for a missed hook, by the hand-back's words.
    (Text -> Text) ->
    -- | The role SPAWN names, or the slot to fill.
    Text ->
    -- | The slot of an id the lead fills.
    Text ->
    -- | The group SPAWN names, or the slot to fill.
    Text ->
    Fuel ->
    Set FindingId ->
    VerifierWork ->
    (NonEmpty Text, Maybe Text)
atVerifiersLine atPlace batch missedHook role idSlot groupWord fuel verified work =
    ( atPlace
        (tshow (total - unsettled) <> " of " <> tshow total <> " verifier groups done")
        :| "next: the await ends by itself once every verifier group is done"
        : batch
            <> [ "each verifier's prompt is the whole output of state brief "
                    <> role
                    <> " --verifier "
                    <> idSlot
                    <> ", pasted as printed: the spawn hook refuses any other prompt"
               , "its line "
                    <> Verifier.verifierBriefPrefix
                    <> " "
                    <> idSlot
                    <> " names the group SPAWN names: its spawn and hand-back move that group"
               ]
    , Just (missedHook (role <> " --verifier " <> groupWord))
    )
  where
    total = length (Work.nodesOf Verifier.verifierKind work)
    unsettled = length (Verifier.unsettledGroups fuel verified work)
