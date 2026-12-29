-- | What a merge prints, and why it is refused.
module Processes.Chief.View.MergeText (
    mergedLine,
    wordsText,
    mergeRefusedText,
    notHandedOver,
    mergeRefused,
    mergeHeld,
    mergeRefusedWith,
    mergeFailed,
    mergeUnexplained,
) where

import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Api qualified as Roadmap
import Processes.Chief.Logic.ChiefMerge qualified as ChiefMerge
import Processes.Chief.Logic.Pull qualified as Pull (Said (..), lastTouched)
import Processes.Chief.View.PullState (pullStateText)
import Shared.Console (Exit (..), Failure (..))
import Shared.FixLine (commented)
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Words (tshow)

mergedLine :: Artifact.Url -> Artifact.Sha -> Text
mergedLine url head' = "merged " <> Artifact.urlText url <> " " <> Artifact.shaText head' <> "\n"

-- | What the approver wrote at the approval or later, each line quoted.
wordsText :: [Pull.Said] -> Text
wordsText = foldMap $ \said ->
    "the approver wrote at "
        <> tshow (Pull.lastTouched said)
        <> ":\n"
        <> Text.unlines (map ("> " <>) (foldMap Text.lines said.texts))

mergeRefusedText :: ChiefMerge.Refused -> Text
mergeRefusedText = \case
    ChiefMerge.NotShown -> "GitHub does not show it to this account"
    ChiefMerge.NotApproved state -> "it reads as " <> pullStateText state <> ", not as approved"
    ChiefMerge.OnlyLogged state ->
        "a run logged it as merged, but on GitHub it is " <> pullStateText state
    ChiefMerge.JudgedOther head' ->
        "its head is " <> Artifact.shaText head' <> " now, not the one judged"

notHandedOver :: Artifact.Url -> Failure
notHandedOver url = mergeRefused url "no run holds it handed over"

-- | Nothing was merged, and the same call again would say the same.
mergeRefused :: Artifact.Url -> Text -> Failure
mergeRefused =
    mergeRefusedWith
        ("chief watch" `commented` "it prints a PR that can be merged as approved")

-- | The roadmap holds the PR for this, given the final heads its branch must hold.
mergeHeld ::
    Artifact.Url -> Map Roadmap.ItemId Artifact.Sha -> Roadmap.HeldWhy -> Failure
mergeHeld url heads why =
    maybe mergeRefused mergeRefusedWith (Roadmap.heldFix heads why) url $
        Roadmap.heldWhyText heads why

-- | Nothing was merged, and this is the way on.
mergeRefusedWith :: Text -> Artifact.Url -> Text -> Failure
mergeRefusedWith fix url why =
    Failure
        BadInput
        (Artifact.urlText url)
        (why <> ", so nothing was merged")
        (pure fix)

-- | Nobody can tell that the PR is merged at the head asked for.
mergeFailed :: Artifact.Url -> Text -> Failure
mergeFailed = mergeOutage "safe to run again: it reads where the PR stands first"

-- | Nothing read tells why gh did not merge it: worth one more try, never a loop.
mergeUnexplained :: Artifact.Url -> Text -> Failure
mergeUnexplained url gh =
    mergeOutage
        "try once more. If it is not merged then either, show the user"
        url
        ("it is not merged. gh said: " <> gh)

mergeOutage :: Text -> Artifact.Url -> Text -> Failure
mergeOutage advice url why =
    Failure
        Outage
        (Artifact.urlText url)
        why
        (pure (("chief merge " <> Artifact.urlText url) `commented` advice))
