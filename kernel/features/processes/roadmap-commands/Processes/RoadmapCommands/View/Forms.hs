-- | How the text of a flag is written, for a refusal and for the help.
module Processes.RoadmapCommands.View.Forms (
    formsOf,
    acceptedLines,
) where

import Data.Function (on)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Api (roleText, untilText)
import Processes.RoadmapCommands.Logic.Input
import Shared.Stored.StepArtifact (shellWord)

-- | What a flag takes, as we write it.
formsOf :: Input -> Text
formsOf = \case
    ItemName -> "an item of the roadmap"
    NewItemName -> "a new item's id"
    TookOutFlag -> "an item of the roadmap, then how its code left the branch"
    AfterFlag -> "items of the roadmap with commas between them, or none"
    RoleFlag -> oneOf roleText
    UntilFlag -> oneOf untilText
    IssueFlag -> "https://github.com/<owner>/<repo>/issues/<number>"
    PrFlag -> "https://github.com/<owner>/<repo>/pull/<number>"
    BriefFlag -> "<run>:<seq>, as state artifact printed it"
  where
    oneOf :: (Bounded a, Enum a) => (a -> Text) -> Text
    oneOf text = Text.intercalate " or " (map text [minBound ..])

-- | A line per form of 'acceptedForms', with every other text read as it.
acceptedLines :: [Text]
acceptedLines = map line (NonEmpty.groupBy ((==) `on` readsAs) acceptedForms)
  where
    readsAs accepted = (accepted.flag, accepted.form)
    line forms@(one :| _) =
        subject one.flag
            <> " "
            <> one.form
            <> ": also "
            <> Text.intercalate " | " (map typed (NonEmpty.toList forms))
    -- As typed after the flag, so a flag given again shows itself once more.
    typed accepted =
        Text.intercalate
            (" " <> inputText accepted.flag <> " ")
            (map shellWord (NonEmpty.toList accepted.given))
    subject = \case
        NewItemName -> "add " <> inputText NewItemName
        flag -> inputText flag
