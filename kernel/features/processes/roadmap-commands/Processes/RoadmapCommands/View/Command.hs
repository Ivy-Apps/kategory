-- | How a line spells a command of the roadmap, so that it runs as printed once the agent filled its blanks.
module Processes.RoadmapCommands.View.Command (
    RoadmapCommand (..),
    Flag (..),
    Given (..),
    ChiefCommand (..),
    commandText,
    inOneLine,
    chiefText,
    names,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Api
import Processes.RoadmapCommands.Logic.Input (Input (..), inputText)
import Shared.Stored.Id (
    EventRef,
    RunId,
    SessionId (..),
    eventRefText,
    runIdText,
 )
import Shared.Stored.StepArtifact (PrAddress, Url, prUrl, shellWord, urlText)

data RoadmapCommand
    = ShowRoadmap
    | AddItem (Given ItemId) [Flag]
    | ChangeItem ItemId (NonEmpty Flag)
    | DropItem ItemId
    | -- | From a run the agent names.
      TakeItems
    | -- | Chief's: the user's step is done, by their words.
      RetryAsUserDid ItemId
    | -- | Chief's: something changed since the failure.
      RetryAsChanged ItemId
    | -- | Chief's: the next step is the user's.
      ParkForUser ItemId
    | -- | Chief's: it failed, and why.
      ParkAsFailed ItemId
    | -- | Chief's: opens its empty draft pull request.
      OpenDraft ItemId
    | -- | Chief's.
      RequestDeploy ItemId
    | -- | Chief's.
      DeployIsLive ItemId
    | ResumeRun RunId
    deriving stock (Eq, Show)

-- | What chief types at its hub. A start is no 'RoadmapCommand': @state chief start@ only prints a plan.
data ChiefCommand
    = OnRoadmap RoadmapCommand
    | StartItem ItemId
    | MergePr PrAddress
    | -- | Whether a process of the session is left.
      AskAlive SessionId
    deriving stock (Eq, Show)

-- | A flag of an add or a change.
data Flag
    = BriefIs (Given EventRef)
    | RoleIs Role
    | IssueIs Url
    | -- | The whole new list.
      AfterAll (Given (Set ItemId))
    | UntilIs Until
    | -- | A pull request the agent names.
      PrIs
    | -- | The code of this item is out of the branch: the agent says how. Only chief's run takes it.
      TookOut ItemId
    deriving stock (Eq, Show)

-- | A value the kernel knows, or a blank the agent fills.
data Given a = Known a | Blank
    deriving stock (Eq, Show)

-- | The commands as one line that stops at the first refused one.
inOneLine :: NonEmpty RoadmapCommand -> Text
inOneLine = Text.intercalate " && " . map commandText . toList

-- | As any agent runs it.
commandText :: RoadmapCommand -> Text
commandText = Text.unwords . spelled ["state", "chief"]

-- | As chief runs it: its own acts by the @chief@ program.
chiefText :: ChiefCommand -> Text
chiefText =
    Text.unwords . \case
        OnRoadmap command -> spelled ["chief"] command
        StartItem item ->
            ["chief", "start", "item", itemWord (Known item)]
                <> ["--repo", blank "<dir>", "--fuel", blank "<fuel>"]
        MergePr pr -> ["chief", "merge", shellWord (urlText (prUrl pr))]
        AskAlive (SessionId session) -> ["chief", "sessions", "alive", shellWord session]

-- | The words of the command, those of chief's acts after this program.
spelled :: [Text] -> RoadmapCommand -> [Text]
spelled program = \case
    ShowRoadmap -> roadmap []
    AddItem item flags -> roadmap $ ["add", itemWord item] <> foldMap flagWords flags
    ChangeItem item flags -> roadmap $ ["change", itemWord (Known item)] <> foldMap flagWords flags
    DropItem item -> roadmap ["drop", itemWord (Known item)]
    TakeItems -> roadmap ["take", blank "<run>"]
    RetryAsUserDid item -> chief ["retry", itemWord (Known item), "--user-did", blank "<answer>"]
    RetryAsChanged item -> chief ["retry", itemWord (Known item), "--changed", blank "<why>"]
    ParkForUser item -> chief ["park", itemWord (Known item), "--needs-user", blank "<text>"]
    ParkAsFailed item -> chief ["park", itemWord (Known item), "--failed", blank "<why>"]
    OpenDraft item -> chief ["draft", itemWord (Known item), "--repo", blank "<owner>/<repo>"]
    RequestDeploy item -> chief ["deploy", itemWord (Known item), "requested"]
    DeployIsLive item -> chief ["deploy", itemWord (Known item), "live"]
    ResumeRun run -> ["state", "init", "--resume", shellWord (runIdText run)]
  where
    roadmap = (["state", "roadmap"] <>)
    chief = ((program <> ["roadmap"]) <>)

flagWords :: Flag -> [Text]
flagWords = \case
    BriefIs brief -> [inputText BriefFlag, given "<run>:<seq>" eventRefText brief]
    RoleIs role -> [inputText RoleFlag, shellWord (roleText role)]
    IssueIs url -> [inputText IssueFlag, shellWord (urlText url)]
    AfterAll needs -> [inputText AfterFlag, given "<id>" listed needs]
    UntilIs end -> [inputText UntilFlag, shellWord (untilText end)]
    PrIs -> [inputText PrFlag, blank "<pr-url>"]
    TookOut lower -> [inputText TookOutFlag, itemWord (Known lower), blank "<why>"]
  where
    listed needs
        | Set.null needs = "none"
        | otherwise = Text.intercalate "," . map itemIdText . Set.toList $ needs

itemWord :: Given ItemId -> Text
itemWord = given "<id>" itemIdText

given :: Text -> (a -> Text) -> Given a -> Text
given name written = \case
    Known value -> shellWord (written value)
    Blank -> blank name

{- | A blank as one word. Its name is one that @App.Record.slotName@ knows, so
what fills the kernel's other lines fills this one. The double quotes keep the
value one word, and its @<@ no redirection.
-}
blank :: Text -> Text
blank name = "\"" <> name <> "\""

-- | Items as prose names them.
names :: (Foldable list) => list ItemId -> Text
names = Text.intercalate ", " . map itemIdText . toList
