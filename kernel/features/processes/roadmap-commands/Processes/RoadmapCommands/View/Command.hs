{- | The commands of the roadmap: the arguments of @state roadmap@ and their
help, which App runs as the 'RoadmapStep' it reads, and how a line spells a
command, so that it runs as printed once the agent filled its blanks.
-}
module Processes.RoadmapCommands.View.Command (
    RoadmapStep (..),
    roadmapInfo,
    RoadmapCommand (..),
    Flag (..),
    Given (..),
    ChiefCommand (..),
    commandText,
    inOneLine,
    chiefText,
    names,
) where

import Control.Applicative (many, optional, (<|>))
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Api hiding (Failure (..))
import Options.Applicative (ParserInfo)
import Options.Applicative qualified as Optparse
import Options.Applicative.Help.Pretty (vsep)
import Processes.RoadmapCommands.Logic.Input (Input (..), inputText)
import Processes.RoadmapCommands.Logic.Typed (
    ChangeOnly (..),
    TypedEdit (..),
    TypedFlags (..),
 )
import Processes.RoadmapCommands.View.Forms (acceptedLines)
import Shared.Arguments (paragraph, runId, sub, textArgument, textOption)
import Shared.Console (Failure)
import Shared.Stored.Fuel (choices)
import Shared.Stored.Id (
    EventRef,
    RunId,
    SessionId (..),
    eventRefText,
    runIdText,
 )
import Shared.Stored.StepArtifact (PrAddress, Url, prUrl, shellWord, urlText)

-- | What @state roadmap@ asks for.
data RoadmapStep
    = -- | The items of the worktree's run.
      ListItems
    | -- | An edit of them, its flags as typed: some read only against the roadmap.
      EditItems TypedEdit
    | -- | The items of this other run's roadmap, taken into the worktree's run.
      TakeFrom RunId
    deriving stock (Eq, Show)

-- | One verb of @state roadmap@.
type Verb = Optparse.Mod Optparse.CommandFields (Either Failure RoadmapStep)

roadmapInfo :: ParserInfo (Either Failure RoadmapStep)
roadmapInfo =
    Optparse.info
        ( Optparse.hsubparser (roadmapAdd <> roadmapChange <> roadmapDrop <> roadmapTake)
            <|> pure (Right ListItems)
        )
        ( Optparse.progDesc
            "The run's roadmap: bare, print its items; or add, change or drop one, or take another run's"
            <> Optparse.footerDoc (Just (vsep (map paragraph roadmapFooter)))
        )

roadmapAdd :: Verb
roadmapAdd =
    sub "add" "Add an item, last in the roadmap's order" $
        ( \item brief role flags ->
            Right (EditItems (TypedAdd item brief role flags))
        )
            <$> textArgument "<item>"
            <*> itemBrief
            <*> itemRole
            <*> itemFlags

roadmapChange :: Verb
roadmapChange =
    sub "change" "Change an item: each flag given replaces its field, all or none" $
        ( \item brief role flags only ->
            Right (EditItems (TypedChange item brief role flags only))
        )
            <$> textArgument "<item>"
            <*> optional itemBrief
            <*> optional itemRole
            <*> itemFlags
            <*> ( ChangeOnly
                    <$> optional (textOption "pr" "<pr-url>" "its pull request")
                    <*> optional takenOut
                    <*> Optparse.switch
                        ( Optparse.long "first"
                            <> Optparse.help "move it to the front of the order: no work stops for it"
                        )
                )

roadmapDrop :: Verb
roadmapDrop =
    sub "drop" "Drop an item: its id is never used again" $
        Right . EditItems . TypedDrop <$> textArgument "<item>"

roadmapTake :: Verb
roadmapTake =
    sub
        "take"
        "Add the new items of another run's roadmap, all or none: an item already here stays as it is, and what differs is printed"
        (fmap TakeFrom . runId <$> textArgument "<run>")

itemBrief :: Optparse.Parser Text
itemBrief = textOption "brief" "<run>:<seq>" "the stored file its agent is started with"

itemRole :: Optparse.Parser Text
itemRole = textOption "role" (choices roleText) "the lead that builds it"

itemFlags :: Optparse.Parser TypedFlags
itemFlags =
    TypedFlags
        <$> many (textOption "issue" "<url>" "an issue that holds its design; repeatable")
        <*> many
            ( textOption
                "after"
                "<id>,...|none"
                "all the items it needs first; given again, the lists join; quote a list with spaces"
            )
        <*> optional (textOption "until" (choices untilText) "when it is done")

takenOut :: Optparse.Parser (Text, Text)
takenOut =
    (,)
        <$> textOption
            "took-out"
            "<id>"
            "the item whose code left its branch, then how it left: only chief's run may use it"
        <*> textArgument "<why>"

roadmapFooter :: [Text]
roadmapFooter =
    "What a flag also reads, and the form it reads it as. Where that changes the text, it prints a `read` line. The items here are a and b:"
        : map ("- " <>) acceptedLines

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

{- | A blank as one word. Its name is one that @Shared.FixLine.slotName@ knows, so
what fills the kernel's other lines fills this one. The double quotes keep the
value one word, and its @<@ no redirection.
-}
blank :: Text -> Text
blank name = "\"" <> name <> "\""

-- | Items as prose names them.
names :: (Foldable list) => list ItemId -> Text
names = Text.intercalate ", " . map itemIdText . toList
