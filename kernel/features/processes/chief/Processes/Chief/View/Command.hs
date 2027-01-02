{- | @state chief@: its verbs, their arguments and their help. App runs the
'ChiefStep' it reads.
-}
module Processes.Chief.View.Command (
    ChiefStep (..),
    chiefInfo,
) where

import Control.Applicative (many, optional, (<|>))
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Event (AgentLaunch (AgentLaunch))
import Facts.Roadmap.Api qualified as Roadmap (Park (..), Release (..))
import Options.Applicative (ParserInfo)
import Options.Applicative qualified as Optparse
import Options.Applicative.Help.Pretty (vsep)
import Processes.Autonomous.Api qualified as Autonomous
import Processes.Chief.Data.Stored.Event (Handle (..), claimFor)
import Processes.Chief.Logic.ChiefAdmin qualified as ChiefAdmin
import Processes.Chief.Logic.ChiefArchive (Ended (..), Ending (..))
import Processes.Chief.Logic.ChiefMerge (Judged (..))
import Processes.Chief.Logic.ChiefStart (
    Ask (Ask),
    Building (Building),
    ItemStart (ItemStart),
    Lead,
    NewAgent (NewAgent),
    Revive (Revive),
    Round (Round),
    leadOf,
    roleName,
 )
import Processes.Chief.Logic.CloseIssue (
    Closing,
    Reason (DuplicateOf, Targetless),
    closing,
    parseIssueRef,
    targetlessName,
 )
import Processes.Chief.Logic.DeadRuns (graceText)
import Processes.Chief.Logic.Inbox (kindText, printsForChief)
import Processes.Chief.Logic.Inbox qualified as Kind (Kind (PrMissing))
import Processes.Chief.Logic.Pull.Reads (pollGap)
import Processes.Chief.View.ChiefAdmin qualified as ChiefAdmin (deploySentence)
import Processes.Chief.View.Command.Answer (Relayed, relayUsage)
import Processes.Chief.View.Inbox qualified as Inbox (help)
import Processes.Chief.View.Open qualified as Open (help)
import Processes.Chief.View.RenderActs qualified as Acts (help)
import Processes.Handover.Api (Title, parseTitle, titleRule, titleText)
import Processes.RoadmapCommands.Api qualified as Roadmap (
    ChiefAct (..),
    deployStepText,
 )
import Shared.Arguments (
    absoluteWorktree,
    freeText,
    named,
    paragraph,
    parsedOr,
    repoOf,
    runId,
    seqOf,
    sub,
    textArgument,
    textOption,
    usage,
 )
import Shared.Console (Exit (..), Failure (..))
import Shared.Show (spanText)
import Shared.Stored.Artifact (AbsPath, absPath)
import Shared.Stored.Fuel (
    Fuel,
    choices,
    fuelName,
    parseByName,
    parseByNameAnyCase,
    parseFuel,
 )
import Shared.Stored.Id (RunId, SessionId, parseEventRef, parseSessionId)
import Shared.Stored.ItemId (ItemId, parseItemId)
import Shared.Stored.StepArtifact (
    Branch (..),
    PrAddress,
    Repo,
    parseNonBlank,
    parsePrAddress,
    parseSha,
    prUrlRule,
    shaRule,
 )
import Shared.Stored.Text (Verbatim, parseVerbatim)
import Shared.Stored.Words (parsePositive, tshow)

{- | @state chief@: which run this session leads as chief, read only; an
agent it launched, logged to that run; an agent's session to start, or the
admin session; what is open, with the PRs of these repositories too; the wait
for an item to act on, and the acts on one; the merge of a PR the watch prints
as approved; an issue to close on GitHub; a run whose session may end, or
which one did and how; or the user's words that turn the autonomous mode on or
off.
-}
data ChiefStep
    = CheckChief
    | -- | The launch, and the roadmap item it builds, if it builds one.
      LogLaunch AgentLaunch (Maybe Building)
    | -- | The run, and the session started for it.
      LogRevive RunId SessionId (Maybe Handle)
    | -- | The item the round is for.
      LogRound Handle
    | OpenChief [Repo]
    | -- | What chief did for the user.
      ListActs
    | WatchChief
    | -- | By the handles a watch printed: chief's log tells which items they name.
      SeeItems (NonEmpty Handle)
    | TakeItem Handle
    | TellRun RunId (Maybe Handle) Verbatim
    | AnswerChief Relayed
    | MergeChief PrAddress (Maybe Judged)
    | StartNew NewAgent
    | StartRound Round
    | -- | On the roadmap's item of the name typed.
      StartItem ItemStart
    | StartRevive Revive
    | StartAdmin ChiefAdmin.AdminAsk
    | CloseIssue Closing
    | ArchiveRun RunId (Maybe Ended)
    | ArchiveDead
    | -- | On the roadmap's item of this name, as typed.
      ActOnItem Text Roadmap.ChiefAct
    | -- | The empty draft pull request of the roadmap's item of this name, as typed, in this repository.
      DraftItem Text Repo
    | SwitchMode Autonomous.Command
    deriving stock (Eq, Show)

-- | One verb of @state chief@.
type Verb = Optparse.Mod Optparse.CommandFields (Either Failure ChiefStep)

{- | The verbs of @state chief@. The parser of the arguments of @chief answer@
comes in, as @state answer@ takes the same ones: 'Nothing' is an answer to a
question of the caller's own run.
-}
chiefInfo ::
    Optparse.Parser (Either Failure (Maybe Relayed)) ->
    ParserInfo (Either Failure ChiefStep)
chiefInfo answer =
    Optparse.info
        ( Optparse.hsubparser
            ( chiefCheck
                <> chiefStart
                <> chiefAdmin
                <> chiefLaunched
                <> chiefRevived
                <> chiefRoundStarted
                <> chiefOpen
                <> chiefActs
                <> chiefWatch
                <> chiefSeen
                <> chiefTake
                <> chiefTell
                <> chiefAnswer answer
                <> chiefMerge
                <> chiefCloseIssue
                <> chiefArchive
                <> chiefRoadmap
                <> chiefAutonomous
            )
        )
        ( Optparse.progDesc
            "What the fleet run this session leads as chief is, what it launched, the PRs it merges, the issues it closes and the sessions it ends"
        )

chiefCheck :: Verb
chiefCheck =
    sub
        "check"
        "Whether this session is chief, read only: exit 0 prints its run's id alone; any other exit says why it is not"
        (pure (Right CheckChief))

chiefStart :: Verb
chiefStart =
    sub
        "start"
        "Place and lock the worktree of an agent's session and print the start as one JSON object: the chief program starts it"
        ( Optparse.hsubparser
            (chiefStartNew <> chiefStartRound <> chiefStartItem <> chiefStartRevive)
        )

chiefStartNew :: Verb
chiefStartNew =
    sub
        "new"
        "A new agent, on a new branch in a worktree of its own"
        ( ( \ask base branch role fuel ->
                helpedBy
                    "chief start new --help"
                    ( StartNew
                        <$> (NewAgent <$> ask <*> pure base <*> pure branch <*> leadAt role fuel)
                    )
          )
            <$> askOptions
            <*> textOption "base" "<branch>" "origin's branch its own is cut from"
            <*> textOption "branch" "<b>" "its new branch"
            <*> textOption "role" (choices roleName) "the lead it runs as"
            <*> runFuel
        )

chiefStartRound :: Verb
chiefStartRound =
    sub
        "round"
        "An engineer's round on an open PR, in the worktree of its head branch"
        ( ( \ask pr fuel item ->
                helpedBy
                    "chief start round --help"
                    ( StartRound
                        <$> ( Round
                                <$> ask
                                <*> parsedOr ("--pr " <> pr) ("the PR is " <> prUrlRule) (parsePrAddress pr)
                                <*> fuelAt fuel
                                <*> item
                            )
                    )
          )
            <$> askOptions
            <*> textOption "pr" "<url>" "the PR, open, its head in the repository"
            <*> runFuel
            <*> itemOption "this round"
        )

chiefStartItem :: Verb
chiefStartItem =
    sub
        "item"
        "An agent on an item of the roadmap, on its draft PR: what the item builds on is merged into the PR's branch first"
        ( ( \item dir fuel ->
                helpedBy
                    "chief start item --help"
                    (StartItem <$> (ItemStart item <$> repoDir dir <*> levelOf fuel))
          )
            <$> textArgument "<item>"
            <*> repoOption
            <*> textOption
                "fuel"
                (choices fuelName)
                "its run's Fuel: a 10x-engineer's is fixed, so name that"
        )

chiefStartRevive :: Verb
chiefStartRevive =
    sub
        "revive"
        "A new session for a run whose own is dead, in the run's worktree, a 10x's in the repository it was launched in"
        ( ( \run dir item ->
                helpedBy
                    "chief start revive --help"
                    ( StartRevive
                        <$> (Revive <$> runId run <*> traverse repoDir dir <*> item)
                    )
          )
            <$> textArgument "<run>"
            <*> optional
                ( textOption
                    "repo"
                    "<dir>"
                    "a directory of the run's repository, absolute: needed when its worktree is gone"
                )
            <*> itemOption "this revive"
        )

chiefAdmin :: Verb
chiefAdmin =
    sub
        "admin"
        "The start of the one admin session, on a line of the user, read only: one JSON object, which the chief program starts it from"
        ( ( \order prompt ->
                helpedBy
                    "state chief admin --help"
                    ( StartAdmin
                        <$> ( ChiefAdmin.AdminAsk
                                <$> seqOf order
                                <*> parsedOr
                                    "the prompt"
                                    "it is not blank and does not start with -"
                                    (ChiefAdmin.parseOpening prompt)
                            )
                    )
          )
            <$> textOption
                "order"
                "<seq>"
                ( "the line of your run with the user's words that ask for the session. The autonomous mode's line starts only a deploy the roadmap waits for: the prompt then ends with exactly '"
                    <> Text.unpack ChiefAdmin.deploySentence
                    <> "'"
                )
            <*> textArgument "<prompt>"
        )

chiefAutonomous :: Verb
chiefAutonomous =
    sub
        "autonomous"
        "Switch the autonomous mode, in which chief answers every open question itself, on the user's own words alone"
        ( Optparse.hsubparser
            ( chiefSwitch
                "on"
                "Log the user's words as the mode's line, which chief's answers quote. On already: logs nothing"
                "a line these words replace: a rule that no longer holds, or the mode's own for new words"
                Autonomous.On
                <> chiefSwitch
                    "off"
                    "Log the user's words as a rule that ends the mode: questions go to the user again, the work goes on"
                    "the mode's line, which it ends without this too"
                    Autonomous.Off
            )
        )

chiefSwitch :: String -> String -> String -> Autonomous.Turn -> Verb
chiefSwitch name about replaced turn =
    sub
        name
        about
        ( ( \replaces words' ->
                helpedBy
                    ("chief autonomous " <> Text.pack name <> " --help")
                    ( SwitchMode
                        <$> ( Autonomous.Command turn
                                <$> parsedOr "the user's words" "they are not blank" (parseVerbatim words')
                                <*> traverse seqOf replaces
                            )
                    )
          )
            <$> optional (textOption "replaces" "<seq>" replaced)
            <*> textArgument "<the user's words>"
        )

repoDir :: Text -> Either Failure AbsPath
repoDir dir =
    parsedOr
        ("--repo " <> dir)
        "it is the absolute path of a directory in the repository"
        (absPath (Text.unpack dir))

helpedBy :: Text -> Either Failure a -> Either Failure a
helpedBy asking = first (\failure -> failure {fixes = pure asking})

-- | What every start of an agent for work names.
askOptions :: Optparse.Parser (Either Failure Ask)
askOptions =
    ( \dir title brief goal ->
        Ask
            <$> repoDir dir
            <*> sessionTitleOf title
            <*> parsedOr
                ("--brief " <> brief)
                "a brief is an artifact, <run>:<seq>, as state artifact printed it"
                (parseEventRef brief)
            <*> parsedOr
                "--goal"
                "the goal is the user's words: one character at least that is no space"
                (parseVerbatim goal)
    )
        <$> repoOption
        <*> textOption "title" "<t>" "its session's title, one line"
        <*> textOption "brief" "<run>:<seq>" "its brief, an artifact of your run"
        <*> textOption "goal" "<goal>" "the user's words, word for word"

repoOption :: Optparse.Parser Text
repoOption =
    textOption "repo" "<dir>" "a directory of the repository it works in, absolute"

runFuel :: Optparse.Parser (Maybe Text)
runFuel =
    optional
        ( textOption
            "fuel"
            (choices fuelName)
            "its run's Fuel: without it the agent asks the user"
        )

fuelAt :: Maybe Text -> Either Failure (Maybe Fuel)
fuelAt = traverse levelOf

levelOf :: Text -> Either Failure Fuel
levelOf raw =
    parsedOr
        ("--fuel " <> raw)
        ("Fuel is one of " <> choices fuelName)
        (parseFuel raw)

leadAt :: Text -> Maybe Text -> Either Failure Lead
leadAt roleRaw fuelRaw = do
    role <-
        parsedOr
            ("--role " <> roleRaw)
            ("a role is one of " <> choices roleName)
            (parseByName roleName roleRaw)
    fuel <- fuelAt fuelRaw
    first
        ( \fixed ->
            usage
                ("--fuel with --role " <> roleRaw)
                ("its Fuel is always " <> fuelName fixed <> ": leave --fuel out")
        )
        (leadOf role fuel)

sessionTitleOf :: Text -> Either Failure Title
sessionTitleOf raw = parsedOr ("--title " <> raw) titleRule (parseTitle raw)

chiefLaunched :: Verb
chiefLaunched =
    sub
        "launched"
        "Log an agent chief launched, to chief's run wherever it is called: the same launch again logs nothing"
        ( ( \repo worktree branch title session building ->
                first
                    (\failure -> failure {fixes = pure "state chief launched --help"})
                    ( LogLaunch
                        <$> ( AgentLaunch
                                <$> repoOf repo
                                <*> absoluteWorktree "--worktree" worktree
                                <*> parsedOr
                                    ("--branch " <> branch)
                                    "one line, not blank"
                                    (Branch branch <$ parseNonBlank branch)
                                <*> (titleText <$> sessionTitleOf title)
                                <*> sessionIdOf session
                            )
                        <*> traverse buildingAt building
                    )
          )
            <$> textOption "repo" "<owner/name>" "the GitHub repo it works in"
            <*> textOption "worktree" "<path>" "its worktree, absolute"
            <*> textOption "branch" "<b>" "its branch"
            <*> textOption "title" "<t>" "its session's title, one line"
            <*> textOption "session" "<id>" "its session's id"
            <*> optional
                ( (,)
                    <$> textOption "roadmap-item" "<item>" "the roadmap item it builds"
                    <*> many
                        ( textOption
                            "base"
                            "<item>"
                            "an item whose branch it builds on; repeatable, only with --roadmap-item"
                        )
                )
        )

buildingAt :: (Text, [Text]) -> Either Failure Building
buildingAt (item, bases) =
    Building
        <$> itemAt "--roadmap-item" item
        <*> (Set.fromList <$> traverse (itemAt "--base") bases)

-- | The launcher hands back an id the kernel printed from its log, so the log's rule reads it.
itemAt :: Text -> Text -> Either Failure ItemId
itemAt flag raw = first (usage (flag <> " " <> raw)) (parseItemId raw)

chiefRevived :: Verb
chiefRevived =
    sub
        "revived"
        "Log in chief's run that a session started for a run whose own was gone, once it runs"
        ( ( \run session item ->
                LogRevive <$> runId run <*> sessionIdOf session <*> item
          )
            <$> textArgument "<run>"
            <*> textOption "session" "<id>" "the new session's id"
            <*> itemOption "the revive"
        )

chiefRoundStarted :: Verb
chiefRoundStarted =
    sub
        "round-started"
        "Log in chief's run that a round started for an item of `chief watch`, once its session runs"
        (fmap LogRound . handleOf <$> textArgument "<handle>")

sessionIdOf :: Text -> Either Failure SessionId
sessionIdOf = parsedOr "--session" "a session's id is not empty" . parseSessionId

chiefOpen :: Verb
chiefOpen =
    Optparse.command
        "open"
        ( Optparse.info
            ( fmap OpenChief . traverse repoOf
                <$> many (textArgument "<owner/name>...")
            )
            ( Optparse.progDesc
                "What is open now, read only: the questions that wait, the agents that run and the PRs not merged, of these repositories and of each one a run handed a PR over in"
                <> Optparse.footerDoc (Just (vsep (map paragraph openFooter)))
            )
        )

chiefActs :: Verb
chiefActs =
    Optparse.command
        "acts"
        ( Optparse.info
            (pure (Right ListActs))
            ( Optparse.progDesc
                "What chief did for the user, newest first, read only, from its own run's log alone"
                <> Optparse.footerDoc (Just (vsep (map paragraph actsFooter)))
            )
        )

chiefWatch :: Verb
chiefWatch =
    Optparse.command
        "watch"
        ( Optparse.info
            ( maybe (Right WatchChief) noDigest
                <$> optional (textArgument "")
            )
            ( Optparse.progDesc
                "Wait until there is something for chief to act on, then print it with all it needs and what to do"
                <> Optparse.footerDoc (Just (vsep (map paragraph watchFooter)))
            )
        )

chiefSeen :: Verb
chiefSeen =
    sub
        "seen"
        "Items `chief watch` printed that need no other act, such as those the user was shown: none wakes chief again"
        ( maybe (Left noHandle) (fmap SeeItems . traverse handleOf) . nonEmpty
            <$> many (textArgument "<handle>...")
        )

chiefTake :: Verb
chiefTake =
    sub
        "take"
        ( "An item this session works on now: it does not wake it for "
            <> Text.unpack (spanText claimFor)
            <> ", and taking it again starts them anew"
        )
        (fmap TakeItem . handleOf <$> textArgument "<handle>")

chiefTell :: Verb
chiefTell =
    sub
        "tell"
        "Where a run's session takes messages just now, and the message for it, to send. Exit 2: the session is gone"
        ( ( \run handle words' ->
                TellRun
                    <$> runId run
                    <*> handle
                    <*> parsedOr "the text" "a message is not blank" (parseVerbatim words')
          )
            <$> textArgument "<run>"
            <*> itemOption "this message"
            <*> textArgument "<text>"
        )

itemOption :: String -> Optparse.Parser (Either Failure (Maybe Handle))
itemOption what =
    traverse handleOf
        <$> optional
            ( textOption
                "item"
                "<handle>"
                ("the item of `chief watch` " <> what <> " is about")
            )

handleOf :: Text -> Either Failure Handle
handleOf raw =
    first
        (\failure -> failure {fixes = pure "chief watch"})
        ( parsedOr
            "the handle"
            "an item's handle is one line, not blank"
            (Handle <$> parseNonBlank raw)
        )

chiefAnswer :: Optparse.Parser (Either Failure (Maybe Relayed)) -> Verb
chiefAnswer given =
    freeText
        "answer"
        "Record an answer as `state answer` does with --said or --quote, then print where the agent takes messages and what to send it"
        ((onlyRelayed =<<) <$> given)

onlyRelayed :: Maybe Relayed -> Either Failure ChiefStep
onlyRelayed =
    maybe
        ( Left
            ( relayUsage
                "an answer of its own run"
                "chief answers the questions of other runs, by their code"
            )
        )
        (Right . AnswerChief)

noHandle :: Failure
noHandle =
    Failure
        BadInput
        "no handle"
        "it names the items to consume"
        (pure "chief seen <handle>...")

chiefMerge :: Verb
chiefMerge =
    Optparse.command
        "merge"
        ( Optparse.info
            ( (\url judged -> MergeChief <$> handedOver url <*> traverse judgedBy judged)
                <$> textArgument "<pr url>"
                <*> optional
                    ( (,)
                        <$> textOption
                            "judged"
                            "<head>"
                            "the full sha of the PR's head, whose change since the approval you read"
                        <*> textArgument "<why it may land>"
                    )
            )
            ( Optparse.progDesc
                "Squash-merge a PR that `chief watch` prints as approved, at the head it read"
                <> Optparse.footerDoc (Just (vsep (map paragraph mergeFooter)))
            )
        )

handedOver :: Text -> Either Failure PrAddress
handedOver raw =
    parsedOr
        ("pull request " <> raw)
        ("the PR is " <> prUrlRule)
        (parsePrAddress raw)

judgedBy :: (Text, Text) -> Either Failure Judged
judgedBy (sha, why) =
    Judged
        <$> parsedOr ("--judged " <> sha) shaRule (parseSha sha)
        <*> parsedOr "the reason after --judged" "one line, not blank" (parseNonBlank why)

-- | A chief that started before the digest went still passes one.
noDigest :: Text -> Either Failure a
noDigest raw =
    Left
        ( Failure
            BadInput
            ("chief watch " <> raw)
            "a watch takes no digest any more: it prints what is open, until chief acted on it"
            (pure "chief watch")
        )

chiefCloseIssue :: Verb
chiefCloseIssue =
    sub
        "close-issue"
        "Close one GitHub issue and say why in one public line, only in a repository the user named to chief: a closed one is left as it is"
        ( ( \issue reason why ->
                first
                    (\failure -> failure {fixes = pure "state chief close-issue --help"})
                    ( do
                        ref <-
                            parsedOr
                                ("issue " <> issue)
                                "an issue is <owner>/<name>#<number>"
                                (parseIssueRef issue)
                        because <- reason
                        words' <- parsedOr ("--why " <> why) "one line, not blank" (parseNonBlank why)
                        CloseIssue
                            <$> parsedOr
                                ("--duplicate-of the issue itself, " <> issue)
                                "a duplicate names another issue"
                                (closing ref because words')
                    )
          )
            <$> textArgument "<owner/name>#<number>"
            <*> ( ( \raw ->
                        Targetless
                            <$> parsedOr
                                ("--reason " <> raw)
                                ("one of " <> choices targetlessName)
                                (parseByName targetlessName raw)
                  )
                    <$> textOption "reason" (choices targetlessName) "why GitHub records it closed"
                    <|> ( \raw ->
                            DuplicateOf
                                <$> parsedOr
                                    ("--duplicate-of " <> raw)
                                    "an issue's number, from 1"
                                    (parsePositive raw)
                        )
                        <$> textOption
                            "duplicate-of"
                            "<number>"
                            "the issue of the same repository it repeats"
                )
            <*> textOption "why" "<one line>" "the public line's words, after its AI disclosure"
        )

chiefArchive :: Verb
chiefArchive =
    sub
        "archive"
        ( "Whether the session that leads a run may end, read only: exit 0 prints it as JSON, exit 2 says what is open. With --ended and --session, once that session is gone: log its end and unlock its worktrees. With --dead alone: close every run whose session is gone and that is quiet for "
            <> Text.unpack graceText
            <> ", and say what each leaves"
        )
        ( Optparse.flag'
            (Right ArchiveDead)
            (Optparse.long "dead" <> Optparse.help "close every dead run")
            <|> ( \run ended ->
                    ArchiveRun
                        <$> runId run
                        <*> sequenceA ended
                )
                <$> textArgument "<run>"
                <*> optional
                    ( ( \how session ->
                            Ended
                                <$> named "--ended" (parseByName endingName) how
                                <*> sessionIdOf session
                      )
                        <$> textOption
                            "ended"
                            (choices endingName)
                            "how the session ended: gone before, interrupted or terminated"
                        <*> textOption "session" "<id>" "the session that ended"
                    )
        )

chiefRoadmap :: Verb
chiefRoadmap =
    sub
        "roadmap"
        "Open the draft pull request of an item of chief's roadmap, or log in chief's run what became of the item"
        ( Optparse.hsubparser
            (itemDraft <> itemPark <> itemRetry <> itemLeaveOpen <> itemDeploy)
        )

itemDraft :: Verb
itemDraft =
    sub
        "draft"
        "Open the item's empty draft pull request and set it on the item: run again, it makes only what is missing"
        ( (\item repo -> DraftItem item <$> repoOf repo)
            <$> textArgument "<item>"
            <*> textOption "repo" "<owner/name>" "the GitHub repo the item is built in"
        )

itemPark :: Verb
itemPark =
    sub "park" "The item waits: for a step of the user, or as it failed" . onItem $
        fmap (Roadmap.Parks . Roadmap.NeedsUser)
            . itemWords "--needs-user" parseNonBlank
            <$> textOption "needs-user" "<step>" "what the user has to do"
            <|> fmap (Roadmap.Parks . Roadmap.Failed) . itemWords "--failed" parseNonBlank
                <$> textOption "failed" "<why>" "why its work failed"

itemRetry :: Verb
itemRetry =
    sub "retry" "A parked item goes on" . onItem $
        fmap (Roadmap.Releases . Roadmap.UserDid) . itemWords "--user-did" parseVerbatim
            <$> textOption "user-did" "<words>" "the user's own words that their step is done"
            <|> fmap (Roadmap.Releases . Roadmap.Changed) . itemWords "--changed" parseNonBlank
                <$> textOption "changed" "<what>" "what changed since it failed"

itemLeaveOpen :: Verb
itemLeaveOpen =
    sub
        "leave-open"
        "Its finished pull request stays open, at the head the watch saw last"
        . onItem
        $ fmap Roadmap.LeavesOpen . itemWords "<why>" parseNonBlank
            <$> textArgument "<why>"

itemDeploy :: Verb
itemDeploy =
    sub "deploy" "A deploy of the merged item was asked for, or is live" . onItem $
        ( \raw ->
            parsedOr
                ("deploy " <> raw)
                ("it is one of " <> choices Roadmap.deployStepText)
                (Roadmap.Deploys <$> parseByNameAnyCase Roadmap.deployStepText raw)
        )
            <$> textArgument (choices Roadmap.deployStepText)

onItem ::
    Optparse.Parser (Either Failure Roadmap.ChiefAct) ->
    Optparse.Parser (Either Failure ChiefStep)
onItem act = fmap . ActOnItem <$> textArgument "<item>" <*> act

itemWords :: Text -> (Text -> Maybe a) -> Text -> Either Failure a
itemWords flag parse = parsedOr flag "its text is not blank" . parse

mergeFooter :: [Text]
mergeFooter =
    [ "It also takes the PR of a live roadmap item that no run holds."
    , "With no approver file on this machine, GitHub alone decides: it takes a PR that reads as ready, which nobody approved on GitHub. Run it on the user's word."
    , "Exit 0: GitHub reads merged. It prints the words the approver wrote at the approval or later, `merged <url> <head>`."
    , "Exit 2: nothing was merged, and it says why. When the head changed since the approval, it names a file with the change: read it, then merge with --judged."
    , "Exit 1 with `it is not merged`: run it once more. If it is still not merged, show the user. Any other exit 1 is an outage, safe to run again: it reads where the PR stands first."
    ]

openFooter :: [Text]
openFooter =
    rowsFooter Open.help
        <> [ "An absent value is \\N, a count of 0 has no line."
           , "The rows end with a `fix:` line for each thing to do about an error or no_repo row."
           , "A repository you did not name and GitHub does not show has no row: chief watch tells of its PR that "
                <> kindText Kind.PrMissing
                <> "."
           , "Exit 0: all was read. Exit 1: the error rows say what was not. Exit 2: this session is not chief, or a repository's name is malformed."
           ]

actsFooter :: [Text]
actsFooter =
    rowsFooter Acts.help
        <> ["No line: chief did nothing yet. Exit 2: this session is not chief."]

watchFooter :: [Text]
watchFooter =
    "What is open, and what to do about it:"
        : map ("- " <>) Inbox.help
            <> [ "An item is printed again by each watch until chief acted on it. After "
                    <> tshow printsForChief
                    <> " prints it is for the user."
               , "A question shows within 30 seconds. What GitHub tells shows once two reads "
                    <> spanText pollGap
                    <> " apart agree."
               , "It waits without an end. While GitHub gives no answer it goes on with the rest."
               , "Exit 1, `watch: error`: it could not read, and says why. Exit 2, `watch: not chief`: this session leads the fleet run no more."
               ]

rowsFooter :: [Text] -> [Text]
rowsFooter kinds =
    "One line per row, tab-separated, no header. The first cell is the row's kind, the rest its columns:"
        : map ("- " <>) kinds

-- | How the wrapper that ended a session names it.
endingName :: Ending -> Text
endingName = \case
    WasGone -> "gone"
    EndedByInterrupt -> "interrupted"
    EndedByTerm -> "terminated"
