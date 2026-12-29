-- | Why chief starts, revives or logs no agent.
module Processes.Chief.View.StartRefusal (
    startRefused,
    adminRefused,
    newRefused,
    roundRefused,
    promptTooLong,
    launchedItself,
    launchedOtherwise,
    roundHelp,
    reviveHelp,
    reviveOnceDead,
    revivedText,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Event (AgentLaunch (..))
import Processes.Chief.Logic.ChiefAdmin qualified as ChiefAdmin
import Processes.Chief.Logic.ChiefStart qualified as ChiefStart
import Processes.Chief.View.GitRefusal (gitCommandIn)
import Run.Commands (reviveForm)
import Shared.Console (Exit (..), Failure (..))
import Shared.FixLine (commented)
import Shared.FixLine qualified as FixLine
import Shared.Stored.Artifact (AbsPath, pathText)
import Shared.Stored.Id (
    RunId,
    SessionId (..),
    eventRefText,
    runIdText,
    sessionText,
 )
import Shared.Stored.StepArtifact (
    Branch (..),
    nonBlankText,
    shellWord,
    urlText,
 )
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.StepArtifact qualified as Event (Url (..))
import Shared.Stored.Words (tshow)

-- | A launch that names chief's own session as the launched agent's.
launchedItself :: AgentLaunch -> Failure
launchedItself launch =
    Failure
        BadInput
        ("session " <> sessionText launch.session)
        "it is this session, chief's own, not the launched agent's"
        ( pure
            ( Text.unwords
                [ "state chief launched"
                , "--repo " <> Artifact.repoText launch.repo
                , "--worktree " <> shellWord (pathText launch.worktree)
                , "--branch " <> shellWord (Artifact.branchText launch.branch)
                , "--title " <> shellWord (nonBlankText launch.title)
                , "--session " <> FixLine.slot FixLine.IdSlot
                ]
                `commented` "the launched agent's session id"
            )
        )

-- | A launch of a session the run already logged with another repo, worktree, branch or title.
launchedOtherwise :: RunId -> SessionId -> Failure
launchedOtherwise run session =
    Failure
        BadInput
        ("session " <> sessionText session)
        ("run " <> runIdText run <> " logged its launch with other facts")
        ( pure
            ( ("state dump " <> runIdText run)
                `commented` "its launched line: repeat those facts, or name the session launched now"
            )
        )

roundHelp :: Text
roundHelp = "chief start round --help"

reviveHelp :: Text
reviveHelp = "chief start revive --help"

-- | The run as a refusal of its revival names it.
revivedText :: RunId -> Text
revivedText run = "run " <> runIdText run

-- | The fix for a run whose session may live.
reviveOnceDead :: RunId -> Text
reviveOnceDead run = reviveForm (runIdText run) Nothing `commented` "when its session is dead"

roundRefused :: Text -> Event.Url -> ChiefStart.RoundRefusal -> Failure
roundRefused asking pr = \case
    ChiefStart.PrElsewhere repo ->
        onPr
            ( "--repo is of "
                <> Artifact.repoText repo
                <> ": name a directory of the PR's repository"
            )
    ChiefStart.NoSuchPr -> onPr "GitHub shows no such PR"
    ChiefStart.PrIsClosed -> onPr "it is closed: a round needs an open PR"
    ChiefStart.PrIsMerged -> onPr "it is merged: a round needs an open PR"
    ChiefStart.HeadElsewhere at ->
        onPr
            ( "its head is in "
                <> maybe "a repository that is gone" Artifact.repoText at
                <> ": a round needs it in the PR's own repository"
            )
    ChiefStart.HeldByRun run ->
        heldBy
            run
            ("run " <> runIdText run <> " has it and is not over: message its session")
    ChiefStart.MaybeHeldBy run child ->
        heldBy
            run
            ( "run "
                <> runIdText run
                <> " is not over, and its child run "
                <> runIdText child
                <> ", which may have it, does not read: message its session"
            )
    ChiefStart.InMain at ->
        onPr
            ( "its head is checked out in the main checkout "
                <> pathText at
                <> ": switch that to another branch"
            )
    ChiefStart.HeadMissing -> onPr "its head branch is neither here nor on origin"
    ChiefStart.PlaceTaken ->
        onPr
            "something else is at the path of its worktree, or git records one there: remove it"
  where
    onPr = startRefused asking ("--pr " <> urlText pr)
    heldBy run why =
        (onPr why)
            { fixes =
                pure (reviveOnceDead run)
            }

adminRefused :: ChiefAdmin.Refusal -> Failure
adminRefused = \case
    ChiefAdmin.NotInForce order ->
        Failure
            BadInput
            ("--order " <> eventRefText order)
            "no instruction in force has this seq: name the user's line that asks for the session"
            ( pure
                ( "state record instructed permission '<the user's words that ask for it>'"
                    `commented` "only once the user said them: then --order its seq"
                )
            )
    ChiefAdmin.TooLong tooLong ->
        startRefused
            "state chief admin --help"
            "the prompt"
            ( overLimit tooLong
                <> ": shorten it, or log the user's line that asks for the session alone"
            )

newRefused ::
    Text -> AbsPath -> Branch -> AbsPath -> ChiefStart.NewRefusal -> Failure
newRefused asking dir branch path = \case
    ChiefStart.BranchTaken -> onBranch "it exists, here or on origin: name a new one"
    ChiefStart.BranchHeld holder ->
        onBranch
            ("it exists, in the worktree " <> pathText holder <> ": name a new one")
    ChiefStart.PathTaken ->
        onPath
            "something is there already, or git records a worktree there: name another branch"
    ChiefStart.RunStartedThere run ->
        onPath ("run " <> runIdText run <> " started there: name another branch")
    ChiefStart.MaybeStartedThere session ->
        onPath
            ( "a run of session "
                <> sessionText session
                <> ", launched there, does not read: upgrade state, or name another branch"
            )
    ChiefStart.NotAtBase base ->
        ( onPath
            ( "an earlier start left it, not at the tip of origin's "
                <> Artifact.branchText base
                <> ": name another branch, or remove it"
            )
        )
            { fixes =
                -- No @--force@ and no @-D@: git then says so where it holds work.
                pure
                    ( Text.intercalate
                        " && "
                        [ gitCommandIn dir ("worktree unlock " <> shellWord (pathText path))
                        , gitCommandIn dir ("worktree remove " <> shellWord (pathText path))
                        , gitCommandIn dir ("branch -d " <> shellWord (Artifact.branchText branch))
                        ]
                    )
            }
  where
    onBranch = startRefused asking ("--branch " <> Artifact.branchText branch)
    onPath = startRefused asking ("worktree " <> pathText path)

promptTooLong :: Text -> ChiefStart.PromptTooLong -> Failure
promptTooLong asking tooLong =
    startRefused
        asking
        "--goal"
        (overLimit tooLong <> ": shorten it and put the rest in the brief")

overLimit :: ChiefStart.PromptTooLong -> Text
overLimit (ChiefStart.PromptTooLong size) =
    "the prompt would be "
        <> tshow size
        <> " bytes, over "
        <> tshow ChiefStart.maxPromptBytes

-- | A refusal whose fix is this command's help.
startRefused :: Text -> Text -> Text -> Failure
startRefused asking what why = Failure BadInput what why (pure asking)
