{- | What @state chief open@ prints: one line per row, its first cell the row's
kind, as "State.Cli.Render.Waiting" prints. An error, and no repository to ask
about, come with a line that says what to do.
-}
module State.Cli.Render.Open (
    row,
    fixes,
    help,
) where

import Control.Monad ((<=<))
import Data.Foldable (toList)
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import State.Category.Step (stateNameText)
import State.Cli.Render.Waiting (
    Column (..),
    cellsOf,
    described,
    dueText,
    endingText,
    namingColumns,
    of',
    rootColumns,
    sessionColumn,
 )
import State.FlowName (flowText)
import State.Protocol.LiveSessions (Activity (..))
import State.Protocol.Open (
    Agent (..),
    AgentRun (..),
    Fault (..),
    Row (..),
    Step (..),
 )
import State.Protocol.Pull (Outcome (..))
import State.Protocol.Pull.OpenPrs (NoPrs (..), OpenPr (..))
import State.Protocol.Waiting (
    Lead (..),
    OpenQuestion (..),
    Relayed (..),
    Root (..),
 )
import State.Run.Ask (Question (..), kindName, oneLineText, qidText)
import State.Run.Id (RunId, runIdText)
import State.Show (tshow)
import State.Step.Artifact (Repo, prUrl, repoText, urlText)

-- | A line's cells.
row :: Row -> [Maybe Text]
row = \case
    QuestionRow open -> Just (dueText open.due) : cellsOf questionColumns open
    UnmovedRow relayed -> Just unmovedKind : cellsOf unmovedColumns relayed
    AgentRow agent -> Just agentKind : cellsOf agentColumns agent
    DeadRow closable young -> Just deadKind : cellsOf deadColumns (closable, young)
    PrRow pr run -> Just prKind : cellsOf prColumns (pr, run)
    DependabotRow repo numbers -> Just dependabotKind : cellsOf dependabotColumns (repo, toList numbers)
    MoreRow repo count -> Just moreKind : cellsOf moreColumns (repo, count)
    NoRepoRow -> [Just noRepoKind]
    ErrorRow fault -> Just errorKind : cellsOf errorColumns fault

-- | What to do about these rows, each thing once.
fixes :: [Row] -> [Text]
fixes = nub . concatMap fix
  where
    fix = \case
        NoRepoRow -> ["name the repositories: chief open <owner/name>..."]
        ErrorRow (SessionsFault _) ->
            ["run chief open again; if a session still cannot be read, end it"]
        ErrorRow (GitHubFault _) -> [later]
        ErrorRow (RepoFault _ (Unread _)) -> [later]
        ErrorRow (RepoFault repo RepoNotShown) ->
            [ "check the name "
                <> repoText repo
                <> ", and that this GitHub account may read it"
            ]
        QuestionRow _ -> []
        UnmovedRow _ -> []
        AgentRow _ -> []
        DeadRow _ _ -> []
        PrRow _ _ -> []
        DependabotRow _ _ -> []
        MoreRow _ _ -> []
    later = "run chief open again once GitHub answers"

-- | Each kind of line: its columns in order, and what it says.
help :: [Text]
help =
    [ described (map dueText [minBound ..]) questionColumns
        <> " A code is the first letter of the repo's name, X with none known, and the question's number. The run goes on without a parked one's answer."
    , described [unmovedKind] unmovedColumns
        <> " An answer given through chief. The run logged no work of its own since."
    , described [agentKind] agentColumns
        <> " Each session that runs, but chief's own. The step is finished or stopped for a run over, unreadable for one this `state` cannot read."
    , described [deadKind] deadColumns
        <> " Runs whose session is gone. chief archive --dead closes the first number, the others were at work less than 24 h ago."
    , described [prKind] prColumns <> " An open PR. The run is the one that holds it."
    , described [dependabotKind] dependabotColumns <> " Dependabot's open PRs."
    , described [moreKind] moreColumns <> " How many PRs are open past the newest 50."
    , noRepoKind <> ": no repository was named, and no run handed over a PR."
    , described [errorKind] errorColumns
        <> " What could not be read: agents, prs, or the PRs of one repo. The other rows hold."
    ]

questionColumns :: [Column OpenQuestion]
questionColumns =
    map (of' (\open -> (open.root, open.question.qid))) namingColumns
        <> [Column "question kind" (Just . kindName . (.question.kind))]
        <> map (of' (.root)) rootColumns
        <> [ of' (fmap (.session) . (.lead)) sessionColumn
           , Column "text" (Just . oneLineText . (.question.text))
           ]

unmovedColumns :: [Column Relayed]
unmovedColumns =
    [ Column "question id" (Just . qidText . (.question.qid))
    , Column "run" (Just . runIdText . (.root.run))
    , of' (fmap (.session) . (.lead)) sessionColumn
    ]

agentColumns :: [Column Agent]
agentColumns =
    map (of' (.run)) agentRunColumns
        <> [ Column "doing" (Just . activityText . (.activity))
           , of' (Just . (.session)) sessionColumn
           , Column "title" (.title)
           ]

agentRunColumns :: [Column AgentRun]
agentRunColumns =
    [ Column "run" $ \case
        NoRun -> Nothing
        UnreadableRun run -> Just (runIdText run)
        InRun root _ -> Just (runIdText root.run)
    , Column "flow" (fmap (flowText . (.flow)) . rootRead)
    , Column "repo" (fmap repoText . ((.repo) <=< rootRead))
    , Column "step" stepText
    ]
  where
    rootRead = \case
        InRun root _ -> Just root
        UnreadableRun _ -> Nothing
        NoRun -> Nothing
    stepText = \case
        NoRun -> Nothing
        UnreadableRun _ -> Just "unreadable"
        InRun _ (AtStep step) -> Just (stateNameText step)
        InRun _ (Ended ending) -> Just (endingText ending)

deadColumns :: [Column (Natural, Natural)]
deadColumns =
    [ Column "to close" (Just . tshow . fst)
    , Column "too young" (Just . tshow . snd)
    ]

prColumns :: [Column (OpenPr, Maybe RunId)]
prColumns =
    [ Column "url" (Just . urlText . prUrl . (.address) . fst)
    , Column
        "draft or ready"
        (\(pr, _) -> Just (if pr.draft then "draft" else "ready"))
    , Column "checks" (Just . maybe "none" checksText . (.checks) . fst)
    , Column "run" (fmap runIdText . snd)
    , Column "title" (Just . (.title) . fst)
    ]

dependabotColumns :: [Column (Repo, [Natural])]
dependabotColumns =
    [ Column "repo" (Just . repoText . fst)
    , Column "count" (Just . tshow . length . snd)
    , Column "PR numbers" (Just . Text.intercalate ", " . map tshow . snd)
    ]

moreColumns :: [Column (Repo, Natural)]
moreColumns = [Column "repo" (Just . repoText . fst), Column "count" (Just . tshow . snd)]

errorColumns :: [Column Fault]
errorColumns =
    [Column "part" (Just . fst . faultText), Column "why" (Just . snd . faultText)]

faultText :: Fault -> (Text, Text)
faultText = \case
    SessionsFault why -> ("agents", why)
    GitHubFault why -> ("prs", why)
    RepoFault repo RepoNotShown -> (repoText repo, "GitHub shows this account no such repository")
    RepoFault repo (Unread why) -> (repoText repo, why)

activityText :: Activity -> Text
activityText = \case
    Resting -> "idle"
    Asking line -> "asks: " <> line
    AtDialog reason -> "waits: " <> reason
    Working kind -> kind

checksText :: Outcome -> Text
checksText = \case
    Passed -> "passing"
    Unfinished -> "running"
    Cancelled -> "failing"
    Failed -> "failing"

unmovedKind
    , agentKind
    , deadKind
    , prKind
    , dependabotKind
    , moreKind
    , noRepoKind
    , errorKind ::
        Text
unmovedKind = "unmoved"
agentKind = "agent"
deadKind = "dead"
prKind = "pr"
dependabotKind = "dependabot"
moreKind = "more"
noRepoKind = "no_repo"
errorKind = "error"
