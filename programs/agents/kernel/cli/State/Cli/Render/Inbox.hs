{- | What a wake of @state chief watch@ prints: all chief needs to act on each
item, one block per item, in the order they come.
-}
module State.Cli.Render.Inbox (wake, help) where

import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import State.Cli.Render.Snapshot (stateDetail, stateName, whyText)
import State.FlowName (flowText)
import State.Protocol.Inbox (
    Item (..),
    Kind,
    Showing (..),
    Todo (..),
    actOf,
    kindText,
    todoText,
 )
import State.Protocol.LiveSessions (Activity (..))
import State.Protocol.Open (Agent (..))
import State.Protocol.Snapshot (PullRow (..))
import State.Protocol.Waiting (
    Lead (..),
    OpenQuestion (..),
    OverRun (..),
    Relayed (..),
    Root (..),
    codeText,
    questionCode,
 )
import State.Run.Ask (Question (..), kindName, oneLineText, qidText)
import State.Run.ChiefEvent (ItemKey (..))
import State.Run.Event (SessionId (..))
import State.Run.Id (Digest (..), runIdText)
import State.Show (timeText)
import State.Step.Artifact (repoText, shaText, urlText)

wake :: [Showing] -> Text
wake = Text.intercalate "\n" . map block

-- | The kinds that wake chief, each with what to do.
help :: [Text]
help =
    [ kindText kind <> ": " <> todoText (actOf kind)
    | kind <- [minBound .. maxBound :: Kind]
    , actOf kind /= LeaveAlone
    ]

block :: Showing -> Text
block showing =
    Text.unlines $
        (kindText showing.kind <> ": " <> actText showing)
            : concat
                [ ("item " <> key) : map (("  " <>) . oneLine) (factsOf item)
                | (ItemKey (Digest key), item) <- NonEmpty.toList showing.items
                ]
  where
    -- A text an agent or GitHub wrote must not read as a line of its own.
    oneLine = Text.unwords . Text.words

{- | The act, with its whole command where there is one. This is the one place
that names commands: each must exist.
-}
actText :: Showing -> Text
actText showing = case (showing.todo, NonEmpty.head showing.items) of
    (Merge, (_, PullItem row _)) -> withCommand ("chief merge " <> urlText row.url)
    (Archive, (_, OverItem over _ _)) -> withCommand ("chief archive " <> runIdText over.root.run)
    (ArchiveDead, _) -> withCommand "chief archive --dead"
    (todo, _) -> todoText todo
  where
    withCommand command = case showing.todo of
        ArchiveDead -> command
        todo -> todoText todo <> ": " <> command

factsOf :: Item -> [Text]
factsOf = \case
    QuestionItem open ->
        question open.root open.lead open.question
            <> ["asked: " <> timeText open.askedAt]
    AgentItem root agent ->
        ofRoot root <> ofSession (Just agent.session) <> case agent.activity of
            Asking text -> ["asks: " <> text]
            AtDialog text -> ["dialog: " <> text]
            Resting -> []
            Working _ -> []
    UnmovedItem answer ->
        question answer.root answer.lead answer.question
            <> ["answered: " <> timeText answer.decidedAt]
    LostLead root _ _ -> ofRoot root
    QuietLead root _ -> ofRoot root
    OverItem over _ _ -> ofRoot over.root <> ofSession over.session
    ErroredItem root _ _ detail -> ofRoot root <> ["error: " <> detail]
    PullItem row _ -> pull row
    SlowCheck row _ -> pull row
    MainRed repo head' -> ["repo: " <> repoText repo, "head: " <> shaText head']
    PrNotFound url -> ["pr: " <> urlText url]
    ApproverMissing why -> ["why: " <> whyText why]
    SessionsUnread _ why -> ["why: " <> why]
    GitHubUnread _ why -> ["why: " <> why]
  where
    question root lead asked =
        [ "question "
            <> codeText (questionCode root asked.qid)
            <> " ("
            <> qidText asked.qid
            <> ", "
            <> kindName asked.kind
            <> "): "
            <> oneLineText asked.text
        ]
            <> ofRoot root
            <> ofSession ((.session) <$> lead)
    pull row =
        [ "pr: " <> urlText row.url
        , "state: " <> stateName row.state <> foldMap (": " <>) (stateDetail row.state)
        , "head: " <> shaText row.head
        ]
            <> ofRoot row.root
            <> ofSession row.session
    ofRoot root =
        [ "run: "
            <> runIdText root.run
            <> " "
            <> flowText root.flow
            <> foldMap ((" " <>) . repoText) root.repo
        ]
    ofSession = foldMap (\(SessionId session) -> ["session: " <> session])
