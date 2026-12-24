{- | What a wake of @state chief watch@ prints: all chief needs to act on each
item, one block per item, in the order they come.
-}
module State.Cli.Render.Inbox (wake, help, handleText) where

import Data.Either (isRight)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import State.Cli.Render.Snapshot (stateDetail, stateName, whyText)
import State.FlowName (FlowName (ArchitectFlow), flowKind, flowText)
import State.Protocol.Inbox (
    Item (..),
    Kind,
    Presence (NotSeen),
    Showing (..),
    Silence (..),
    Todo (..),
    actOf,
    kindText,
    rootIn,
    todoText,
 )
import State.Protocol.LiveSessions (Activity (..))
import State.Protocol.Open (Agent (..))
import State.Protocol.ProvenAnswer (provable)
import State.Protocol.Snapshot (PullRow (..))
import State.Protocol.Waiting (
    Ending (EndStopped),
    Lead (..),
    OpenQuestion (..),
    OverRun (..),
    Relayed (..),
    Root (..),
    codeText,
    questionCode,
 )
import State.Run.Ask (Question (..), kindName, oneLineText, qidText)
import State.Run.Ask qualified as Ask (Kind (Confirm))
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
                [ ("item " <> handleText key) : map (("  " <>) . oneLine) (factsOf item)
                | (key, item) <- NonEmpty.toList showing.items
                ]
  where
    -- A text an agent or GitHub wrote must not read as a line of its own.
    oneLine = Text.unwords . Text.words

{- | The act, with its whole command where there is one. This is the one place
that names commands: each must exist, and the kernel must take it for that item.
-}
actText :: Showing -> Text
actText showing = case showing.todo of
    AnswerOrShow -> case item of
        QuestionItem open
            | not (mayProve open.question.kind) -> show'
            | otherwise -> onProof (answer open)
        _ -> onProof tell
    ShowUser -> case item of
        -- Chief may archive no other stopped run, and only the user reopens one.
        OverItem over _ _
            | over.ending == EndStopped
            , over.root.flow == ArchitectFlow ->
                show' <> ", or close it: " <> archive
        _ -> show'
    TellAgain -> todoText TellAgain <> ": " <> tell
    Revive
        | any (isLed . (.flow)) (rootIn item) -> todoText Revive <> ": " <> revive
        | otherwise -> show'
    ArchiveDead -> todoText ArchiveDead
    SolveAndTell -> "solve it, then tell the agent: " <> tell <> ", or " <> show'
    Archive -> todoText Archive <> ": " <> archive
    TellAgent -> case item of
        PullItem row NotSeen -> withoutSession row
        SlowCheck row NotSeen -> withoutSession row
        _ -> "tell the agent: " <> tell
    TellToAsk -> "tell it to ask the user with `state ask`: " <> tell
    FindCause -> "find the cause, then send one message on how to go on: " <> tell
    MayStop
        -- The one flow whose run chief may archive while it goes on.
        | any ((== ArchitectFlow) . (.flow)) (rootIn item) ->
            "find the cause and send one message on how to go on: "
                <> tell
                <> ", or stop and archive it: "
                <> archive
        | otherwise ->
            "find the cause and send one message on how to go on: "
                <> tell
                <> ", or stop it: `chief archive` takes no run that goes on, so ask the user to end its session, then "
                <> seen
                <> ". Once it is quiet for 24 h, chief archive --dead closes its run"
    StartFix ->
        "tell the agent that broke it: " <> tell <> ", or start a fix, then " <> seen
    Merge -> case item of
        PullItem row _ -> todoText Merge <> ": chief merge " <> urlText row.url
        _ -> todoText Merge
    LeaveAlone -> todoText LeaveAlone
  where
    (key, item) = NonEmpty.head showing.items
    run = maybe "<run>" (runIdText . (.run)) (rootIn item)
    seen =
        Text.unwords
            ("chief seen" : map (handleText . fst) (NonEmpty.toList showing.items))
    show' = "show the user, then " <> seen
    tell = "chief tell " <> run <> " --item " <> handleText key <> " \"<text>\""
    revive = "chief start revive " <> run
    archive = "chief archive " <> run
    onProof act = "if it is small and you have proof: " <> act <> ", else " <> show'
    answer open =
        "chief answer \""
            <> codeText (questionCode open.root open.question.qid)
            <> " <option>\" --quote \"<line>\""
    -- A plan's confirm may rest on a permission. Whether this is one, the item does not say.
    mayProve kind = provable kind || kind == Ask.Confirm
    -- A revive takes no run that is over, and a round no PR of a run that goes on.
    withoutSession row = case row.ending of
        Nothing -> "its session is gone, revive it: " <> revive
        Just _ ->
            "its run is over and its session is gone, start a round: chief start round --pr "
                <> urlText row.url
                <> " (chief start round --help lists its other flags)"
    isLed = isRight . flowKind

-- | What chief types to name an item.
handleText :: ItemKey -> Text
handleText (ItemKey (Digest key)) = key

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
    QuietItem root silence progress _ ->
        ofRoot root <> ["last progress: " <> timeText progress] <> case silence of
            NoPlanQuestion -> ["step: its plan waits for a confirm, and it asked no question"]
            Still -> []
            StillSixHours -> []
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
