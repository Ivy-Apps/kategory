{- | What a wake of @state chief watch@ prints: all chief needs to act on each
item, one block per item, in the order they come.
-}
module State.Cli.Render.Inbox (wake, help, handleText, answerMessage) where

import Data.Char (isControl)
import Data.Foldable (find)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import State.Artifact (AbsPath, Sha256, pathText, sha256Text)
import State.Cli.Render.PullState (pullStateText, whyText)
import State.FlowName (flowText)
import State.Protocol.Inbox (
    Answerer (..),
    Item (..),
    Kind,
    MayRevive (..),
    Presence (..),
    Showing (..),
    Todo (..),
    actOf,
    kindOf,
    kindText,
    rootIn,
    todoText,
 )
import State.Protocol.LiveSessions (Activity (..))
import State.Protocol.Open (Agent (..))
import State.Protocol.Record (itemFlag, reviveForm, tellForm, tellLine)
import State.Protocol.Record qualified as Record
import State.Protocol.Snapshot (PullRow (..))
import State.Protocol.Waiting (
    Ending (..),
    Lead (..),
    OpenQuestion (..),
    OverRun (..),
    Relayed (..),
    Root (..),
    codeText,
    questionCode,
 )
import State.Run.Ask (QId, Question (..), kindName, oneLineText, qidText)
import State.Run.ChiefEvent (ItemKey (..), PlanFile (..))
import State.Run.Codec (stopText)
import State.Run.Event (SessionId (..))
import State.Run.Id (Digest (..), runIdText)
import State.Show (onOneLine, timeText)
import State.Step.Artifact (repoText, shaText, urlText)

{- | With the plans of 'State.Protocol.Inbox.plansIn' as read just now: one that
is not among them could not be read.
-}
wake :: [PlanFile] -> [Showing] -> Text
wake plans = Text.intercalate "\n" . map (block plans)

-- | The kinds that wake chief, each with what to do.
help :: [Text]
help =
    [ kindText kind <> ": " <> todoText (actOf kind)
    | kind <- [minBound .. maxBound :: Kind]
    , actOf kind /= LeaveAlone
    ]

block :: [PlanFile] -> Showing -> Text
block plans showing =
    Text.unlines $
        ( kindText (kindOf (snd (NonEmpty.head showing.items)))
            <> ": "
            <> actText plans showing
        )
            : concat
                [ ("item " <> handleText key)
                    : map (("  " <>) . oneLine) (factsOf plans item)
                | (key, item) <- NonEmpty.toList showing.items
                ]
  where
    -- A text an agent or GitHub wrote must not read as a line of its own, or drive the terminal.
    oneLine = onOneLine . Text.map (\c -> if isControl c then ' ' else c)

{- | The act, with its whole command where there is one. Of the facts only a quiet
agent's names one more. Each must exist, and the kernel must take it for that item.
-}
actText :: [PlanFile] -> Showing -> Text
actText plans showing = case showing.todo of
    AnswerOrShow -> case offer.onProof of
        Just answer -> "if it is small and you have proof: " <> answer <> ", else " <> show'
        Nothing -> show'
    ShowUser -> show'
    TellAgain -> todoText TellAgain <> ": " <> offer.tell
    Revive -> fromMaybe show' offer.revive
    ArchiveDead -> todoText ArchiveDead
    SolveAndTell -> "solve it, then tell the agent: " <> offer.tell <> ", or " <> show'
    Archive -> fromMaybe show' offer.archive
    TellAgent -> fromMaybe show' offer.goOn
    TellToAsk -> todoText TellToAsk <> ": " <> offer.tell
    FindCause -> findCause
    MayStop -> case offer.archive of
        -- Of the runs that go on, chief may archive an architect's alone.
        Just archive -> findCause <> ", or stop and archive it: " <> archive
        Nothing ->
            findCause
                <> ", or to stop it, "
                <> offer.tellToStop
    StartFix ->
        "tell the agent that broke it: "
            <> offer.tell
            <> ", or start a fix, then "
            <> seen
    Merge -> fromMaybe show' offer.merge
    LeaveAlone -> todoText LeaveAlone
  where
    offer = uncurry (offerOf plans) (NonEmpty.head showing.items)
    seen =
        Text.unwords
            ("chief seen" : map (handleText . fst) (NonEmpty.toList showing.items))
    show' =
        "show the user, then "
            <> seen
            <> foldMap (", or on their word " <>) offer.onWord
    findCause = todoText FindCause <> ": " <> offer.tell

-- | The commands the kernel takes for an item.
data Offer = Offer
    { tell :: Text
    , tellToStop :: Text
    , onProof :: Maybe Text
    -- ^ Chief's own answer.
    , goOn :: Maybe Text
    -- ^ What brings a PR on: a message, a revive or a round.
    , revive :: Maybe Text
    , onWord :: Maybe Text
    -- ^ What chief may do once the user said so.
    , archive :: Maybe Text
    , merge :: Maybe Text
    }

offerOf :: [PlanFile] -> ItemKey -> Item -> Offer
offerOf plans key item = case item of
    QuestionItem open answerer -> case answerer of
        ChiefOnProof -> plain {onProof = Just (answer open.question.qid)}
        ChiefOnPlan path ->
            plain
                { onProof =
                    ((answer open.question.qid <> " --plan-sha256 ") <>) . sha256Text
                        <$> digestIn plans path
                }
        UserAlone -> plain
    AgentItem {} -> plain
    LostLead _ _ may -> case may of
        OnChiefsWord -> plain {revive = Just revive}
        OnUsersWord -> plain {onWord = Just reviveIt}
        NoRevive -> plain
    OverItem _ _ _ archivable -> plain {archive = archiveIf archivable}
    QuietItem _ _ _ _ _ archivable -> plain {archive = archiveIf archivable}
    PullItem row seen may -> (ofPull row seen may) {merge = Just ("chief merge " <> urlText row.url)}
    SlowCheck row seen may -> ofPull row seen may
    UnmovedItem relayed ->
        plain {tell = tellLine run handle (answerMessage relayed.question.qid)}
    QuietLead _ _ -> plain
    ErroredItem {} -> plain
    MainRed _ _ -> plain
    PrNotFound _ -> plain
    ApproverMissing _ -> plain
    SessionsUnread _ _ -> plain
    GitHubUnread _ _ -> plain
  where
    plain = tellOnly run handle
    run = maybe "<run>" (runIdText . (.run)) (rootIn item)
    handle = Just (handleText key)
    revive = reviveForm run handle
    reviveIt = "revive it: " <> revive
    archiveIf archivable = if archivable then Just ("chief archive " <> run) else Nothing
    -- By the full id: another agent's open question may share its code.
    answer qid = "chief answer '" <> qidText qid <> " <option>' --quote '<line>'"
    -- A run that is over takes no more work, whether its session lives or not.
    ofPull row seen may = case (row.ending, seen, may) of
        (Just EndFinished, _, _) ->
            plain
                { goOn =
                    Just
                        ( "its run is done, start a round: chief start round --pr "
                            <> urlText row.url
                            <> foldMap itemFlag handle
                            <> " (chief start round --help lists its other flags)"
                        )
                }
        (Just (EndStopped _), _, _) -> plain
        (Nothing, NotSeen, OnChiefsWord) ->
            plain {goOn = Just ("its session is gone, revive it: " <> revive)}
        (Nothing, NotSeen, OnUsersWord) -> plain {onWord = Just reviveIt}
        (Nothing, NotSeen, NoRevive) -> plain
        (Nothing, Unsure, _) -> told
        (Nothing, AtWork, _) -> told
        (Nothing, Idle _, _) -> told
    told = plain {goOn = Just plain.tell}

-- | The offer every item has: to tell the agent of this run, about the item of this handle.
tellOnly :: Text -> Maybe Text -> Offer
tellOnly run handle =
    Offer
        { tell = tellForm run handle
        , tellToStop = Record.tellToStop run handle
        , onProof = Nothing
        , goOn = Nothing
        , revive = Nothing
        , onWord = Nothing
        , archive = Nothing
        , merge = Nothing
        }

-- | What chief sends the agent whose question was answered. Other wordings were ignored in tests.
answerMessage :: QId -> Text
answerMessage qid =
    "Your question "
        <> qidText qid
        <> " is answered through chief, the session the user runs agents with. The answer is recorded in your run. Run state show, act on it, then state next."

-- | What chief types to name an item.
handleText :: ItemKey -> Text
handleText (ItemKey (Digest key)) = key

-- | The digest of the plan at this path: none if it could not be read.
digestIn :: [PlanFile] -> AbsPath -> Maybe Sha256
digestIn plans path = (.sha256) <$> find ((== path) . (.path)) plans

factsOf :: [PlanFile] -> Item -> [Text]
factsOf plans = \case
    QuestionItem open answerer ->
        questionOf open.root open.lead open.question
            <> ["asked: " <> timeText open.askedAt]
            <> case answerer of
                ChiefOnProof -> []
                ChiefOnPlan path -> planAt path
                UserAlone -> []
    AgentItem root agent _ ->
        ofRoot root <> ofSession (Just agent.session) <> case agent.activity of
            Asking text -> ["asks: " <> text]
            AtDialog text -> ["dialog: " <> text]
            Resting -> []
            Working _ -> []
    UnmovedItem answer ->
        questionOf answer.root answer.lead answer.question
            <> ["answered: " <> timeText answer.decidedAt]
    LostLead root _ _ -> ofRoot root
    QuietLead root _ -> ofRoot root
    OverItem over _ _ _ ->
        map (question over.root) over.asks
            <> ofRoot over.root
            <> ofSession over.session
            <> case over.ending of
                EndFinished -> []
                EndStopped stop -> ["stopped: " <> stopText stop]
    ErroredItem root _ _ detail -> ofRoot root <> ["error: " <> detail]
    QuietItem root (SessionId session) _ progress _ _ ->
        ofRoot root
            <> [ "last progress: " <> timeText progress
               , "last text: chief sessions last-text " <> session
               ]
    PullItem row _ _ -> pull row
    SlowCheck row _ _ -> pull row
    MainRed repo head' -> ["repo: " <> repoText repo, "head: " <> shaText head']
    PrNotFound url -> ["pr: " <> urlText url]
    ApproverMissing why -> ["why: " <> whyText why]
    SessionsUnread _ why -> ["why: " <> why]
    GitHubUnread _ why -> ["why: " <> why]
  where
    questionOf root lead asked =
        question root asked : ofRoot root <> ofSession ((.session) <$> lead)
    planAt path = planFacts path (digestIn plans path)

question :: Root -> Question -> Text
question root asked =
    "question "
        <> codeText (questionCode root asked.qid)
        <> " ("
        <> qidText asked.qid
        <> ", "
        <> kindName asked.kind
        <> "): "
        <> oneLineText asked.text

-- | A plan and the digest of its text, none when it could not be read.
planFacts :: AbsPath -> Maybe Sha256 -> [Text]
planFacts path = \case
    Just digest -> [plan, "plan sha256: " <> sha256Text digest]
    Nothing -> [plan <> " (it cannot be read)"]
  where
    plan = "plan: " <> pathText path

pull :: PullRow -> [Text]
pull row =
    [ "pr: " <> urlText row.url
    , "state: " <> pullStateText row.state
    , "head: " <> shaText row.head
    ]
        <> ofRoot row.root
        <> ofSession row.session

ofRoot :: Root -> [Text]
ofRoot root =
    [ "run: "
        <> runIdText root.run
        <> " "
        <> flowText root.flow
        <> foldMap ((" " <>) . repoText) root.repo
    ]

ofSession :: Maybe SessionId -> [Text]
ofSession = foldMap (\(SessionId session) -> ["session: " <> session])
