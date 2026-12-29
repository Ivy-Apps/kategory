{- | What a wake of @state chief watch@ prints: all chief needs to act on each
item, one block per item, in the order they come.
-}
module Processes.Chief.View.Inbox (
    wake,
    help,
    handleText,
    answerMessage,
    itemNamed,
    messageText,
) where

import Data.Bifunctor qualified as Bifunctor
import Data.Char (isControl)
import Data.Foldable (toList)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Codec (stopText)
import Facts.Questions.Api (Question (..), kindName)
import Facts.Roadmap.Api (itemIdText)
import Processes.Chief.Data.Derived.LiveSessions (Activity (..))
import Processes.Chief.Data.Stored.Event (
    Address (..),
    Handle (..),
    ItemKey (..),
 )
import Processes.Chief.Logic.Inbox (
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
    mayAnswer,
    rootIn,
    todoText,
 )
import Processes.Chief.Logic.Inbox qualified as Inbox
import Processes.Chief.Logic.Open (Agent (..))
import Processes.Chief.Logic.Snapshot (PullRow (..))
import Processes.Chief.Logic.Waiting (
    Ending (..),
    Lead (..),
    OpenQuestion (..),
    OverRun (..),
    Relayed (..),
    Root (..),
    codeText,
    questionCode,
 )
import Processes.Chief.View.PullState (pullStateText, whyText)
import Processes.RoadmapWatch.Api (Wake (..), WakeReason (ToMergeFirst))
import Run.Commands (itemFlag, reviveForm, tellForm, tellLine)
import Run.Commands qualified as Commands
import Run.Event (Envelope (..))
import Shared.Console (Exit (..), Failure (..))
import Shared.Show (onOneLine)
import Shared.Stored.Artifact (AbsPath, pathText)
import Shared.Stored.FlowName (flowText)
import Shared.Stored.Id (Digest (..), SessionId (..), runIdText)
import Shared.Stored.PlanFile (PlanFile (..))
import Shared.Stored.QId (QId, qidText)
import Shared.Stored.StepArtifact (nonBlankText, repoText, shaText, urlText)
import Shared.Stored.Text (oneLineText)
import Shared.Stored.Words (timeText, tshow)

{- | With the plans of 'Processes.Chief.Logic.Inbox.plansIn' as read just now: one that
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
    AnswerOrShow -> case offer.ownAnswer of
        Just answer -> answer <> ", else " <> show'
        Nothing -> show'
    AnswerInMode -> fromMaybe show' offer.ownAnswer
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
    NextStep -> todoText NextStep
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
    , ownAnswer :: Maybe Text
    -- ^ Chief's own answer, after when it may give one.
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
        ChiefOnProof ->
            plain
                { ownAnswer =
                    Just
                        ( mayAnswer
                            <> ": "
                            <> answer open.question.qid
                        )
                }
        ChiefOnPlan path
            | path `readIn` plans -> onPermission open.question.qid
            | otherwise -> plain
        ChiefOnPermission -> onPermission open.question.qid
        UserAlone -> plain
        ChiefInMode line _ ->
            plain
                { ownAnswer =
                    Just
                        ( "answer it, the autonomous mode is on by your line "
                            <> tshow line
                            <> ": "
                            <> answer open.question.qid
                        )
                }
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
    RoadmapItem {} -> plain
    MainRed _ _ -> plain
    PrNotFound _ -> plain
    ApproverMissing _ -> plain
    SessionsUnread _ _ -> plain
    GitHubUnread _ _ -> plain
  where
    plain = tellOnly run handle
    onPermission qid = plain {ownAnswer = Just ("if a permission covers it: " <> answer qid)}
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
        , tellToStop = Commands.tellToStop run handle
        , ownAnswer = Nothing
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

-- | Whether the plan at this path could be read.
readIn :: AbsPath -> [PlanFile] -> Bool
readIn path = any ((== path) . (.path))

factsOf :: [PlanFile] -> Item -> [Text]
factsOf plans = \case
    QuestionItem open answerer ->
        questionOf open.root open.lead open.question
            <> ["asked: " <> timeText open.askedAt]
            <> case answerer of
                ChiefOnProof -> []
                ChiefOnPlan path -> [planAt path]
                ChiefOnPermission -> []
                UserAlone -> []
                ChiefInMode _ plan -> foldMap (pure . planAt) plan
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
    RoadmapItem due pr next ->
        ["roadmap item: " <> itemIdText due.item]
            <> foldMap (\url -> ["pr: " <> urlText url]) pr
            <> [ "before the merge: read the approver's words on the PR"
               | due.reason == ToMergeFirst
               ]
            <> ["next step: " <> next]
    MainRed repo head' -> ["repo: " <> repoText repo, "head: " <> shaText head']
    PrNotFound url -> ["pr: " <> urlText url]
    ApproverMissing why -> ["why: " <> whyText why]
    SessionsUnread _ why -> ["why: " <> why]
    GitHubUnread _ why -> ["why: " <> why]
  where
    questionOf root lead asked =
        question root asked : ofRoot root <> ofSession ((.session) <$> lead)
    planAt path =
        "plan: "
            <> pathText path
            <> (if path `readIn` plans then "" else " (it cannot be read)")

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

messageText :: Address -> Text -> Text
messageText address text = "address: " <> address.addressText <> "\ntext:\n" <> text <> "\n"

-- | The item this handle names in chief's log, or why it names none.
itemNamed :: [Envelope] -> Handle -> Either Failure ItemKey
itemNamed logged handle@(Handle typed) =
    Bifunctor.first unresolved (Inbox.resolved logged handle)
  where
    unresolved = \case
        Inbox.Unknown known -> refused "chief watch printed no such item" known
        Inbox.Ambiguous meant -> refused "it is the start of several items" (toList meant)
    refused why known =
        Failure
            BadInput
            ("item " <> onOneLine (nonBlankText typed))
            (why <> ", so nothing was logged")
            ( pure
                ( if null known
                    then "chief watch"
                    else "one of " <> Text.intercalate ", " (map handleText known)
                )
            )
