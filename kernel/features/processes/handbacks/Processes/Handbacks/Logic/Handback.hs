{- | A worker's hand-back on the wire (#360): a token on line 1, then the
trailer lines the kernel reads anywhere below it, or on a line 1 with no
token; other lines are prose.
'parseHandback' and 'renderHandback' are the two directions of the one
format, and 'typeHandback' turns a parsed hand-back into what the run records.
-}
module Processes.Handbacks.Logic.Handback (
    Handback (..),
    Token (..),
    Need (..),
    Waiting (..),
    TokenWord (..),
    tokenWordText,
    tokenWords,
    Refusal (..),
    refusalText,
    areaNames,
    parseHandback,
    proseLines,
    tokenPayload,
    lineOneWord,
    LoggedLine (..),
    loggedLines,
    lineEvent,
    UnloggedLine (..),
    unloggedLines,
    parseTouches,
    touchesText,
    renderHandback,
    tokenLine,
    stopLine,
    Typed (..),
    typeHandback,
    stepArea,
    handbackEnding,
    handbackWord,
    typeDirectHandback,
    childGone,
    childOver,
    handoverHandback,
    stepHere,
    awaitedStep,
) where

import Control.Applicative ((<|>))
import Control.Monad (mfilter)
import Data.Either (fromRight)
import Data.Foldable (fold, traverse_)
import Data.List (genericLength)
import Data.Map.Strict qualified as Map
import Data.Maybe (
    catMaybes,
    fromMaybe,
    isJust,
    listToMaybe,
    mapMaybe,
    maybeToList,
 )
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Effect (Waiting (..))
import Engine.Graph.Flow (AgentRole (..), ScopePath, roleText)
import Engine.Graph.Graph (
    GroupAt (..),
    Metered (..),
    Node (..),
    OpenGraph (..),
    Place (..),
 )
import Engine.Graph.Step (
    Outcome,
    Sing,
    SomeStep (..),
    StateName (..),
    StepSet,
    stateNameText,
    stepName,
 )
import Engine.Plan.Work (Kind (..))
import Engine.Plan.Work qualified as Work
import Engine.Run.Codec (
    handoverReasonText,
    parseStopLine,
    stopToken,
    stopWire,
    tokenWordText,
    waitingText,
 )
import Engine.Run.DecidedLine (DecidedLine (..), parseDecidedLine)
import Engine.Run.Stored.Child (
    Said (..),
    Stop,
    StopCause (Gave),
    StopReason (Replan),
 )
import Engine.Run.Stored.Decision (DecidedBy (Worker), Decision (Decision))
import Engine.Run.Stored.Event qualified as Event (EngineEvent (..))
import Engine.Run.Stored.Span (SpanEnding (..), TokenWord (..), Told (..))
import Engine.Run.Stored.Weight (Weight (..), rulingPrefix)
import Facts.Delivery.Data.Stored.Step.Ship (Outcome (..))
import Facts.Delivery.Data.Stored.Step.Ship qualified as Ship
import Facts.Gaps.Api (GapEvent (Gapped))
import Facts.Gaps.Data.Stored.Gap (
    Gap,
    GapArea (..),
    GapLine (..),
    GapText,
    lineGap,
    parseGapLine,
 )
import Facts.Planning.Data.Stored.Step.Gather qualified as Gather
import Facts.Planning.Data.Stored.Step.Plan (Outcome (..))
import Facts.Planning.Data.Stored.Step.Plan qualified as Plan
import Facts.Planning.Data.Stored.Step.Ticket qualified as Ticket
import Facts.Questions.Api (QuestionEvent (Asked))
import Facts.Questions.Data.Stored.Asking (Asker (..), Asking (..))
import Facts.Questions.Data.Stored.Question (
    Kind (Stuck),
    Question (..),
    parseKind,
    questionLine,
 )
import Facts.Review.Data.Stored.Step.Review (Outcome (..))
import Facts.Review.Data.Stored.Step.Review qualified as Review
import Facts.Review.Data.Stored.Step.ReviewRun qualified as ReviewRun
import Facts.Workgraph.Api (WorkgraphEvent (HandedBack, SliceMoved, TaskMoved))
import Facts.Workgraph.Data.Stored.Slice (
    Slice (..),
    SliceEnding (..),
    SliceJob (..),
    SliceMove (..),
 )
import Facts.Workgraph.Data.Stored.Step.Build (Outcome (..))
import Facts.Workgraph.Data.Stored.Step.Build qualified as Build
import Facts.Workgraph.Data.Stored.Step.Fan qualified as Fan
import Facts.Workgraph.Data.Stored.TaskState (TaskState (..))
import Facts.Workgraph.Logic.Slice qualified as Slice
import Facts.Workgraph.Logic.Task (TaskWork, childRef, lookupTask, saidPr)
import Facts.Workgraph.Logic.Task qualified as Task
import Numeric.Natural (Natural)
import Processes.Handbacks.Data.Stored.Refusal (Refusal (..))
import Run.Catalog (AnyStep (..), KnownLayer, Layer (..), stepNamed)
import Run.Event (
    Event (OfGap, OfQuestion, OfWorkgraph),
    tookIn,
 )
import Run.Event qualified as Event
import Run.Fold (childFan, forks, returnOf)
import Run.Role (leads)
import Run.State (
    RunState (..),
    ScopedFan (..),
    WorkerNode (OnSlice),
    askedAt,
    fanIn,
 )
import Run.Table (Row (..), Runner (..), Steps, familyOf, row, stepsRunBy)
import Shared.List (lastMaybe)
import Shared.Stored.Fuel (Area, parseByName)
import Shared.Stored.Id (
    AgentId,
    RunId,
    SliceId,
    TaskRef (..),
    parseRunId,
    runIdText,
    sliceIdText,
 )
import Shared.Stored.QId (QId (..), parseQId)
import Shared.Stored.StepArtifact (
    Sha (..),
    Shape (..),
    Task (..),
    areaText,
    nonNone,
    parseNamesOrNone,
    shaText,
 )
import Shared.Stored.Text (
    OneLine,
    Verbatim,
    flattened,
    oneLineText,
    parseOneLine,
 )

data Handback = Handback
    { token :: Maybe Token
    -- ^ 'Nothing' when line 1 is no token: a review-lead's report opens with its table.
    , run :: Maybe RunId
    -- ^ A flow role's own run.
    , reviewedHead :: Maybe Sha
    , simplified :: Maybe Sha
    , touches :: Maybe (Set Area)
    {- ^ 'Nothing' when no @Touches:@ line came: 'typeHandback' reads it as
    every area from an implementer and none from a fixer, the safe default.
    -}
    , brief :: Maybe Natural
    -- ^ The version of its brief an implementer hands back for, its @Brief: v<n>@ line.
    , remaining :: Maybe Text
    {- ^ What an implementer left undone, its @Remaining:@ line as its commit
    has it: a successor takes it on. A line that says none ('nonNone') is
    no line: nothing is left.
    -}
    , important :: [Text]
    -- ^ Every @Ruling IMPORTANT@ line past its mark, in order: the run's rulings the user should see.
    }
    deriving stock (Eq, Show)

data Token
    = Ready OneLine
    | NeedsDecision Need
    | -- | What the sender cannot wait on itself, and its ref: the parent waits.
      Await Waiting OneLine
    | {- | A tasked child's handover, its run named on the @Run:@ line: its
      parent waits on nothing, it resumes the child with a fresh agent
      ('childGone'). Any other run refuses it as 'NotAwaitable'.
      -}
      AwaitHandover Event.HandoverReason
    | Blocked OneLine
    | Failed OneLine
    deriving stock (Eq, Show)

-- | A refusal as the worker reads it.
refusalText :: Refusal -> Text
refusalText = \case
    NoToken -> "line 1 is no token: one of " <> Text.intercalate ", " tokenWords
    NoArea name -> "Touches: names " <> name <> ", not one of " <> areaNames
    NoSimplified _ -> "no Simplified: <sha> line below line 1"
    NotAwaitable what _ ->
        tokenWordText AwaitWord
            <> " "
            <> what
            <> ": only "
            <> Text.intercalate " or " (map waitingText [minBound .. maxBound])
            <> " is awaited"
    Why why -> why

-- | Every area a @Touches:@ line may name, and none.
areaNames :: Text
areaNames = Text.intercalate ", " (map areaText [minBound .. maxBound]) <> " or none"

-- | Every word line 1 may open with, in 'Token''s order.
tokenWords :: [Text]
tokenWords = map tokenWordText [minBound .. maxBound]

data Need
    = -- | Asked already by a flow role's @state ask@, under its id.
      Asks Question
    | StuckOn OneLine
    | PlanWrong OneLine
    | -- | No kind given: the reader triages it.
      Untyped OneLine
    deriving stock (Eq, Show)

parseHandback :: Text -> Either Refusal Handback
parseHandback message = do
    run <- traverse runNamed (trailer RunLine)
    written <- parseToken run first
    reviewedHead <- traverse (sha "Reviewed head:") (trailer ReviewedHeadLine)
    simplified <- traverse (sha "Simplified:") (trailer SimplifiedLine)
    -- A pr-simplifier's sha is its done: one that wrote no token handed back READY.
    token <- case (written, simplified) of
        (Nothing, Just _) -> Just . Ready <$> asOneLine first
        _ -> Right written
    touches <- traverse parseTouches (trailer TouchesLine)
    brief <- traverse parseBrief (trailer BriefLine)
    let remaining = nonNone . Text.strip =<< trailer RemainingLine
        important = values (rulingPrefix Important)
    Right
        Handback
            { token
            , run
            , reviewedHead
            , simplified
            , touches
            , brief
            , remaining
            , important
            }
  where
    first = fst (lineOne message)
    {- Unlike git, which never reads a trailer in the title: a line 1 with no
    token is no title, and workers put a trailer there.
    -}
    values prefix = mapMaybe (Text.stripPrefix prefix) (pastToken message)
    -- The last such line wins, as a re-review's report repeats its head.
    trailer = lastMaybe . values . trailerLabel
    runNamed raw = maybe (Left . Why $ "Run: " <> raw <> " is no run id") Right (parseRunId raw)
    sha label raw = case Text.strip raw of
        "" -> Left (Why (label <> " names no sha"))
        named -> Right (Sha named)

-- | A line below line 1 that 'parseHandback' reads once, the last one with its label.
data Trailer
    = RunLine
    | ReviewedHeadLine
    | SimplifiedLine
    | TouchesLine
    | BriefLine
    | RemainingLine
    deriving stock (Eq, Show, Enum, Bounded)

trailerLabel :: Trailer -> Text
trailerLabel = \case
    RunLine -> "Run: "
    ReviewedHeadLine -> "Reviewed head:"
    SimplifiedLine -> "Simplified:"
    TouchesLine -> "Touches:"
    BriefLine -> "Brief:"
    RemainingLine -> "Remaining:"

-- | Line 1, less the @HANDBACK @ an agent may paste as @state next@ delivered it, and the lines below.
lineOne :: Text -> (Text, [Text])
lineOne message = case Text.lines message of
    [] -> ("", [])
    top : below -> (fromMaybe top (Text.stripPrefix "HANDBACK " top), below)

{- | The lines 'parseHandback' does not read: the worker's prose, its block
among them. Line 1 is prose too when it opens with no token word.
-}
proseLines :: Text -> [Text]
proseLines = filter (not . readsLine) . pastToken

-- | The lines past line 1's token: line 1 too when it opens with none.
pastToken :: Text -> [Text]
pastToken message = case tokenWordOf first of
    Just _ -> rest
    Nothing -> first : rest
  where
    (first, rest) = lineOne message

-- | Line 1's text after its token word, when it opens with one: prose 'proseLines' leaves out.
tokenPayload :: Text -> Maybe Text
tokenPayload message = snd (tokenSplit first) <$ tokenWordOf first
  where
    first = fst (lineOne message)

-- | Whether the kernel reads this line, below line 1: a trailer, a ruling, or a 'WorkerLine'.
readsLine :: Text -> Bool
readsLine line =
    any
        (`Text.isPrefixOf` line)
        (rulingPrefix Important : map trailerLabel [minBound .. maxBound])
        || isJust (workerLine line)

{- | The token word line 1 opens with, as 'parseHandback' reads it, also
when the rest of the hand-back does not parse.
-}
lineOneWord :: Text -> Maybe TokenWord
lineOneWord = tokenWordOf . fst . lineOne

-- | What a hand-back's line logs, whatever its step makes of the hand-back.
data LoggedLine
    = LoggedGap Gap
    | -- | What a worker of this role decided.
      LoggedDecision AgentRole Weight Verbatim
    deriving stock (Eq, Show)

{- | What a hand-back's @Gap:@ and @Decided:@ lines below line 1 log, in
order, met here by the worker that sent it, also when the rest of it does
not parse.
-}
loggedLines :: GapArea -> AgentRole -> Text -> [LoggedLine]
loggedLines here agent = mapMaybe logged . workerLines
  where
    logged = \case
        GapSaid line -> LoggedGap <$> lineGap here agent line
        DecisionSaid (Said weight words') -> Just (LoggedDecision agent weight words')
        DecisionSaid Blank -> Nothing

lineEvent :: LoggedLine -> Event
lineEvent = \case
    LoggedGap gap -> OfGap (Gapped gap)
    LoggedDecision role weight words' ->
        Event.decisionEvent (Decision (Worker role) weight words')

-- | A line that means to log and logs nothing: its hand-back is still taken, and recording it prints the fix.
data UnloggedLine = MalformedGap GapText | BlankDecision
    deriving stock (Eq, Show)

-- | The lines of a hand-back that 'loggedLines' leaves out, in order.
unloggedLines :: Text -> [UnloggedLine]
unloggedLines = mapMaybe unlogged . workerLines
  where
    unlogged = \case
        GapSaid (Malformed text) -> Just (MalformedGap text)
        GapSaid WellFormed {} -> Nothing
        DecisionSaid Blank -> Just BlankDecision
        DecisionSaid (Said _ _) -> Nothing

-- | A line a worker logs with, well-formed or not: every one counts, unlike a 'Trailer'.
data WorkerLine = GapSaid GapLine | DecisionSaid DecidedLine

workerLines :: Text -> [WorkerLine]
workerLines = mapMaybe workerLine . snd . lineOne

workerLine :: Text -> Maybe WorkerLine
workerLine line = (GapSaid <$> parseGapLine line) <|> (DecisionSaid <$> parseDecidedLine line)

-- | A @Brief:@ line's version: @v@ and a number from 1, as the brief names it.
parseBrief :: Text -> Either Refusal Natural
parseBrief raw = maybe (Left refused) Right (Slice.parseVersion raw)
  where
    refused =
        Why $
            "Brief: "
                <> Text.strip raw
                <> " is no brief version: v<n>, as its brief names it"

-- | Line 1's token, of the hand-back whose @Run:@ line names this run, if any.
parseToken :: Maybe RunId -> Text -> Either Refusal (Maybe Token)
parseToken run line = case tokenWordOf line of
    Just ReadyWord -> Just . Ready <$> asOneLine payload
    Just NeedsDecisionWord -> Just . NeedsDecision <$> parseNeed payload
    Just AwaitWord -> Just <$> parseAwait run payload
    Just BlockedWord -> Just . Blocked <$> asOneLine payload
    Just FailedWord -> Just . Failed <$> asOneLine payload
    Nothing -> Right Nothing
  where
    payload = snd (tokenSplit line)

-- | What an @AWAIT@ waits on, of the hand-back whose @Run:@ line names this run, if any.
parseAwait :: Maybe RunId -> Text -> Either Refusal Token
parseAwait run payload = case (parseByName waitingText what, handover) of
    (Just waiting, _) -> Await waiting <$> asOneLine refs
    (Nothing, Just reason) -> Right (AwaitHandover reason)
    (Nothing, Nothing) -> Left (NotAwaitable what run)
  where
    (what, refs) = tokenSplit payload
    handover
        | what == handoverWord = parseByName handoverReasonText refs
        | otherwise = Nothing

-- | The token word a line 1 opens with, if any.
tokenWordOf :: Text -> Maybe TokenWord
tokenWordOf line = parseByName tokenWordText (fromMaybe written (Text.stripSuffix ":" written))
  where
    -- "READY: done" reads as "READY done": agents often colon the token.
    written = fst (tokenSplit line)

-- | Line 1's first word, and the payload after the space past it.
tokenSplit :: Text -> (Text, Text)
tokenSplit = fmap (Text.drop 1) . Text.breakOn " "

parseNeed :: Text -> Either Refusal Need
parseNeed payload =
    fromMaybe (Untyped <$> asOneLine payload) $
        (fmap StuckOn . asOneLine <$> labelled "stuck:")
            <|> (fmap PlanWrong . asOneLine <$> labelled "plan wrong:")
            <|> (Right . Asks <$> parseAsked payload)
  where
    labelled label = lessSpace <$> Text.stripPrefix label payload
    lessSpace after = fromMaybe after (Text.stripPrefix " " after)

-- | A question in 'questionLine''s shape: @<Kind> <qid>: <question>@.
parseAsked :: Text -> Maybe Question
parseAsked payload = do
    let (kindWord, afterKind) = tokenSplit payload
        (qidWord, afterQId) = Text.breakOn ": " afterKind
    kind <- parseKind kindWord
    qid <- parseQId qidWord
    text <- parseOneLine =<< Text.stripPrefix ": " afterQId
    Just (Question qid kind text)

parseTouches :: Text -> Either Refusal (Set Area)
parseTouches = parseNamesOrNone area
  where
    area name = maybe (Left (NoArea name)) Right (parseByName areaText name)

touchesText :: Set Area -> Text
touchesText areas = case Set.toList areas of
    [] -> "none"
    named -> Text.intercalate ", " (map areaText named)

asOneLine :: Text -> Either Refusal OneLine
asOneLine raw = maybe (Left . Why $ raw <> " holds a line break") Right (parseOneLine raw)

renderHandback :: Handback -> Text
renderHandback handback =
    Text.unlines $
        maybe "" tokenLine handback.token
            : catMaybes
                [ ("Run: " <>) . runIdText <$> handback.run
                , ("Reviewed head: " <>) . shaText <$> handback.reviewedHead
                , ("Simplified: " <>) . shaText <$> handback.simplified
                , ("Touches: " <>) . touchesText <$> handback.touches
                , Slice.briefLine <$> handback.brief
                , ("Remaining: " <>) <$> handback.remaining
                ]
                <> map (rulingPrefix Important <>) handback.important

-- | Line 1 of a hand-back.
tokenLine :: Token -> Text
tokenLine = \case
    Ready ref -> spaced (tokenWordText ReadyWord) (oneLineText ref)
    NeedsDecision need -> case need of
        Asks question -> needing (questionLine question)
        StuckOn why -> needing ("stuck: " <> oneLineText why)
        PlanWrong finding -> needing (planWrong (oneLineText finding))
        Untyped question -> needing (oneLineText question)
    Await waiting ref ->
        spaced (tokenWordText AwaitWord <> " " <> waitingText waiting) (oneLineText ref)
    AwaitHandover reason ->
        Text.unwords [tokenWordText AwaitWord, handoverWord, handoverReasonText reason]
    Blocked why -> spaced (tokenWordText BlockedWord) (oneLineText why)
    Failed why -> spaced (tokenWordText FailedWord) (oneLineText why)
  where
    needing = spaced (tokenWordText NeedsDecisionWord)

-- | The hand-back line a run stopped under a parent sends it.
stopLine :: Stop StopCause -> Text
stopLine = uncurry spaced . stopWire

planWrong :: Text -> Text
planWrong finding = snd (stopToken (Gave Replan)) <> finding

-- | What an @AWAIT@ of a handover names: no 'Waiting', as no parent waits on it.
handoverWord :: Text
handoverWord = "handover"

-- | The token, and its payload when it has one.
spaced :: Text -> Text -> Text
spaced word payload
    | Text.null payload = word
    | otherwise = word <> " " <> payload

{- | How a hand-back, this text in full, ends its agent's span: by its token,
and a report with none (a review-lead's table) as @READY@, the agent's
finished result.
-}
handbackEnding :: Maybe Token -> Text -> SpanEnding
handbackEnding token = WithHandback (Told (handbackWord token))

-- | A hand-back's token word: a report with none reads as @READY@ ('handbackEnding').
handbackWord :: Maybe Token -> TokenWord
handbackWord = maybe ReadyWord wordOf
  where
    wordOf = \case
        Ready _ -> ReadyWord
        NeedsDecision _ -> NeedsDecisionWord
        Await _ _ -> AwaitWord
        AwaitHandover _ -> AwaitWord
        Blocked _ -> BlockedWord
        Failed _ -> FailedWord

-- | What a hand-back records, and a question for the run itself to triage.
data Typed = Typed {events :: [Event], untriaged :: Maybe OneLine}
    deriving stock (Eq, Show)

-- | These events, with nothing to triage.
recorded :: [Event] -> Typed
recorded events = Typed events Nothing

{- | A worker's hand-back as the run at its step records it. @READY@ is the
step's done outcome, from the step's own runner only; a question is asked;
@BLOCKED@, @FAILED@, a plan found wrong and a question with no kind are the
run's own to triage (@state ask --from@): a worker's failure does not stop
the run. A worker's hand-back also says it returned, when it was logged at
work ('returnOf'), its span ended by this hand-back, in full. The sha is
the worktree's HEAD; the qid is the id of the next line, which a question
the run mints counts on from. A hand-back naming a child of a fan-out is
that child's, wherever the run's step is ('childFan'), so a re-plan never
files it as a worker's. An implementer's hand-back ends its slice's worker
('sliceEnded'): its @READY@ is no step's done, as the slices' await is
left by itself once every live slice is merged or dropped.
-}
typeHandback ::
    Steps ->
    OpenGraph ->
    RunState ->
    Maybe Sha ->
    QId ->
    AgentRole ->
    Maybe AgentId ->
    -- | The slice an implementer worked, when the caller knows it.
    Maybe SliceId ->
    Text ->
    Handback ->
    Either Refusal Typed
typeHandback steps g state worktreeHead next agent agentId slice message handback =
    case (childFan state =<< handback.run) <|> ledFan state agent of
        Just here
            -- Its end is heard already: hearing it again is a goal that holds, and writes nothing.
            | any (childOver state) handback.run -> Right (recorded [])
            | otherwise -> closed [] <$> fromChild state (fanIn state.fans here) handback
        Nothing -> do
            typed <- fromWorker steps g state worktreeHead next agent handback
            ended <- sliceEnded state (familyOf steps agent) agent slice handback
            Right
                ( closed
                    (ended <> maybeToList (returnOf state agent agentId (OnSlice <$> slice) ending))
                    typed
                )
  where
    closed more typed = typed {events = typed.events <> more}
    ending = handbackEnding handback.token message

-- | The fan-out the run is at, when a flow's lead hands back.
ledFan :: RunState -> AgentRole -> Maybe ScopedFan
ledFan state agent =
    listToMaybe
        [ ScopedFan place.scope fan
        | isJust (leads agent)
        , At place <- [state.at]
        , Just fan <- [Fan.fanNamed place.name]
        ]

-- | Where a gap was met: the step's name, on one line.
stepArea :: StateName -> GapArea
stepArea = GapArea . flattened . stateNameText

{- | The slice's worker ended by its hand-back, at the version its @Brief:@
line names, else the one its latest running worker was briefed at: @READY@
does the version, @FAILED@ or @BLOCKED@ fails it, and a @Remaining:@ line,
a question or an @AWAIT@ hands it over unfinished. A fix slice's fixer's
@Touches:@ line is kept, none when it has none. Only the slice's job's
worker, by the agent's family ('Slice.roleOf'), works a slice; any other
role's hand-back ends none. An implementer works only a slice, while a
fixer also works outside one: the 10x's fixer of a PR's requested changes.
-}
sliceEnded ::
    RunState ->
    AgentRole ->
    AgentRole ->
    Maybe SliceId ->
    Handback ->
    Either Refusal [Event]
sliceEnded state family agent slice handback = case (Set.member family Slice.kind.workers, slice) of
    (False, _) -> Right []
    (True, Nothing)
        | family == Slice.roleOf Builds ->
            Left . Why $
                "an implementer's hand-back ends its slice: state handback "
                    <> roleText agent
                    <> " --slice <id>"
        | otherwise -> Right []
    (True, Just named) -> do
        let job = (.job) <$> Work.lookupNode Slice.kind state.slices named
            version = fromMaybe (Slice.briefedAt state.slices named) handback.brief
        traverse_ (Left . workedBy named) . mfilter (/= family) $ Slice.roleOf <$> job
        ending <- sliceEnding handback.remaining handback.token
        Right
            [OfWorkgraph (SliceMoved named (WorkerEnded version ending (touched job)))]
  where
    -- A slice the plan lacks touches nothing: its record is refused by name.
    touched = \case
        Just (Fixes _) -> fold handback.touches
        Just Builds -> Set.empty
        Nothing -> Set.empty

-- | The refusal of a slice's hand-back from another role than its worker's.
workedBy :: SliceId -> AgentRole -> Refusal
workedBy slice worker =
    Why $
        Slice.sliceText slice
            <> " is worked by its "
            <> roleText worker
            <> ": state handback "
            <> roleText worker
            <> " --slice "
            <> sliceIdText slice

-- | How a slice's worker ended, by its @Remaining:@ line, else its token.
sliceEnding :: Maybe Text -> Maybe Token -> Either Refusal SliceEnding
sliceEnding remaining token = case (remaining, token) of
    (Just _, _) -> Right BriefHandedOver
    (Nothing, Just (Ready _)) -> Right BriefDone
    (Nothing, Just (Failed _)) -> Right BriefFailed
    (Nothing, Just (Blocked _)) -> Right BriefFailed
    (Nothing, Just (NeedsDecision _)) -> Right BriefHandedOver
    (Nothing, Just (Await _ _)) -> Right BriefHandedOver
    (Nothing, Just (AwaitHandover _)) -> Right BriefHandedOver
    (Nothing, Nothing) -> Left NoToken

{- | A direct child's hand-back, wherever this run is: only a question is
this run's, which joins its pending to rule on or forward up. The rest
records nothing: no fan-out tracks the child, and the agent that spawned it
reads its reply.
-}
typeDirectHandback :: RunState -> RunId -> Handback -> Either Refusal Typed
typeDirectHandback state child handback = case handback.token of
    Nothing -> Left NoToken
    Just (NeedsDecision need) -> case need of
        Asks question -> Right (recorded [childAsked state child question])
        StuckOn _ -> Left unaskedByChild
        Untyped _ -> Left unaskedByChild
        PlanWrong _ -> Right (recorded [])
    Just (Ready _) -> Right (recorded [])
    Just (Await _ _) -> Right (recorded [])
    Just (AwaitHandover _) -> Left (NotAwaitable handoverWord handback.run)
    Just (Blocked _) -> Right (recorded [])
    Just (Failed _) -> Right (recorded [])

-- | A question a child run asked in its own run, put to this one.
childAsked :: RunState -> RunId -> Question -> Event
childAsked state child question = OfQuestion (Asked (Asking question (askedAt state) (ChildRun child)) mempty)

unaskedByChild :: Refusal
unaskedByChild =
    Why
        ( "a child asks by state ask in its own run: hand back "
            <> tokenWordText NeedsDecisionWord
            <> " <Kind> <qid>: <question>"
        )

{- | A child run's hand-back at the fan-out: what it said, under its run id,
which it must name. A question it asked joins this run's pending; its stop
leaves the task to another child or a park, and is this run's to triage.
-}
fromChild :: RunState -> TaskWork -> Handback -> Either Refusal Typed
fromChild state fan handback = case handback.run of
    Nothing -> Left (Why "a child's hand-back names its run: add Run: <run id> as line 2")
    Just child -> case handback.token of
        Nothing -> Left NoToken
        Just (Ready summary) ->
            Right . recorded $
                said (Finished summary (weightOf handback)) : foldMap (prMoved fan summary) ref
        Just token@(NeedsDecision need) -> case need of
            Asks question ->
                Right (recorded [said (AsksUp question.qid), childAsked state child question])
            PlanWrong _ -> ended token
            StuckOn _ -> Left unaskedByChild
            Untyped _ -> Left unaskedByChild
        Just (Await waiting awaited) -> Right (recorded [said (Awaits waiting awaited)])
        -- Its parent records nothing once the child's agent is gone ('childGone'), which its caller decides.
        Just (AwaitHandover _) -> Left (NotAwaitable handoverWord (Just child))
        Just token@(Blocked _) -> ended token
        Just token@(Failed _) -> ended token
      where
        ref = childRef fan child
        said = OfWorkgraph . HandedBack child ref
        -- Read back as the log reads it, so an out-of-rounds stop stays one.
        ended token = case parseStopLine (tokenLine token) of
            Just stop -> Typed [said (Ended stop)] . Just <$> tokenAsLine token
            Nothing -> Left . Why $ "line 1 is no stop: " <> tokenLine token

{- | The move of a child's task once it is done: a round's @READY@ keeps its
PR, any other naming its PR first puts the task in review. Neither moves a
task merged by that PR already, as a merged task moves no more.
-}
prMoved :: TaskWork -> OneLine -> TaskRef -> [Event]
prMoved fan summary ref = case (.shape) <$> lookupTask fan ref.task of
    Just (RoundOn pr) -> movedUnlessMerged (fromMaybe pr named) (Kept pr)
    Just OwnPr -> foldMap (\pr -> movedUnlessMerged pr (InReview pr)) named
    Nothing -> []
  where
    named = saidPr summary
    movedUnlessMerged pr moved
        | Task.holds ref.task (Merged pr) fan = []
        | otherwise = [OfWorkgraph (TaskMoved ref moved)]

-- | A hand-back's weightiest ruling: 'Important' when it carries any such line.
weightOf :: Handback -> Weight
weightOf handback = case handback.important of
    [] -> Routine
    _ : _ -> Important

-- | A child of a fan-out that finished or stopped: its end is heard, it hands back nothing more.
childOver :: RunState -> RunId -> Bool
childOver state child =
    any
        (notElem child . map (.child.run) . Work.running . fanIn state.fans)
        (childFan state child)

{- | The step a worker's hand-back closes: the one forked, as a worker of a
group hands back wherever the run is, before its bind too (structured
concurrency); else the step here.
-}
stepHere ::
    Steps -> OpenGraph -> RunState -> AgentRole -> Maybe (Place, AnyStep)
stepHere steps g state agent =
    forkedStep steps g state agent
        <|> awaitedStep g state
        <|> listToMaybe
            [(place, step) | At place <- [state.at], Just step <- [stepNamed place.name]]

{- | At a group's await, the step its fork starts each child of, at the
fork's state: an implementer works @implement_slice@ while the run awaits
the slices, a fixer @fix_slice@ while it awaits the fix slices, a reviewer
@review_group@ while it awaits the reviewers.
-}
awaitedStep :: OpenGraph -> RunState -> Maybe (Place, AnyStep)
awaitedStep g state =
    listToMaybe
        [ (fork, step)
        | At place <- [state.at]
        , Just (Awaiting group) <- [Map.lookup place g.groupStates]
        , (fork, Forking forked) <- Map.toList g.groupStates
        , forked == group
        , fork.scope == place.scope
        , Just step <- [stepNamed fork.name]
        ]

-- | The step forked that this role runs, if a group's worker of it hands back.
forkedStep ::
    Steps -> OpenGraph -> RunState -> AgentRole -> Maybe (Place, AnyStep)
forkedStep steps g state agent =
    listToMaybe
        [ (metered.place, step)
        | metered <- forks g state
        , step@(AnyStep _ (SomeStep s)) <- stepsRunBy steps agent
        , stepName s == metered.step
        ]

{- | How a step's worker hands back: a report in its own shape, which needs
no token (a reviewer's table, a refine pass's findings), or a token line.
-}
data HandsBack = AsReport | WithToken

{- | The commits a step's done may name: the worktree's HEAD, and those the
hand-back's own lines name.
-}
data Commits = Commits
    { worktreeHead :: Maybe Sha
    , reviewedHead :: Maybe Sha
    , simplified :: Maybe Sha
    }

fromWorker ::
    Steps ->
    OpenGraph ->
    RunState ->
    Maybe Sha ->
    QId ->
    AgentRole ->
    Handback ->
    Either Refusal Typed
fromWorker steps g state worktreeHead next agent handback = case handback.token of
    Nothing -> recorded <$> doneUnsaid
    Just (Ready _) -> recorded <$> done
    Just token@(NeedsDecision need) ->
        prefixed decidedPrefix <$> case need of
            Asks question -> Right (asked question)
            StuckOn why -> Right . asked $ Question stuckQId Stuck why
            PlanWrong _ -> triage agent token
            Untyped _ -> triage agent token
    -- The parent waits: nothing changes in this run.
    Just (Await _ _) -> Right (recorded [])
    Just (AwaitHandover _) -> Left (NotAwaitable handoverWord handback.run)
    Just token@(Blocked _) -> closing <$> triage agent token
    Just token@(Failed _) -> closing <$> triage agent token
  where
    forked = isJust (forkedStep steps g state agent)
    commits =
        Commits
            { worktreeHead
            , reviewedHead = handback.reviewedHead
            , simplified = handback.simplified
            }
    -- How the step here hands back, once its runner is known to be this agent.
    handedBack = do
        (place, step) <-
            maybe (Left (Why "the run is at no step a subagent runs")) Right $
                stepHere steps g state agent
        runsStep steps agent step
        Right (doneOf commits place.scope step)
    done = snd =<< handedBack
    {- The done of a worker whose token does not say it. A forked worker reports
    in its own shape (a researcher's opens with its index): any hand-back
    closes its child. Any other worker's step must take a report.
    -}
    doneUnsaid
        | forked = done
        | otherwise =
            handedBack >>= \case
                (WithToken, _) -> Left NoToken
                (AsReport, events) -> events
    -- A forked worker is done whatever it says: its child hands back first.
    closing = prefixed (if forked then fromRight [] done else [])
    {- A report step's worker delivered its findings beside its decision: the
    step is done too. One whose done needs a field it lacks (a review's head) is not.
    -}
    decidedPrefix = fromRight [] doneUnsaid
    prefixed prefix typed = typed {events = prefix <> typed.events}
    -- The question's line comes after the done prefix: its qid is that line's id.
    stuckQId = case next of
        QId run n -> QId run (n + genericLength decidedPrefix)
    asked question = recorded [OfQuestion (Asked (Asking question (askedAt state) asker) mempty)]
    asker = maybe (Subagent agent) ChildRun handback.run

-- | Refuses an agent whose family does not run the step.
runsStep :: Steps -> AgentRole -> AnyStep -> Either Refusal ()
runsStep steps agent (AnyStep _ (SomeStep s)) = case (row steps s).runner of
    Agent runner _
        | runner == familyOf steps agent -> Right ()
        | otherwise ->
            Left . Why $
                label <> " is run by " <> roleText runner <> ", not " <> roleText agent
    Inline -> Left . Why $ label <> " runs inline, not by " <> roleText agent
  where
    label = stateNameText (stepName s)

-- | A token for the run itself to triage, logged so @state next@ advises the triage until the run asks it.
triage :: AgentRole -> Token -> Either Refusal Typed
triage agent token = do
    line <- tokenAsLine token
    Right (Typed [Event.OfEngine (Event.WorkerHandedBack agent line)] (Just line))

-- | The token as line 1 says it.
tokenAsLine :: Token -> Either Refusal OneLine
tokenAsLine = asOneLine . tokenLine

{- | One arm per layer, each total over its steps: how the step's worker
hands back, and its outcome in the step's scope.
-}
doneOf :: Commits -> ScopePath -> AnyStep -> (HandsBack, Either Refusal [Event])
doneOf commits scope (AnyStep l (SomeStep s)) = case l of
    GatherLayer -> case s of
        Gather.Research -> tokened (took Gather.ResearchHandedBack)
        Gather.Interview -> inline s
        Gather.DeriskResearch -> tokened (took Gather.DeriskResearchHandedBack)
        Gather.DeriskInterview -> inline s
        Gather.Discuss -> inline s
        Gather.Notes -> inline s
        Gather.Detect -> inline s
    PlanLayer -> case s of
        Plan.SimplifyP -> reported (took SimplifyPlanDone)
        Plan.GeneralizeP -> reported (took GeneralizePlanDone)
        Plan.StandardsP -> reported (took StandardsPlanDone)
        Plan.AlignP -> reported (took AlignPlanDone)
        Plan.PlanS -> inline s
        Plan.Present -> inline s
        Plan.Confirm -> inline s
        Plan.Adjust -> inline s
        Plan.Adopt -> inline s
    BuildLayer -> case s of
        -- A forked child: a hand-back ends its slice's worker alone ('sliceEnded'), and the slices' await moves on by itself.
        Build.ImplementSlice -> tokened (Right [])
        Build.Implement -> inline s
        Build.Refactor -> tokened (took . RefactorDone =<< atHead)
        Build.Draft -> inline s
        Build.SliceS -> inline s
    ReviewLayer -> case s of
        -- Historical: no flow draws it, so no worker hands it back.
        Review.Review -> inline s
        -- The child review run's hand-back settles the review await, then this join passes.
        Review.Judged -> inline s
        -- A forked child: a hand-back ends its fix slice's fixer alone ('sliceEnded'), and the fixers' await moves on by itself.
        Review.FixSlice -> tokened (Right [])
        -- The join: the lead records it once every fixer's branch is merged.
        Review.Fix -> inline s
        Review.PickRows -> inline s
        Review.ReReview ->
            reported
                (took . ReReviewRows =<< required "Reviewed head: <sha>" commits.reviewedHead)
    -- The review-lead runs each of its run's steps itself, but the forked one.
    ReviewRunLayer -> case s of
        -- A forked child: a hand-back ends its reviewer's worker alone, and the reviewers' await moves on by itself.
        ReviewRun.ReviewGroup -> reported (Right [])
        -- A verifier's hand-back ends its group's worker alone, and the verifiers' await moves on by itself.
        ReviewRun.Verify -> reported (Right [])
        -- The kernel takes these: verify_plan in triage.done's write, verified as the await leaves.
        ReviewRun.VerifyPlan -> inline s
        ReviewRun.Verified -> inline s
        ReviewRun.GatherSources -> inline s
        ReviewRun.ReviewPlanS -> inline s
        ReviewRun.Owners -> inline s
        ReviewRun.TriageS -> inline s
        ReviewRun.HandBack -> inline s
    ShipLayer -> case s of
        Ship.Describe -> tokened (took . DescribeDone =<< atHead)
        Ship.Visual -> tokened (took . VisualDone =<< atHead)
        Ship.SimplifyPR ->
            tokened
                ( took . SimplifyPrDone
                    =<< maybe (Left (NoSimplified commits.worktreeHead)) Right commits.simplified
                )
        Ship.FixPR -> tokened (took . FixPrDone =<< atHead)
        Ship.AwaitCi -> inline s
        Ship.Ready -> inline s
        Ship.Gaps -> inline s
    TicketLayer -> case s of
        Ticket.WriteTicket -> inline s
        Ticket.Explain -> inline s
        Ticket.Doc -> inline s
        Ticket.Brief -> inline s
        Ticket.ReviewCode -> reported (took Ticket.ReviewCodeHandedBack)
    FanLayer -> case s of
        Fan.Breakdown _ -> inline s
        Fan.Merge _ -> inline s
    PickLayer -> inline s
    FuelLayer -> inline s
  where
    took :: (KnownLayer k) => Outcome (s :: k) l -> Either Refusal [Event]
    took outcome = Right [tookIn scope outcome]
    reported events = (AsReport, events)
    tokened events = (WithToken, events)
    inline :: (StepSet k) => Sing (s :: k) -> (HandsBack, Either Refusal [Event])
    inline step =
        ( WithToken
        , Left . Why $
            stateNameText (stepName step) <> " has no done a subagent hands back"
        )
    atHead = required "HEAD (run it in the worktree)" commits.worktreeHead
    required :: Text -> Maybe a -> Either Refusal a
    required what = maybe (Left . Why $ "no " <> what) Right

{- | A tasked child whose agent is gone already, its run live: its own
handover, or the lead, recorded it, so a fresh agent resumes it.
-}
childGone :: RunState -> RunId -> Bool
childGone state child =
    any
        (any (agentGone . (.agent)) . (`Work.lookupChild` child) . fanIn state.fans)
        (childFan state child)
  where
    agentGone = \case
        Work.Gone _ -> True
        Work.InSession -> False
        Work.LostAtRestart -> False

-- | A tasked child's hand-back once it handed its run over ('AwaitHandover').
handoverHandback :: RunId -> Event.HandoverReason -> Text
handoverHandback child reason =
    renderHandback
        Handback
            { token = Just (AwaitHandover reason)
            , run = Just child
            , reviewedHead = Nothing
            , simplified = Nothing
            , touches = Nothing
            , brief = Nothing
            , remaining = Nothing
            , important = []
            }
