{- | What a user's root runs wait on or claim: the questions for the user, the
answers chief relayed that no agent took up, the PRs handed over, the runs
over and not yet archived. Read from the logs alone, so each is a claim, never
GitHub's word.

Only a user's own root runs count: another run's question goes to whoever
started it, never to the user.
-}
module State.Protocol.Waiting (
    -- * Question codes
    Code,
    codeText,

    -- * Answers as typed
    Typed (..),
    typedText,
    TypedAnswer (..),
    SplitFault (..),
    splitAnswers,
    wholeAnswer,
    typedQuestion,
    leadingQuestion,

    -- * Open questions
    OpenQuestion (..),
    Due (..),
    openQuestions,
    openedAt,
    questionCode,
    named,

    -- * Answers through chief
    Relayed (..),
    Askable (..),
    askable,
    unmoved,
    unreadRuns,

    -- * The root runs
    Root (..),
    Lead (..),
    Ending (..),
    endingOf,
    OverRun (..),
    overRuns,
    overRun,
    sessionsGoingOn,
    usersPrs,
    readyPrs,
    usersRoots,
    treeActivity,
    lastProgress,
    wokeSince,
    waitsForMerge,
    unaskedConfirm,
    rootOf,
    leadOf,
    repoOf,
) where

import Control.Applicative ((<|>))
import Data.Char (isAsciiLower, isAsciiUpper, isSpace, toUpper)
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Numeric.Natural (Natural)
import State.Artifact (AbsPath)
import State.Category.Step (stepName)
import State.FlowName (FlowName)
import State.Protocol.Hook (Claim (..), latestClaim)
import State.Protocol.Lineage (
    HeldPr (..),
    Lineage (..),
    Member (..),
    PrClaim (..),
    acts,
    endedFor,
    everyRun,
    goingSince,
    heldAcross,
    keptLines,
    ledSince,
    movedSince,
    runsGoingOn,
    unread,
    voids,
 )
import State.Protocol.RelayedAnswer (Decided (..), askingOf, newestDecided)
import State.Run.Ask (
    Above (TheUser),
    QId (..),
    Question (..),
    deliver,
    parseQId,
    qidText,
 )
import State.Run.Event (
    About (..),
    Asking (..),
    Decider (..),
    Envelope (..),
    Event (
        Answered,
        Asked,
        Chief,
        Forwarded,
        Instructed,
        Observed,
        Overridden,
        SessionStarted,
        TaskMoved,
        Took
    ),
    Instruction (..),
    Said (Awaits),
    Session (..),
    SessionId,
    Start (..),
    TaskState (Parked),
    Verbatim,
    Waiting (Merge),
    parseVerbatim,
    placeOf,
 )
import State.Run.Fold (
    Pending (..),
    RunState (..),
    Waits (..),
    askedAt,
    pendingAt,
 )
import State.Run.Fold qualified as Fold
import State.Run.Id (RunId)
import State.Run.Lifecycle (Standing (..))
import State.Run.Observation (
    Observation (WakeArmed, WakeChecked),
    WakeDecision (Woke),
 )
import State.Run.Stall (lastActivity)
import State.Run.Work qualified as Work
import State.Run.Work.Task qualified as Task
import State.Show (parsePositive, tshow)
import State.Step.Artifact (Repo (..), runFlowName, sameRepo)
import State.Step.Plan qualified as Plan (Sing (Confirm))

{- | What a user types to name an open question: the first letter of its
repo's name and its 'QId''s number, @K52@. Short, so two open questions can
share one: 'named' gives them all.
-}
data Code = Code {letter :: Char, number :: Natural}
    deriving stock (Eq, Show)

-- | In any case. ASCII only and no leading zero, so one code has one spelling.
parseCode :: Text -> Maybe Code
parseCode raw = case Text.uncons raw of
    Just (letter, number)
        | asciiLetter letter -> Code (toUpper letter) <$> parsePositive number
    _ -> Nothing

codeText :: Code -> Text
codeText code = Text.cons code.letter (tshow code.number)

asciiLetter :: Char -> Bool
asciiLetter c = isAsciiLower c || isAsciiUpper c

-- | A question as typed: its short code, or its id in full.
data Typed = TypedCode Code | TypedQId QId
    deriving stock (Eq, Show)

typedText :: Typed -> Text
typedText = \case
    TypedCode code -> codeText code
    TypedQId qid -> qidText qid

-- | An answer as typed: the question it is to, and its words.
data TypedAnswer = TypedAnswer {to :: Typed, words :: Verbatim}
    deriving stock (Eq, Show)

-- | Why a text is no list of answers.
data SplitFault
    = -- | It starts with this word, which names no question.
      NoQuestion Text
    | -- | This question has no answer. The one before it, if any: the name may be part of its answer.
      NoAnswer (Maybe Typed) Typed
    deriving stock (Eq, Show)

{- | The answers of @K52 A, N7 3@. Only a comma before a code or a full id
starts the next one, so an answer may hold commas. A code anywhere else stays
in the answer: whoever knows the questions judges it.
-}
splitAnswers :: Text -> Either SplitFault (NonEmpty TypedAnswer)
splitAnswers raw =
    maybe
        (Left (NoQuestion raw))
        ( \texts -> traverse (uncurry answerAfter) (NonEmpty.zip (typedBefore texts) texts)
        )
        (NonEmpty.nonEmpty answers)
  where
    answers =
        map
            (Text.intercalate "," . toList)
            ( NonEmpty.groupBy
                (\_ piece -> isNothing (leadingQuestion piece))
                (Text.splitOn "," raw)
            )
    typedBefore texts = Nothing NonEmpty.<| fmap leadingQuestion texts

-- | One answer, never split: the question its first word names, then its words.
wholeAnswer :: Text -> Either SplitFault TypedAnswer
wholeAnswer = answerAfter Nothing

-- | 'wholeAnswer', typed after the answer to this question.
answerAfter :: Maybe Typed -> Text -> Either SplitFault TypedAnswer
answerAfter before raw = case (typedQuestion word, parseVerbatim (Text.strip rest)) of
    (Nothing, _) -> Left (NoQuestion word)
    (Just to, Nothing) -> Left (NoAnswer before to)
    (Just to, Just answer) -> Right (TypedAnswer to answer)
  where
    (word, rest) = firstWord raw

-- | The question a text's first word names.
leadingQuestion :: Text -> Maybe Typed
leadingQuestion = typedQuestion . fst . firstWord

-- | The question a word names.
typedQuestion :: Text -> Maybe Typed
typedQuestion word = TypedCode <$> parseCode word <|> TypedQId <$> parseQId word

firstWord :: Text -> (Text, Text)
firstWord = Text.break isSpace . Text.stripStart

{- | A question the user is to answer. Its 'QId' may name a child run, whose
question the root forwarded: the answer goes to the root.
-}
data OpenQuestion = OpenQuestion
    { root :: Root
    , lead :: Maybe Lead
    , question :: Question
    , due :: Due
    , line :: Natural
    -- ^ The seq of the line in the root's log that opened it last ('openedAt').
    , askedAt :: UTCTime
    -- ^ When the root logged it.
    }
    deriving stock (Eq, Show)

data Due
    = DueNow
    | -- | Parked: the run goes on without the answer.
      DueLater
    deriving stock (Bounded, Enum, Eq, Show)

{- | The questions this run waits on the user for, oldest first: none once it
is over, as a stop and an end keep their questions pending, and none it has
yet to rule on or forward. A question voided and asked again is as asked last.
-}
openQuestions :: Lineage -> [OpenQuestion]
openQuestions lineage
    | usersOwn lineage && not (Fold.over lineage.state) =
        [ OpenQuestion
            (rootOf lineage)
            (leadOf lineage.logged)
            pending.asking.question
            due
            (openedAt lineage asking.question.qid)
            line.ts
        | line <- keptLines lineage
        , Asked asking _ <- [line.event]
        , Just pending <- [pendingAt lineage.state asking.question.qid]
        , Just due <- [dueOf pending.waits]
        ]
    | otherwise = []

{- | The seq of the line since which this question is open, or was when it was
answered: its forward, or what took its end back since. The void of any park
counts, as the log does not tell whose question it closed.
-}
openedAt :: Lineage -> QId -> Natural
openedAt lineage qid =
    maximum
        ( goingSince logged
            : [ line.seq
              | line <- keptLines lineage
              , Forwarded asked _ <- [line.event]
              , asked == qid
              ]
                <> [void.seq | (void, undone) <- voids logged, mayClose undone.event]
        )
  where
    logged = toList lineage.logged
    mayClose = \case
        Answered asked _ _ _ -> asked == qid
        TaskMoved _ (Parked _ _) -> True
        _ -> False

dueOf :: Waits -> Maybe Due
dueOf = \case
    ForTriage -> Nothing
    ForAnswer -> Just DueNow
    ForLater _ -> Just DueLater

{- | An answer that came through chief, the newest decision on its question. As
with an 'OpenQuestion', the question may be a child run's.
-}
data Relayed = Relayed
    { root :: Root
    , lead :: Maybe Lead
    , question :: Question
    , line :: Natural
    -- ^ The seq of the decision in the root's log.
    , decidedAt :: UTCTime
    , unusedSince :: Natural
    -- ^ The seq of the line since which this decision, this session and this run stand.
    }
    deriving stock (Eq, Show)

-- | Whether chief relayed it: the user's words, or its own decision with a proof.
throughChief :: Decider -> Bool
throughChief = \case
    InAgentSession -> False
    UserSaid _ -> True
    ByProof _ -> True

{- | The relayed answers this run holds, oldest first: none once it is over, as
its agent goes on no more. A question open again is an 'OpenQuestion' alone.
-}
relayedAnswers :: Lineage -> [Relayed]
relayedAnswers lineage
    | usersOwn lineage && not (Fold.over lineage.state) =
        [ Relayed
            (rootOf lineage)
            (leadOf lineage.logged)
            asking.question
            newest.line
            at
            (standsSince newest)
        | newest <-
            sortOn (.line) (Map.elems (newestDecided lineage.state lineage.logged))
        , isNothing (pendingAt lineage.state newest.qid)
        , throughChief newest.decider
        , Just asking <- [askingOf (keptLines lineage) newest.qid]
        , Just at <- [Map.lookup newest.line times]
        ]
    | otherwise = []
  where
    logged = toList lineage.logged
    times = Map.fromList [(line.seq, line.ts) | line <- logged]
    -- An older decision stands again once a newer one is voided or retired.
    standsSince newest =
        maximum
            ( [newest.line, goingSince logged]
                <> toList (ledSince logged)
                <> [void.seq | (void, undone) <- voids logged, decides newest.qid undone.event]
                <> [ line.seq
                   | line <- logged
                   , Instructed _ (Just old) <- [line.event]
                   , retired <- logged
                   , retired.seq == old
                   , decides newest.qid retired.event
                   ]
            )
    decides qid = \case
        Answered asked _ _ _ -> asked == qid
        Instructed words' _ -> any ((== qid) . (.question)) words'.about
        _ -> False

-- | The relayed answers whose agent did nothing in the run since.
unmoved :: Lineage -> [Relayed]
unmoved lineage =
    [one | one <- relayedAnswers lineage, not (movedSince one.line lineage.logged)]

-- | A question an answer through chief may name, and the root run it goes to.
data Askable = Askable {root :: Root, question :: Question}
    deriving stock (Eq, Show)

{- | The questions open, then those answered through chief, moved on or not: so
the user corrects an answer with the code chief showed.
-}
askable :: Lineage -> [Askable]
askable lineage =
    [Askable open.root open.question | open <- openQuestions lineage]
        <> [Askable one.root one.question | one <- relayedAnswers lineage]

{- | The code of a question in this root run: @X@ with no repo known, or no
letter in its name. The number is never 0, which is the seq of its run's start.
-}
questionCode :: Root -> QId -> Code
questionCode root (QId _ number) = Code (maybe 'X' toUpper initial) number
  where
    initial = Text.find asciiLetter . (.name) =<< root.repo

-- | The questions this code names: none, the one, or all that share it.
named :: Code -> [Askable] -> [Askable]
named code = filter (\one -> questionCode one.root one.question.qid == code)

-- | What a reader is told of a root run.
data Root = Root {run :: RunId, flow :: FlowName, repo :: Maybe Repo}
    deriving stock (Eq, Show)

-- | The session that leads the run now, and its transcript where the harness writes one.
data Lead = Lead {session :: SessionId, transcript :: Maybe AbsPath}
    deriving stock (Eq, Show)

data Ending = EndFinished | EndStopped
    deriving stock (Bounded, Enum, Eq, Show)

{- | A run over whose session is still open, to archive, and the session that
leads it.
-}
data OverRun = OverRun {root :: Root, session :: Maybe SessionId, ending :: Ending}
    deriving stock (Eq, Show)

-- | Those of the user's root runs, in their order.
overRuns :: [Member] -> [OverRun]
overRuns members =
    mapMaybe
        ( \root -> overRun (\session -> session `Set.member` going || ended root session) root
        )
        (usersRoots members)
  where
    going = sessionsGoingOn roots
    ended = endedFor roots
    roots = [root | Read root <- members]

-- | The roots, and the runs below a user's root, that this kernel cannot read.
unreadRuns :: [Member] -> [RunId]
unreadRuns members =
    [run | Unread run <- members]
        <> concat [unread root | Read root <- members, usersOwn root]

{- | The PRs the user's root runs hold, one each, for the root 'heldAcross'
gives it to: a merge any root logged holds.
-}
usersPrs :: [Member] -> [(Lineage, HeldPr)]
usersPrs = heldAcross . usersRoots

-- | Those of 'usersPrs' handed over ready.
readyPrs :: [Member] -> [(Lineage, HeldPr)]
readyPrs = filter ((== PrReady) . (.claim) . snd) . usersPrs

-- | None for an active run, nor for one led by a session not to archive, as this says.
overRun :: (SessionId -> Bool) -> Lineage -> Maybe OverRun
overRun isKept lineage
    | any isKept session = Nothing
    | otherwise = OverRun (rootOf lineage) session <$> endingOf lineage.state
  where
    session = (.session) <$> leadOf lineage.logged

-- | The sessions that lead a run of 'runsGoingOn', whoever started it.
sessionsGoingOn :: [Lineage] -> Set SessionId
sessionsGoingOn =
    Set.fromList . map (.session) . mapMaybe (leadOf . (.logged)) . runsGoingOn

-- | The newest 'lastActivity' of the run and the runs below it that were read.
treeActivity :: Lineage -> UTCTime
treeActivity lineage = maximum (map (lastActivity . (.logged)) (everyRun lineage))

{- | When an agent of the run or of one below it last went on, else when the
newest of them began. A turn the agent's own wake started is none, once it
ended: most only look around. One still open may be real work, so it counts.
-}
lastProgress :: Lineage -> UTCTime
lastProgress lineage = maximum (map newest (everyRun lineage))
  where
    newest run =
        maximum
            ( (NonEmpty.head run.logged).ts
                : [line.ts | line <- outsideWakes (toList run.logged), goesOn line.event]
            )
    goesOn = \case
        -- What chief did about other agents.
        Chief _ -> False
        event -> acts event

-- | The lines but those of the turns a wake started. A session that starts ends such a turn too.
outsideWakes :: [Envelope] -> [Envelope]
outsideWakes logged = case break (woke . (.event)) logged of
    (_, []) -> logged
    (before, _ : after) ->
        before <> case break (endsTurn . (.event)) after of
            (open, []) -> open
            (_, rest) -> outsideWakes rest
  where
    endsTurn = \case
        Observed (WakeArmed _) -> True
        SessionStarted _ -> True
        _ -> False

-- | Whether the wake of the run's own agent woke it after this time.
wokeSince :: UTCTime -> Lineage -> Bool
wokeSince time lineage = any (\line -> line.ts > time && woke line.event) lineage.logged

woke :: Event -> Bool
woke = \case
    Observed (WakeChecked (Woke _) _) -> True
    _ -> False

-- | Whether the run, or one below it, waits until a PR is merged.
waitsForMerge :: Lineage -> Bool
waitsForMerge = any (waits . (.state)) . everyRun
  where
    waits state = any held state.fans
    held fan =
        not (null (Task.mergesAwaited fan))
            -- All are done, and not all are merged.
            || (null (Work.unsettled Task.kind fan) && not (null (Task.unmerged fan)))
            || or
                [ True
                | child <- Work.waiting Task.kind fan
                , Just (Awaits Merge _) <- [Work.latest child]
                ]

-- | Whether the run is to ask the user to confirm its plan, and logged no question since it got there.
unaskedConfirm :: Lineage -> Bool
unaskedConfirm lineage =
    askedAt lineage.state == stepName Plan.Confirm
        && null [() | Asked _ _ <- takeWhile (not . moved) newestFirst]
  where
    newestFirst = map (.event) (reverse (keptLines lineage))
    moved = \case
        Took _ _ -> True
        Overridden _ _ -> True
        _ -> False

usersRoots :: [Member] -> [Lineage]
usersRoots members = [root | Read root <- members, usersOwn root]

-- | A run the user started, so its questions go to the user.
usersOwn :: Lineage -> Bool
usersOwn lineage = deliver lineage.state.start.principal == TheUser

rootOf :: Lineage -> Root
rootOf lineage =
    Root
        { run = lineage.state.run
        , flow = runFlowName lineage.state.start.flow
        , repo = repoOf lineage
        }

{- | The run's own repo, else the one all its children that name a repo agree
on: a root led from outside any repo still works in its children's.
-}
repoOf :: Lineage -> Maybe Repo
repoOf lineage = case snd (placeOf lineage.state.start (keptLines lineage)) of
    Just repo -> Just repo
    Nothing -> case mapMaybe repoOf [child | Read child <- lineage.children] of
        repo : others | all (sameRepo repo) others -> Just repo
        _ -> Nothing

leadOf :: NonEmpty Envelope -> Maybe Lead
leadOf logged = lead <$> latestClaim logged
  where
    lead claim = Lead claim.session (listToMaybe (transcriptsOf claim))
    transcriptsOf claim =
        [ transcript
        | line <- toList logged
        , line.seq == claim.seq
        , SessionStarted bind <- [line.event]
        , Just transcript <- [bind.transcript]
        ]

-- | How the run got over, none while it goes on.
endingOf :: RunState -> Maybe Ending
endingOf state = case Fold.standingOf state of
    RunActive -> Nothing
    RunFinished -> Just EndFinished
    RunStopped _ -> Just EndStopped
