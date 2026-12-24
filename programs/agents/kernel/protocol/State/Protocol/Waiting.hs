{- | What a user's root runs wait on or claim, one typed row each: the
questions for the user, the answers chief relayed that no agent took up, the
PRs handed over, the runs over and not yet archived. Read from the logs alone,
so a row is a claim, never GitHub's word.

Only a user's own root runs count: another run's question goes to whoever
started it, never to the user.
-}
module State.Protocol.Waiting (
    -- * Question codes
    Code,
    parseCode,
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
    questionCode,
    named,

    -- * Answers through chief
    Relayed (..),
    RelayedBy (..),
    Askable (..),
    askable,
    unmoved,
    unreadRuns,

    -- * The report
    Root (..),
    Lead (..),
    Life (..),
    Ending (..),
    Row (..),
    Report (..),
    report,
    timeless,
    recent,
    overRowsKept,
    usersPrs,
    readyPrs,
    usersRoots,
    treeActivity,
    rootOf,
    leadOf,
    repoOf,
) where

import Control.Applicative ((<|>))
import Data.Char (isAsciiLower, isAsciiUpper, isSpace, toUpper)
import Data.Foldable (toList)
import Data.List (genericLength, nub, partition, sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, nominalDay)
import GHC.Records (HasField)
import Numeric.Natural (Natural)
import State.Artifact (AbsPath)
import State.FlowName (FlowName)
import State.Protocol.Hook (Claim (..), latestClaim)
import State.Protocol.Lineage (
    AtWork (OpenChild),
    HeldPr (..),
    Lineage (..),
    Member (..),
    PrClaim (..),
    atWork,
    endedSessions,
    everyRun,
    heldAcross,
    keptLines,
    lastMoved,
    movedSince,
    unread,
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
    Asking (..),
    Decider (..),
    Envelope (..),
    Event (Asked, SessionStarted),
    Session (..),
    SessionId,
    Start (..),
    Verbatim,
    parseVerbatim,
    placeOf,
 )
import State.Run.Fold (
    ChildId (RunChild),
    Open (..),
    Pending (..),
    RunState (..),
    Waits (..),
    pendingAt,
 )
import State.Run.Fold qualified as Fold
import State.Run.Id (RunId)
import State.Run.Lifecycle (Standing (..))
import State.Run.Stall (lastActivity, stallAfter)
import State.Show (parsePositive, tshow)
import State.Step.Artifact (Repo (..), Url, runFlowName, sameRepo)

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
            line.ts
        | line <- keptLines lineage
        , Asked asking _ <- [line.event]
        , Just pending <- [pendingAt lineage.state asking.question.qid]
        , Just due <- [dueOf pending.waits]
        ]
    | otherwise = []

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
    , by :: RelayedBy
    , line :: Natural
    -- ^ The seq of the decision in the root's log.
    , decidedAt :: UTCTime
    }
    deriving stock (Eq, Show)

-- | Whose decision chief relayed: the user's words, or its own with a proof.
data RelayedBy = ByTheUser | ByChief
    deriving stock (Bounded, Enum, Eq, Show)

relayedBy :: Decider -> Maybe RelayedBy
relayedBy = \case
    InAgentSession -> Nothing
    UserSaid _ -> Just ByTheUser
    ByProof _ -> Just ByChief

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
            by
            newest.line
            at
        | newest <-
            sortOn (.line) (Map.elems (newestDecided lineage.state lineage.logged))
        , isNothing (pendingAt lineage.state newest.qid)
        , Just by <- [relayedBy newest.decider]
        , Just asking <- [askingOf (keptLines lineage) newest.qid]
        , Just at <- [Map.lookup newest.line times]
        ]
    | otherwise = []
  where
    times = Map.fromList [(line.seq, line.ts) | line <- toList lineage.logged]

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
named ::
    (HasField "root" asked Root, HasField "question" asked Question) =>
    Code -> [asked] -> [asked]
named code = filter (\one -> questionCode one.root one.question.qid == code)

-- | What every row says of its root run.
data Root = Root {run :: RunId, flow :: FlowName, repo :: Maybe Repo}
    deriving stock (Eq, Show)

-- | The session that leads the run now, and its transcript where the harness writes one.
data Lead = Lead {session :: SessionId, transcript :: Maybe AbsPath}
    deriving stock (Eq, Show)

-- | Whether the run goes on, or how it got over and when.
data Life = Live | Over Ending UTCTime
    deriving stock (Eq, Show)

data Ending = EndFinished | EndStopped
    deriving stock (Bounded, Enum, Eq, Show)

data Row
    = QuestionRow OpenQuestion
    | -- | An answer chief relayed, whose agent logged no act of its own since.
      UnmovedRow Relayed
    | -- | A PR handed over ready, for the root 'heldAcross' gives it to.
      PrRow Root Life Url
    | -- | A run over whose session is still open, to archive, and when it got over.
      OverRow Root (Maybe Lead) Ending UTCTime
    deriving stock (Eq, Show)

data Report = Report
    { rows :: [Row]
    {- ^ The questions oldest first, then the unmoved answers oldest first, then
    the PRs by address, then the runs over.
    -}
    , silent :: Natural
    {- ^ Active roots with no question for the user and no unmoved answer, whose
    whole tree logged nothing for longer than 'stallAfter'. None with a child at
    work that this kernel cannot read: that one may have logged since.
    -}
    , older :: Natural
    -- ^ The runs whose rows 'recent' left out.
    , unreadable :: Natural
    -- ^ The roots, and the runs below a user's root, that this kernel cannot read.
    }
    deriving stock (Eq, Show)

-- | The report on these root runs, oldest first.
report :: UTCTime -> [Member] -> Report
report now members =
    (timeless members)
        { silent = genericLength (filter (isSilent now) (usersRoots members))
        }

{- | The report but for its silent count, which alone reads the time: zero here.
So a reader that compares two sees no row come or leave by time alone.
-}
timeless :: [Member] -> Report
timeless members =
    Report
        { rows =
            map QuestionRow (sortOn (.askedAt) (concatMap openQuestions roots))
                <> map UnmovedRow (sortOn (.decidedAt) (concatMap unmoved roots))
                <> prRows members
                <> mapMaybe (overRow (sessionsKept lineages)) roots
        , silent = 0
        , older = 0
        , unreadable =
            genericLength (unreadRuns members)
        }
  where
    lineages = [lineage | Read lineage <- members]
    roots = usersRoots members

-- | The roots, and the runs below a user's root, that this kernel cannot read.
unreadRuns :: [Member] -> [RunId]
unreadRuns members =
    [run | Unread run <- members]
        <> concat [unread root | Read root <- members, usersOwn root]

{- | The report without the rows of the runs over for longer than
'overRowsKept', each such run counted as older.
-}
recent :: UTCTime -> Report -> Report
recent now full =
    full
        { rows = kept
        , older = full.older + genericLength (nub (map fst (mapMaybe overSince old)))
        }
  where
    (old, kept) = partition (any (isOld . snd) . overSince) full.rows
    isOld since = diffUTCTime now since > overRowsKept

-- | How long a run over keeps its rows in 'recent'.
overRowsKept :: NominalDiffTime
overRowsKept = 14 * nominalDay

-- | The run a row is of and when it got over, if it did.
overSince :: Row -> Maybe (RunId, UTCTime)
overSince = \case
    QuestionRow _ -> Nothing
    UnmovedRow _ -> Nothing
    PrRow _ Live _ -> Nothing
    PrRow root (Over _ since) _ -> Just (root.run, since)
    OverRow root _ _ since -> Just (root.run, since)

prRows :: [Member] -> [Row]
prRows members =
    [PrRow (rootOf root) (lifeOf root) pr.url | (root, pr) <- readyPrs members]

{- | The PRs the user's root runs hold, one each, for the root 'heldAcross'
gives it to: a merge any root logged holds.
-}
usersPrs :: [Member] -> [(Lineage, HeldPr)]
usersPrs = heldAcross . usersRoots

-- | Those of 'usersPrs' handed over ready.
readyPrs :: [Member] -> [(Lineage, HeldPr)]
readyPrs = filter ((== PrReady) . (.claim) . snd) . usersPrs

-- | None for an active run, nor for one led by a session of these, 'sessionsKept'.
overRow :: Set SessionId -> Lineage -> Maybe Row
overRow keep lineage = case lifeOf lineage of
    Live -> Nothing
    Over ending since
        | any ((`Set.member` keep) . (.session)) lead -> Nothing
        | otherwise -> Just (OverRow (rootOf lineage) lead ending since)
  where
    lead = leadOf lineage.logged

{- | The sessions not to archive: those that lead a run that goes on, whoever
started it, and those that ended already. A child run its root left unfinished
goes on no more once that root is over: its lead is the root's own subagent.
-}
sessionsKept :: [Lineage] -> Set SessionId
sessionsKept roots =
    Set.fromList (map (.session) (mapMaybe (leadOf . (.logged)) live))
        <> endedSessions (map (.logged) (concatMap everyRun roots))
  where
    live = goingOn (concatMap everyRun (goingOn roots))
    goingOn = filter (not . Fold.over . (.state))

isSilent :: UTCTime -> Lineage -> Bool
isSilent now lineage =
    not (Fold.over lineage.state)
        && null (openQuestions lineage)
        && null (unmoved lineage)
        && null unreadAtWork
        && diffUTCTime now (treeActivity lineage) > stallAfter
  where
    unreadAtWork =
        [ run
        | OpenChild _ open <- atWork lineage
        , RunChild run <- [open.child]
        , run `elem` unread lineage
        ]

-- | The newest 'lastActivity' of the run and the runs below it that were read.
treeActivity :: Lineage -> UTCTime
treeActivity lineage = maximum (map (lastActivity . (.logged)) (everyRun lineage))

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

lifeOf :: Lineage -> Life
lifeOf lineage = case Fold.standingOf lineage.state of
    RunActive -> Live
    RunFinished -> Over EndFinished since
    RunStopped _ -> Over EndStopped since
  where
    since = lastMoved lineage.logged
