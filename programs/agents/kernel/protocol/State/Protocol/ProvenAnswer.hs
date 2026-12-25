{- | Whether chief may answer an agent's question alone, on proof: a quote of
the user's own words or of a file on main, and a blind second opinion that
agrees. The confirm of an engineer's own plan takes only a quote of a permission
of the user's. Pure: the caller reads the evidence and words the refusal.

This checks chief's mistakes. It is no two-person control: chief spawns the
opinion and could type its hand-back.
-}
module State.Protocol.ProvenAnswer (
    -- * What chief claims
    Claim (..),
    ClaimedSource (..),
    Picked,
    parsePicked,
    pickedText,

    -- * The judgment
    Evidence (..),
    Searched (..),
    PlanUnread (..),
    planPath,
    Proven (..),
    Refusal (..),
    NotOpen (..),
    prove,
    provable,
    launchedBy,
    Needs (..),
    answerable,
) where

import Control.Monad (when)
import Data.Bifunctor (first)
import Data.Foldable (find, for_, toList)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import State.Artifact (
    AbsPath,
    Artifact (File),
    FileArtifact (..),
    FileRef (..),
    Sha256,
 )
import State.Artifact qualified as Artifact (FileKind (Plan))
import State.Category.Step (stepName)
import State.FlowName (LedFlow (Engineer))
import State.List (lastMaybe)
import State.Protocol.Caller (OwnRun (..), ownRun)
import State.Protocol.Handback (lineOneWord, tokenPayload)
import State.Protocol.Lineage (Lineage (..), everyRun, keptLines, unread)
import State.Protocol.RelayedAnswer (askingOf)
import State.Protocol.Waiting (Typed (..), TypedAnswer (..), wholeAnswer)
import State.Review.Finding (FileAt (..), Path, lineFrom)
import State.Review.Verification (Quote, quotes)
import State.Run.Ask (Kind (..), QId, Question (..), oneLineText, qidText)
import State.Run.ChiefEvent (PlanFile (..))
import State.Run.Event (
    AgentLaunch (..),
    AgentRole (..),
    Asker (Itself),
    Asking (..),
    Envelope (..),
    Event (RetaggedSecurity),
    Instruction (..),
    InstructionKind (PermissionInstruction),
    Proof (..),
    ProofSource (..),
    Repo,
    RunFlow (Leads),
    RunId,
    SessionId,
    Sha,
    SpanEnding (..),
    SpanStart (..),
    Start (..),
    TokenWord (ReadyWord),
    artifactsOf,
    endsOf,
    launches,
    spansOf,
    verbatimText,
 )
import State.Run.Fold (
    Pending (..),
    RunState (..),
    Waits (..),
    askedAt,
    pendingAt,
 )
import State.Step.Artifact (NonBlank, nonBlankText, parseNonBlank)
import State.Step.Plan qualified as Plan (Sing (Confirm))

-- | The proof as chief types it.
data Claim = Claim
    { quote :: Quote
    , from :: ClaimedSource
    -- ^ Where it says the quote stands.
    , planRead :: Maybe Sha256
    -- ^ The digest of the plan it read, which only a plan's confirm takes.
    }
    deriving stock (Eq, Show)

data ClaimedSource
    = -- | A line of the user's own words, in force in chief's run.
      UsersOwnLine
    | -- | A file of the asked run's repo on origin's main, from the repo's top.
      FileOnMain Path
    deriving stock (Eq, Show)

-- | The label of the option chief picks: one line, not blank, trimmed.
newtype Picked = Picked NonBlank
    deriving stock (Eq, Show)

parsePicked :: Text -> Maybe Picked
parsePicked = fmap Picked . parseNonBlank . Text.strip

pickedText :: Picked -> Text
pickedText (Picked label) = nonBlankText label

-- | What the caller read to judge a claim on a question of this root run.
data Evidence unread = Evidence
    { chief :: Lineage
    , root :: Lineage
    , startedThere :: [Either unread Envelope]
    {- ^ The first event of each run that the session of the root's first line
    started or bound, oldest first, as 'ownRun' takes them.
    -}
    , searched :: Searched
    , plan :: Either PlanUnread PlanFile
    -- ^ The file at the root's 'planPath', as it is now.
    }

-- | Where to look for the quote.
data Searched
    = InstructedLines
    | -- | The file as the repo holds it at this commit of origin's main.
      FileLines Repo Sha Path FileAt
    | -- | A file not read yet, which holds no quote so far.
      FileUnread
    deriving stock (Eq, Show)

data PlanUnread
    = -- | The root logged no plan file.
      NotRegistered
    | Unreadable AbsPath
    deriving stock (Eq, Show)

-- | The proof, and the whole line its quote stands on.
data Proven = Proven {proof :: Proof, line :: Text}
    deriving stock (Eq, Show)

data Refusal
    = -- | No agent chief launched started the root run for itself.
      NotLaunchedByChief
    | -- | A run of the root's session does not read, so its own run is not known.
      LaunchUnread
    | -- | These runs below the root do not read: one may hold the question as another kind.
      BelowUnread (NonEmpty RunId)
    | NotWaiting NotOpen
    | -- | This run of the lineage holds the question as a kind only the user answers.
      UsersKind RunId Kind
    | -- | No second opinion on the question, as this run words it, has said anything.
      NoOpinion
    | -- | An opinion does not agree: its line 1, as received.
      NotAgreed Text
    | QuoteNotFound
    | -- | No line of a permission in force holds the quote a plan's confirm needs.
      NoPermission
    | -- | A plan's confirm rests on a permission, never on a file.
      FileForPlan
    | PlanNotRead PlanUnread
    | -- | The plan is not the one chief read, by the digest it gave, or it gave none.
      PlanNotAsRead (Maybe Sha256) PlanFile
    | -- | A plan's digest on a question that confirms no plan.
      NoPlanConfirm
    deriving stock (Eq, Show)

-- | Why a question waits for no answer.
data NotOpen
    = InTriage
    | -- | A park means "no answer yet", on purpose.
      Parked
    | -- | Answered or closed, or never asked in this run.
      Closed
    deriving stock (Eq, Show)

-- | The proof that this pick answers the question, or the first reason it does not.
prove ::
    Evidence unread ->
    QId ->
    Picked ->
    Quote ->
    Maybe Sha256 ->
    Either Refusal Proven
prove evidence qid picked quote planRead = do
    launchedBy
        (launches (map (.event) (keptLines evidence.chief)))
        (`ownRun` evidence.startedThere)
        evidence.root
    (asking, needs) <- answerable evidence.root qid
    let opined = agreedOpinion evidence.chief asking.question picked
        proven foundIn line opinion =
            Proven (Proof evidence.chief.state.run foundIn quote opinion) line
    case needs of
        PermissionLine -> do
            (n, line) <- permissionLine instructions evidence.searched quote
            opinion <- opined
            plan <- first PlanNotRead evidence.plan
            when (planRead /= Just plan.sha256) (Left (PlanNotAsRead planRead plan))
            pure (proven (PermittedPlan n plan) line opinion)
        AnyLine -> do
            when (isJust planRead) (Left NoPlanConfirm)
            opinion <- opined
            (foundIn, line) <-
                maybe
                    (Left QuoteNotFound)
                    Right
                    (findQuote quote (linesOf instructions evidence.searched))
            pure (proven foundIn line opinion)
  where
    instructions = evidence.chief.state.instructions

-- | Where the quote for chief's own answer must stand.
data Needs = PermissionLine | AnyLine
    deriving stock (Bounded, Enum, Eq, Show)

-- | The question of this root run, if proof may answer it whatever the proof is: a watch offers no other.
answerable :: Lineage -> QId -> Either Refusal (Asking, Needs)
answerable root qid = do
    for_ (NonEmpty.nonEmpty (unread root)) (Left . BelowUnread)
    asking <- openQuestion root.state qid
    if confirmsPlan root.state asking
        then Right (asking, PermissionLine)
        else case usersKind root qid of
            Just (run, kind) -> Left (UsersKind run kind)
            Nothing -> Right (asking, AnyLine)

-- | Where the root's plan is, by the plan file it logged last.
planPath :: Lineage -> Maybe AbsPath
planPath root =
    lastMaybe
        [ file.ref.path
        | (_, File file) <- artifactsOf (keptLines root)
        , Artifact.Plan <- [file.kind]
        ]

{- | Whether this is an engineer's own confirm of the plan it presents now: it
stands at its confirm, and asked there since it last moved. A raise to Security
makes the question another kind.
-}
confirmsPlan :: RunState -> Asking -> Bool
confirmsPlan state asking =
    state.start.flow == Leads Engineer
        && asking.from == Itself
        && asking.question.kind == Confirm
        && askedAt state == stepName Plan.Confirm
        && asking.question.qid `elem` map (.qid) state.askedHere

{- | The first line of a permission in force that holds the quote. Only
permissions are searched, so a goal or a rule in the same words hides none.
-}
permissionLine ::
    Map Natural Instruction -> Searched -> Quote -> Either Refusal (Natural, Text)
permissionLine instructions searched quote = case searched of
    InstructedLines ->
        maybe
            (Left NoPermission)
            Right
            (findQuote quote (instructedLines (Map.filter permits instructions)))
    FileLines {} -> Left FileForPlan
    FileUnread -> Left FileForPlan
  where
    permits instruction = instruction.kind == PermissionInstruction

{- | The root is the run one of these launched sessions started for itself, by
the own run of each session. One it only bound, or a later one, is not chief's
to answer or to revive unasked.
-}
launchedBy ::
    [AgentLaunch] -> (SessionId -> OwnRun) -> Lineage -> Either Refusal ()
launchedBy launched own root =
    case find (`elem` map (.session) launched) (NonEmpty.head root.logged).session of
        Nothing -> Left NotLaunchedByChief
        Just session -> case own session of
            OwnRun run
                | run == root.state.run -> Right ()
                | otherwise -> Left NotLaunchedByChief
            NoOwnRun -> Left NotLaunchedByChief
            OwnRunUnread -> Left LaunchUnread

openQuestion :: RunState -> QId -> Either Refusal Asking
openQuestion state qid = case pendingAt state qid of
    Nothing -> Left (NotWaiting Closed)
    Just pending -> case pending.waits of
        ForTriage -> Left (NotWaiting InTriage)
        ForLater _ -> Left (NotWaiting Parked)
        ForAnswer -> Right pending.asking

{- | The first run of the lineage that holds the question as a kind only the
user answers. The kind it was asked as and a raise to Security both count,
open there or closed: a kind may be raised or lowered on the way up.
-}
usersKind :: Lineage -> QId -> Maybe (RunId, Kind)
usersKind root qid =
    listToMaybe
        [ (held.state.run, kind)
        | held <- everyRun root
        , let kept = keptLines held
        , kind <-
            [asking.question.kind | Just asking <- [askingOf kept qid]]
                <> [Security | RetaggedSecurity raised <- map (.event) kept, raised == qid]
        , not (provable kind)
        ]

-- | Whether proof may answer a question of this kind, but for the confirm 'confirmsPlan' names.
provable :: Kind -> Bool
provable = \case
    Pick -> True
    Design -> True
    Scope -> True
    Fact -> False
    Confirm -> False
    Security -> False
    Stuck -> False

{- | The seq of the newest opinion on the question, when every one that said
something agrees. All must, so chief cannot ask until one does. An objection
counts though chief voided its line; a voided agreement proves nothing. The
kept lines are judged too: a voided hand-back no longer replaces the message
its agent closed with.
-}
agreedOpinion :: Lineage -> Question -> Picked -> Either Refusal Natural
agreedOpinion chief question picked = do
    for_
        ( find
            (not . agrees)
            (map snd (opinionsOn question (toList chief.logged) <> kept))
        )
        $ Left . NotAgreed . Text.takeWhile (/= '\n')
    maybe (Left NoOpinion) (Right . maximum) (NonEmpty.nonEmpty (map fst kept))
  where
    kept = opinionsOn question (keptLines chief)
    -- Line 1 as text: a hand-back with no token is stored as ready.
    agrees message = case (lineOneWord message, wholeAnswer <$> tokenPayload message) of
        (Just ReadyWord, Just (Right (TypedAnswer (TypedQId qid) answer))) ->
            qid == question.qid && Text.strip (verbatimText answer) == pickedText picked
        _ -> False

{- | What the second opinions asked on this question said, each with the seq of
its line: every hand-back, or the message an agent closed with where no
hand-back replaced it. Each one, not a span's 'lastEnd': once chief voids a
hand-back, the span takes another.
-}
opinionsOn :: Question -> [Envelope] -> [(Natural, Text)]
opinionsOn question logged =
    [ (at, message)
    | (spanId, start) <- spansOf logged
    , start.role == AgentRole "second-opinion"
    , asksIt start.brief
    , let ends = endsOf logged spanId
    , (at, ending) <- ends
    , Just message <- [saidBy at ending [n | (n, WithHandback _ _) <- ends]]
    ]
  where
    saidBy at ending handedBack = case ending of
        WithHandback _ message -> Just message
        NoHandback closing
            | any (> at) handedBack -> Nothing
            | otherwise -> closing
    -- The question's own line, so an opinion on reworded options binds nothing.
    asksIt brief =
        oneLineText question.text `Text.isInfixOf` brief
            && qidText question.qid `named` brief

-- | Whether the text holds this question id in full: @r1:5@ is not in @r1:52@.
named :: Text -> Text -> Bool
named qid text =
    any
        ( maybe True ((`notElem` ['0' .. '9']) . fst)
            . Text.uncons
            . Text.drop (Text.length qid)
            . snd
        )
        (Text.breakOnAll qid text)

-- | The lines a quote may stand on, each with the source it proves.
linesOf :: Map Natural Instruction -> Searched -> [(ProofSource, Text)]
linesOf instructions = \case
    InstructedLines -> map (first InstructedLine) (instructedLines instructions)
    FileLines repo sha path file ->
        [ (RepoFile repo sha path line, text)
        | (line, text) <- zip (mapMaybe lineFrom [1 ..]) (textOf file)
        ]
    FileUnread -> []
  where
    textOf = \case
        Absent -> []
        Present texts -> texts

-- | Every line of these instructions, oldest first, with its instruction's seq.
instructedLines :: Map Natural Instruction -> [(Natural, Text)]
instructedLines instructions =
    [ (n, text)
    | (n, instruction) <- Map.toList instructions
    , text <- Text.lines (verbatimText instruction.text)
    ]

-- | The first line that holds the quote, with where it stands.
findQuote :: Quote -> [(a, Text)] -> Maybe (a, Text)
findQuote quote = find ((quote `quotes`) . snd)
