{- | Whether chief may answer an agent's question alone, on proof. A quote of a
permission of the user's in force is enough for any open question. Any other
quote, of the user's own words or of a file on main, answers only some kinds,
and takes a blind second opinion that agrees. Pure: the caller reads the
evidence and words the refusal.

This checks chief's mistakes. It is no two-person control: chief spawns the
opinion and could type its hand-back.
-}
module Processes.Chief.Logic.ProvenAnswer (
    -- * What chief claims
    Claim (..),
    ClaimedSource (..),
    Picked,
    parsePicked,
    pickedText,

    -- * The judgment
    Evidence (..),
    Searched (..),
    planPath,
    planToConfirm,
    Proven (..),
    Refusal (..),
    NotOpen (..),
    prove,
    provable,
    launchedBy,
    answerable,
    openQuestion,
    waitingQuestion,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard, when)
import Data.Bifunctor (bimap, first)
import Data.Foldable (find, for_, toList)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (AgentRole (..))
import Engine.Run.Stored.Event (AgentLaunch (..))
import Engine.Run.Stored.Span (
    SpanEnding (..),
    SpanStart (..),
    TokenWord (ReadyWord),
 )
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (PermissionInstruction),
 )
import Facts.Questions.Api (QuestionEvent (RetaggedSecurity))
import Facts.Questions.Data.Derived.Pending (Pending (..), Waits (..))
import Facts.Questions.Data.Stored.Asking (Asker (Itself), Asking (..))
import Facts.Questions.Data.Stored.Decider (Proof (..), ProofSource (..))
import Facts.Questions.Data.Stored.Question (Kind (..), Question (..), passOn)
import Facts.Review.Logic.Verification (quotes)
import Numeric.Natural (Natural)
import Processes.Chief.Logic.Lineage (Lineage (..), everyRun, keptLines, unread)
import Processes.Chief.Logic.RelayedAnswer (askingOf)
import Processes.Chief.Logic.Waiting (Typed (..), TypedAnswer (..), wholeAnswer)
import Processes.Handbacks.Logic.Handback (lineOneWord, tokenPayload)
import Run.Caller (OwnRun (..), ownRun)
import Run.Event (
    Envelope (..),
    Event (OfQuestion),
    artifactsOf,
    endsOf,
    launches,
    spansOf,
 )
import Run.State (RunState (..), autonomousNow, pendingAt, rungOf)
import Shared.List (lastMaybe)
import Shared.Stored.Artifact (
    AbsPath,
    Artifact (File),
    FileArtifact (..),
    FileRef (..),
 )
import Shared.Stored.Artifact qualified as Artifact (FileKind (Plan))
import Shared.Stored.FilePath (FileAt (..), Path, lineFrom)
import Shared.Stored.Id (RunId, SessionId)
import Shared.Stored.PlanFile (PlanFile (..))
import Shared.Stored.QId (QId, qidText)
import Shared.Stored.Quote (Quote)
import Shared.Stored.StepArtifact (
    NonBlank,
    Repo,
    Sha,
    nonBlankText,
    parseNonBlank,
 )
import Shared.Stored.Text (oneLineText, verbatimText)

-- | The proof as chief types it.
data Claim = Claim
    { quote :: Quote
    , from :: ClaimedSource
    -- ^ Where it says the quote stands.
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
    , plan :: Maybe PlanFile
    -- ^ The file at the root's 'planPath', as it is now, if it reads.
    }

-- | Where to look for the quote.
data Searched
    = InstructedLines
    | -- | The file as the repo holds it at this commit of origin's main.
      FileLines Repo Sha Path FileAt
    | -- | A file not read yet, which holds no quote so far.
      FileUnread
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
    | -- | It is in triage, and its run may not send it up: its own agent answers it.
      AgentsOwn
    | -- | This run of the lineage holds the question as a kind only the user answers.
      UsersKind RunId Kind
    | -- | No second opinion on the question, as this run words it, has said anything.
      NoOpinion
    | -- | An opinion does not agree: its line 1, as received.
      NotAgreed Text
    | QuoteNotFound
    deriving stock (Eq, Show)

-- | Why a question waits for no answer.
data NotOpen
    = InTriage
    | -- | A park means "no answer yet", on purpose.
      Parked
    | -- | Answered or closed, or never asked in this run.
      Closed
    deriving stock (Eq, Show)

{- | The proof that this pick answers the question, or the first reason it does
not. A quote of a permission in force needs nothing more than an open question,
and one of the autonomous mode's line than a question that waits at all.
-}
prove :: Evidence unread -> QId -> Picked -> Quote -> Either Refusal Proven
prove evidence qid picked quote =
    case grantedLine
        (autonomousNow evidence.chief.state)
        instructions
        evidence.searched
        quote of
        Just (grant, n, line) -> do
            asking <- case grant of
                OpenOnly -> openQuestion evidence.root.state qid
                AnyWaiting -> waitingQuestion evidence.root.state qid
            let plan = planToConfirm evidence.root asking *> evidence.plan
            pure (proven (maybe (InstructedLine n) (PermittedPlan n) plan) line Nothing)
        Nothing -> do
            -- First, as every other refusal sends chief to the user, whose words are refused in triage too.
            when (openQuestion evidence.root.state qid == Left (NotWaiting InTriage)) $
                Left (NotWaiting InTriage)
            launchedBy
                (launches (map (.event) (keptLines evidence.chief)))
                (`ownRun` evidence.startedThere)
                evidence.root
            asking <- answerable evidence.root qid
            opinion <- agreedOpinion evidence.chief asking.question picked
            (foundIn, line) <-
                maybe
                    (Left QuoteNotFound)
                    Right
                    (findQuote quote (linesOf instructions evidence.searched))
            pure (proven foundIn line (Just opinion))
  where
    instructions = evidence.chief.state.instructions
    proven foundIn line opinion =
        Proven (Proof evidence.chief.state.run foundIn quote opinion) line

-- | The question of this root run, if proof with no permission may answer it: a watch offers no other on proof.
answerable :: Lineage -> QId -> Either Refusal Asking
answerable root qid = do
    for_ (NonEmpty.nonEmpty (unread root)) (Left . BelowUnread)
    asking <- openQuestion root.state qid
    for_ (usersKind root qid) (Left . uncurry UsersKind)
    pure asking

-- | Where the root's plan is, by the plan file it logged last.
planPath :: Lineage -> Maybe AbsPath
planPath root =
    lastMaybe
        [ file.ref.path
        | (_, File file) <- artifactsOf (keptLines root)
        , Artifact.Plan <- [file.kind]
        ]

-- | Where the plan is that this question asks to confirm: the root's own confirm, with a plan logged.
planToConfirm :: Lineage -> Asking -> Maybe AbsPath
planToConfirm root asking = do
    guard (asking.from == Itself && asking.question.kind == Confirm)
    planPath root

-- | Which waiting questions a line of the user's lets chief answer.
data Grant
    = -- | A permission: a question the user is asked now.
      OpenOnly
    | -- | The autonomous mode: a parked one, and one its agent has yet to send up, too.
      AnyWaiting

{- | The first line in force that holds the quote and grants an answer, the
mode's searched first. No other kind is searched, so a goal or a rule in the
same words hides none.
-}
grantedLine ::
    -- | The seq of the autonomous mode's line in force.
    Maybe Natural ->
    Map Natural Instruction ->
    Searched ->
    Quote ->
    Maybe (Grant, Natural, Text)
grantedLine mode instructions searched quote = case searched of
    InstructedLines ->
        granted AnyWaiting (\n _ -> Just n == mode)
            <|> granted OpenOnly (\_ instruction -> instruction.kind == PermissionInstruction)
    FileLines {} -> Nothing
    FileUnread -> Nothing
  where
    granted grant grants =
        (\(n, line) -> (grant, n, line))
            <$> findQuote quote (instructedLines (Map.filterWithKey grants instructions))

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

{- | The question, if chief may answer it in the autonomous mode: open, parked,
or in triage where its run may send it up, its plan confirmed or not.
-}
waitingQuestion :: RunState -> QId -> Either Refusal Asking
waitingQuestion state qid = case pendingAt state qid of
    Nothing -> Left (NotWaiting Closed)
    Just pending -> case pending.waits of
        ForTriage ->
            bimap
                (const AgentsOwn)
                (const pending.asking)
                (passOn (rungOf state) pending.asking.question.kind pending.asking.question)
        ForLater _ -> Right pending.asking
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
                <> [ Security
                   | OfQuestion (RetaggedSecurity raised) <- map (.event) kept
                   , raised == qid
                   ]
        , not (provable kind)
        ]

-- | Whether proof may answer a question of this kind, where no permission covers it.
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
        ( all ((`notElem` ['0' .. '9']) . fst)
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
