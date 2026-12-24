{- | Whether chief may answer an agent's question alone, on proof: a quote of
the user's own words or of a file on main, and a blind second opinion that
agrees. Pure: the caller reads the evidence and words the refusal.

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
    Proven (..),
    Refusal (..),
    NotOpen (..),
    prove,
) where

import Data.Foldable (find, for_, toList)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import State.Protocol.Caller (OwnRun (..), ownRun)
import State.Protocol.Handback (lineOneWord, tokenPayload)
import State.Protocol.Lineage (Lineage (..), everyRun, keptLines, unread)
import State.Protocol.RelayedAnswer (askingOf)
import State.Protocol.Waiting (Typed (..), TypedAnswer (..), wholeAnswer)
import State.Review.Finding (FileAt (..), Path, lineFrom)
import State.Review.Verification (Quote, quotes)
import State.Run.Ask (Kind (..), QId, Question (..), oneLineText, qidText)
import State.Run.Event (
    AgentLaunch (..),
    AgentRole (..),
    Asking (..),
    Envelope (..),
    Event (RetaggedSecurity, SpanEnded),
    Instruction (..),
    Proof (..),
    ProofSource (..),
    Repo,
    RunId,
    Sha,
    SpanEnding (..),
    SpanStart (..),
    TokenWord (ReadyWord),
    launches,
    spansOf,
    verbatimText,
 )
import State.Run.Fold (Pending (..), RunState (..), Waits (..), pendingAt)
import State.Step.Artifact (NonBlank, nonBlankText, parseNonBlank)

-- | The proof as chief types it: a quote, and where it says the quote stands.
data Claim = Claim {quote :: Quote, from :: ClaimedSource}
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
    }

-- | Where to look for the quote.
data Searched
    = InstructedLines
    | -- | The file as the repo holds it at this commit of origin's main.
      FileLines Repo Sha Path FileAt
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
prove :: Evidence unread -> QId -> Picked -> Quote -> Either Refusal Proven
prove evidence qid picked quote = do
    launchedByChief evidence.chief evidence.root evidence.startedThere
    for_ (NonEmpty.nonEmpty (unread evidence.root)) (Left . BelowUnread)
    question <- openQuestion evidence.root.state qid
    for_ (usersKind evidence.root qid) (Left . uncurry UsersKind)
    opinion <- agreedOpinion evidence.chief question picked
    (foundIn, line) <-
        maybe
            (Left QuoteNotFound)
            Right
            (findQuote quote (linesOf evidence.chief.state.instructions evidence.searched))
    pure (Proven (Proof evidence.chief.state.run foundIn quote opinion) line)

{- | The root is the run a launched session started for itself. One it only
bound, or a later one, is not chief's to answer.
-}
launchedByChief ::
    Lineage -> Lineage -> [Either unread Envelope] -> Either Refusal ()
launchedByChief chief root startedThere =
    case find (`elem` launched) (NonEmpty.head root.logged).session of
        Nothing -> Left NotLaunchedByChief
        Just session -> case ownRun session startedThere of
            OwnRun run
                | run == root.state.run -> Right ()
                | otherwise -> Left NotLaunchedByChief
            NoOwnRun -> Left NotLaunchedByChief
            OwnRunUnread -> Left LaunchUnread
  where
    launched = map (.session) (launches (map (.event) (keptLines chief)))

openQuestion :: RunState -> QId -> Either Refusal Question
openQuestion state qid = case pendingAt state qid of
    Nothing -> Left (NotWaiting Closed)
    Just pending -> case pending.waits of
        ForTriage -> Left (NotWaiting InTriage)
        ForLater _ -> Left (NotWaiting Parked)
        ForAnswer -> Right pending.asking.question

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

-- | Whether proof may answer a question of this kind.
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
    , let ends =
            [ (line.seq, ending)
            | line <- logged
            , SpanEnded ended ending _ _ <- [line.event]
            , ended == spanId
            ]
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
    InstructedLines ->
        [ (InstructedLine n, text)
        | (n, instruction) <- Map.toList instructions
        , text <- Text.lines (verbatimText instruction.text)
        ]
    FileLines repo sha path file ->
        [ (RepoFile repo sha path line, text)
        | (line, text) <- zip (mapMaybe lineFrom [1 ..]) (textOf file)
        ]
  where
    textOf = \case
        Absent -> []
        Present texts -> texts

-- | The first line that holds the quote.
findQuote :: Quote -> [(ProofSource, Text)] -> Maybe (ProofSource, Text)
findQuote quote = find ((quote `quotes`) . snd)
