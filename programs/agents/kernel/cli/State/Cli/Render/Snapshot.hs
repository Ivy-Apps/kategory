{- | What @state chief watch@ prints: one line per row, its first cell the
row's kind ("State.Cli.Render.Waiting"). The lines are sorted, so the same rows always print the same.
-}
module State.Cli.Render.Snapshot (
    Line (..),
    LineHash,
    printed,
    Digest,
    digestOf,
    digestLine,
    parseDigest,
    digestRule,
    stateName,
    stateDetail,
    help,
) where

import Data.Char (isDigit)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import State.Artifact (sha256Of, sha256Text)
import State.Cli.Render.Waiting (
    Column (..),
    cellsOf,
    described,
    endingText,
    of',
    questionHelp,
    questionRow,
    rootColumns,
    sessionColumn,
 )
import State.Protocol.Pull (
    Approval (..),
    Approver (..),
    Block (..),
    Hold (..),
    PullState (..),
    WhyNoApprover (..),
    lastTouched,
 )
import State.Protocol.Snapshot (PullRow (..), Snapshot (..))
import State.Protocol.Waiting (OverRun (..))
import State.Show (timeText, tshow)
import State.Step.Artifact (repoText, shortSha, urlText)

-- | One line of a snapshot, its newline included.
data Line = Line {hash :: LineHash, text :: Text}
    deriving stock (Eq, Show)

-- | Names a line: the first 'hashLength' hex digits of its SHA-256.
newtype LineHash = LineHash Text
    deriving stock (Eq, Ord, Show)

-- | The lines a chief has seen.
type Digest = Set LineHash

{- | The snapshot's lines in this encoding, 'Effects.Log.terminalLines': passed
in, since only the shell may name an effect's module.
-}
printed :: ([[Maybe Text]] -> Text) -> Snapshot -> [Line]
printed encoded = map (line . encoded . pure) . sort . rows
  where
    line text = Line {hash = hashOf text, text}
    hashOf = LineHash . Text.take hashLength . sha256Text . sha256Of . encodeUtf8

digestOf :: [Line] -> Digest
digestOf = Set.fromList . map (.hash)

-- | The line that ends what a watch prints, in the same encoding: @snapshot \<digest\>@.
digestLine :: ([[Maybe Text]] -> Text) -> Digest -> Text
digestLine encoded digest = encoded [[Just "snapshot", Just shown]]
  where
    shown
        | Set.null digest = noLines
        | otherwise = Text.concat [hash | LineHash hash <- Set.toAscList digest]

-- | Reads back the digest of a 'digestLine'.
parseDigest :: Text -> Maybe Digest
parseDigest raw
    | raw == noLines = Just Set.empty
    | Text.null raw = Nothing
    | otherwise = Set.fromList <$> traverse lineHash (Text.chunksOf hashLength raw)
  where
    lineHash chunk
        | Text.length chunk == hashLength && Text.all hex chunk = Just (LineHash chunk)
        | otherwise = Nothing
    hex c = isDigit c || (c >= 'a' && c <= 'f')

-- | What 'parseDigest' takes, for a refusal.
digestRule :: Text
digestRule =
    "a digest is the last cell of a `snapshot` line: "
        <> tshow hashLength
        <> " hex digits per line seen, or `"
        <> noLines
        <> "`"

hashLength :: Int
hashLength = 8

-- | The digest of no line. A word, since an empty argument would read as no digest.
noLines :: Text
noLines = "none"

rows :: Snapshot -> [[Maybe Text]]
rows snapshot =
    noApprover
        <> map questionRow snapshot.questions
        <> [Just (endingText run.ending) : cellsOf overColumns run | run <- snapshot.over]
        <> [Just (stateName row.state) : cellsOf pullColumns row | row <- snapshot.pulls]
        <> [[Just mainRedKind, Just (repoText repo)] | repo <- snapshot.redMains]
        <> [[Just "not_found", Just (urlText url)] | url <- snapshot.notFound]
  where
    noApprover = case snapshot.approver of
        Approver _ -> []
        NoApprover why -> [[Just "approver", Just "none", Just (whyText why)]]

overColumns :: [Column OverRun]
overColumns = map (of' (.root)) rootColumns <> [of' (.session) sessionColumn]

pullColumns :: [Column PullRow]
pullColumns =
    map (of' (.root)) rootColumns
        <> [ of' (.session) sessionColumn
           , Column "url" (Just . urlText . (.url))
           , Column "head" (Just . shortSha . (.head))
           , Column "detail" (stateDetail . (.state))
           ]

-- | Each kind of line: its columns in order, and what it says.
help :: [Text]
help =
    [ questionHelp
    , described (map endingText [minBound ..]) overColumns
        <> " The run is over, its session still open and leading no other run that goes on."
    , described
        [ mergedKind
        , conflictingKind
        , redKind
        , changesRequestedKind
        , commentedKind
        , checkMissingKind
        , readyKind
        , blockedKind
        , heldKind
        , approvedKind
        ]
        pullColumns
        <> " Where a PR handed over stands on GitHub. The detail names the checks of red and check_missing, says when the approver last wrote on one of changes_requested or commented, why one is blocked or held, and which commit was approved and when words last came with it. Only an approved one can be merged."
    , mainRedKind <> ": repo. Its default branch has a failed check."
    , "approver: none, why. Nobody's approval counts, so nothing can be merged."
    , "not_found: url. GitHub does not show this account this PR handed over."
    , "snapshot: the digest for the next watch. It holds "
        <> tshow hashLength
        <> " hex digits for each line printed so far that still stands, or is `"
        <> noLines
        <> "`."
    ]

-- The kinds of a PR's row, which the help lists and a state is named by.
mergedKind
    , conflictingKind
    , redKind
    , changesRequestedKind
    , commentedKind
    , checkMissingKind
    , readyKind
    , blockedKind
    , mainRedKind
    , heldKind
    , approvedKind ::
        Text
mergedKind = "merged"
conflictingKind = "conflicting"
redKind = "red"
changesRequestedKind = "changes_requested"
commentedKind = "commented"
checkMissingKind = "check_missing"
readyKind = "ready"
blockedKind = "blocked"
mainRedKind = "main_red"
heldKind = "held"
approvedKind = "approved"

-- | The state's name: the kind of its row, for each state that has one.
stateName :: PullState -> Text
stateName = \case
    Merged _ -> mergedKind
    Closed -> "closed"
    OtherBase -> "other_base"
    Draft -> "draft"
    Conflicting -> conflictingKind
    Red _ -> redKind
    ChangesRequested _ -> changesRequestedKind
    Commented _ -> commentedKind
    ChecksRunning -> "checks_running"
    CheckMissing _ -> checkMissingKind
    Ready -> readyKind
    Blocked _ -> blockedKind
    Held _ -> heldKind
    Approved {} -> approvedKind

-- | What the state's name leaves out.
stateDetail :: PullState -> Maybe Text
stateDetail = \case
    Red checks -> Just (listed checks)
    CheckMissing checks -> Just (listed checks)
    ChangesRequested wrote -> Just (timeText wrote)
    Commented wrote -> Just (timeText wrote)
    Blocked block -> Just (blockText block)
    Held hold -> Just (holdText hold)
    -- A new approval may let a changed head merge, and new words may object: each must change the line.
    Approved approval words' ->
        Just (shortSha approval.commit <> foldMap wordsNote (NonEmpty.nonEmpty words'))
    Merged _ -> Nothing
    Closed -> Nothing
    OtherBase -> Nothing
    Draft -> Nothing
    Conflicting -> Nothing
    ChecksRunning -> Nothing
    Ready -> Nothing
  where
    -- Sorted: GitHub promises no order.
    listed :: NonEmpty Text -> Text
    listed = Text.intercalate ", " . sort . NonEmpty.toList
    wordsNote words' = ", with words, last at " <> timeText (maximum (fmap lastTouched words'))

blockText :: Block -> Text
blockText = \case
    BehindMain -> "behind main"
    ByRule -> "a rule of the repository"

holdText :: Hold -> Text
holdText = \case
    SomeoneAtWork -> "someone is at work"
    RunUnreadable -> "a run cannot be read"
    SessionUnreadable -> "a session cannot be read"

whyText :: WhyNoApprover -> Text
whyText = \case
    NotNamed -> "not named"
    NotOneLogin -> "not one login"
    IsTheAgent -> "is the agents' own account"
