{- | What @state chief watch@ prints: one line per row, its first cell the
row's kind, as "State.Cli.Render.Waiting" prints the rows the two share. The
lines are sorted, so the same rows always print and digest the same.
-}
module State.Cli.Render.Snapshot (
    Printed (..),
    printed,
    Digest,
    parseDigest,
    stateName,
    stateDetail,
    help,
) where

import Data.Char (isDigit)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import State.Artifact (sha256Of, sha256Text)
import State.Cli.Render.Waiting (
    Column (..),
    cellsOf,
    described,
    of',
    rootColumns,
    sessionColumn,
 )
import State.Cli.Render.Waiting qualified as Waiting (rows)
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
import State.Show (timeText, tshow)
import State.Step.Artifact (repoText, shortSha, urlText)

-- | A snapshot's text, its last line @snapshot \<digest\>@, and that digest.
data Printed = Printed {digest :: Digest, text :: Text}
    deriving stock (Eq, Show)

-- | Names a snapshot: the first 16 hex digits of the SHA-256 of its lines.
newtype Digest = Digest Text
    deriving stock (Eq, Show)

parseDigest :: Text -> Maybe Digest
parseDigest raw
    | Text.length raw == digestLength && Text.all hex raw = Just (Digest raw)
    | otherwise = Nothing
  where
    hex c = isDigit c || (c >= 'a' && c <= 'f')

{- | The snapshot in this encoding of lines, 'Effects.Log.terminalLines': passed
in, since only the shell may name an effect's module.
-}
printed :: ([[Maybe Text]] -> Text) -> Snapshot -> Printed
printed encoded snapshot =
    Printed (Digest digest) (body <> encoded [[Just "snapshot", Just digest]])
  where
    body = encoded (sort (rows snapshot))
    digest = Text.take digestLength (sha256Text (sha256Of (encodeUtf8 body)))

digestLength :: Int
digestLength = 16

rows :: Snapshot -> [[Maybe Text]]
rows snapshot =
    noApprover
        <> Waiting.rows snapshot.waiting
        <> [Just (stateName row.state) : cellsOf pullColumns row | row <- snapshot.pulls]
        <> [[Just mainRedKind, Just (repoText repo)] | repo <- snapshot.redMains]
        <> [[Just "not_found", Just (tshow snapshot.notFound)] | snapshot.notFound > 0]
  where
    noApprover = case snapshot.approver of
        Approver _ -> []
        NoApprover why -> [[Just "approver", Just "none", Just (whyText why)]]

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
    [ "question, parked, unmoved, finished, stopped, unreadable: as `state report waiting` prints them, with no transcript."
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
    , "not_found: how many PRs handed over GitHub does not show this account."
    , "snapshot: the digest of the lines above, always last."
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
    -- A new approval may let a changed head merge, and new words may object: each must change the digest.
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
