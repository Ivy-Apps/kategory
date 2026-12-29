{- | The resume packet's tiers, printed from its index
("Processes.Handover.Logic.Packet"): core in full, each useful item a line
with the command that loads it, the archive a count, and the rule for loading
them. And the latest handover, core's own fact of this feature.

A @pathWord@ argument prints a path as one word of a shell line.
-}
module Processes.Handover.View.Packet (
    coreTier,
    usefulTier,
    archiveTier,
    loadingRule,
    itemLoad,
    handover,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Engine.Graph.Stored.AgentRole (roleText)
import Engine.Run.Codec (handoverReasonText)
import Numeric.Natural (Natural)
import Processes.Handover.Data.Derived.Packet (
    Cost (..),
    Digest (..),
    Freshness (..),
    Item (..),
    ItemRef (..),
    Note (..),
    Span (..),
    costTokens,
    itemSeq,
 )
import Processes.Handover.Data.Stored.Handover (Handover (..))
import Processes.Handover.Data.Stored.SelfResume (Tokens (..))
import Processes.Handover.Logic.Packet (
    big,
    bigCutoff,
    coreBudget,
    coreTokens,
    cost,
    digestLabel,
    fileCost,
    overBudget,
 )
import Processes.Handover.View.Context (tokensText)
import Shared.Artifact (Blob (..))
import Shared.Layout (block, table)
import Shared.Show (quoted, sqlLoad, sqlText)
import Shared.Stored.Artifact (
    FileArtifact (..),
    FileRef (..),
    absPathText,
    fileKindText,
    snapshotted,
    uriText,
    urlKindText,
 )
import Shared.Stored.Artifact qualified as Artifact
import Shared.Stored.Id (RunId, SpanId (..), numberedText, runIdText)
import Shared.Stored.RunLabel (runLabelText)
import Shared.Stored.Text (verbatimText)
import Shared.Stored.Tier (Tier (..), tierFlag, tierPriority, tierText)
import Shared.Stored.Words (tshow)
import System.FilePath (takeFileName)

{- | Core, in full: the kernel facts, then each core item, then, past the
soft budget, the items to demote, each with the command that does.
-}
coreTier ::
    (FilePath -> Text) ->
    RunId ->
    -- | The stored bytes of each core file, by its seq.
    Map Natural Blob ->
    [Item] ->
    -- | The kernel facts' lines.
    [Text] ->
    -- | What those lines cost.
    Tokens ->
    [Text]
coreTier pathWord run bodies items facts factsCost =
    [ ""
    , tierTitle Core
        <> ": printed below, "
        <> tokensText (coreTokens factsCost items)
        <> " tok"
    ]
        <> facts
        <> foldMap (coreItem pathWord run bodies) [item | item <- items, item.tier == Core]
        <> foldMap demotions (nonEmpty (overBudget factsCost items))

-- | The items to demote, each with its cost and the command that does.
demotions :: NonEmpty Item -> [Text]
demotions demoted =
    ( "core is over its soft budget of "
        <> tokensText coreBudget
        <> " tok. Demote what you do not need now:"
    )
        : map ("  " <>) (table (map row (toList demoted)))
  where
    row item =
        [ itemName item.ref
        , costText item.cost
        , "state retier " <> tshow (itemSeq item.ref) <> " " <> tierFlag Useful
        ]

{- | A core item in full: a note's text, a file's stored bytes, a URL. A file
whose bytes the run never stored prints its line and the command that loads it.
Its digests follow, a line each.
-}
coreItem :: (FilePath -> Text) -> RunId -> Map Natural Blob -> Item -> [Text]
coreItem pathWord run bodies item =
    coreBody pathWord run bodies item
        <> table (map (digestRow pathWord run) item.digests)

coreBody :: (FilePath -> Text) -> RunId -> Map Natural Blob -> Item -> [Text]
coreBody pathWord run bodies item = case item.ref of
    NoteItem n note ->
        block
            ( "note "
                <> quoted note.topic
                <> bigMark item.cost
                <> " "
                <> numberedText run n
                <> ":"
            )
            note.text
    FileItem n file -> case Map.lookup n bodies of
        Just (Blob bytes) ->
            block
                ( Text.unwords
                    [ fileKindText file.kind
                    , numberedText run n
                    , Text.pack (absPathText file.ref.path) <> bigMark item.cost
                    , costText item.cost
                    , "tok:"
                    ]
                )
                (decodeUtf8Lenient bytes)
        Nothing -> table [itemRow pathWord run item]
    UrlItem n kind uri -> [Text.unwords [urlKindText kind, numberedText run n, uriText uri]]
    SpanItem _ -> table [itemRow pathWord run item]

{- | Each useful item, one line each, with its cost and the command that
loads it, and its digests indented under it.
-}
usefulTier :: (FilePath -> Text) -> RunId -> [Item] -> [Text]
usefulTier pathWord run items = case foldMap rowsOf (filter ((== Useful) . (.tier)) items) of
    [] -> ["", tierTitle Useful <> ": none"]
    rows -> "" : (tierTitle Useful <> ": load on demand") : map ("  " <>) (table rows)
  where
    rowsOf item = itemRow pathWord run item : map (digestRow pathWord run) item.digests

{- | The archive: how many items and log lines, what they cost and the one
command that loads the log. Archived notes and spans are in the log; an
archived file's bytes are not, so its cost adds to the log's. An archived
item's digests count as items too.
-}
archiveTier ::
    RunId ->
    -- | How many lines the run's log has.
    Int ->
    -- | The bytes @state dump@ prints of the log.
    Natural ->
    [Item] ->
    [Text]
archiveTier run events logBytes items =
    [ ""
    , tierTitle Archive
        <> ": "
        <> tshow (length archived + length digests)
        <> " items and "
        <> tshow events
        <> " events, "
        <> tokensText
            ( Tokens
                ( logCost
                    + sum [costTokens i.cost | i <- archived, FileItem {} <- [i.ref]]
                    + sum [(fileCost d.file).tokenCount | d <- digests]
                )
            )
        <> " tok"
    , "  state dump " <> runIdText run
    ]
  where
    archived = [item | item <- items, item.tier == Archive]
    digests = foldMap (.digests) archived
    logCost = (cost logBytes).tokenCount

-- | How to load the tiers, with this run's core cost, budget and BIG cutoff.
loadingRule :: Tokens -> [Text]
loadingRule core =
    [ ""
    , "How to load:"
    , "- Read every core item now: "
        <> tokensText core
        <> " tok, against a soft budget of "
        <> tokensText coreBudget
        <> " tok."
    , "- Load a useful item when your task touches its topic."
    , "- BIG = over "
        <> tokensText bigCutoff
        <> " tok: read its digest, or have a researcher make one"
    , "  and register it with `state artifact <path> --kind "
        <> fileKindText Artifact.Research
        <> " --label "
        <> runLabelText digestLabel
        <> " --from <seq> "
        <> tierFlag Useful
        <> "`."
    ]

-- | A tier's section title, with its weight.
tierTitle :: Tier -> Text
tierTitle tier = tierText tier <> " [" <> tierPriority tier <> "]"

-- | An item's line: its name, BIG when it is, its cost and the command that loads it.
itemRow :: (FilePath -> Text) -> RunId -> Item -> [Text]
itemRow pathWord run item =
    [ itemName item.ref <> bigMark item.cost
    , costText item.cost
    , itemLoad pathWord run item.ref
    ]

{- | A digest's line under its item: BIG when it is, stale when its source
has a newer snapshot.
-}
digestRow :: (FilePath -> Text) -> RunId -> Digest -> [Text]
digestRow pathWord run d =
    [ "  "
        <> runLabelText digestLabel
        <> bigMark (Sized tokens)
        <> case d.freshness of
            Fresh -> ""
            Stale -> "  stale"
    , tokensText tokens
    , fileLoad pathWord run d.seq d.file
    ]
  where
    tokens = fileCost d.file

-- | The mark after a name that costs over 'bigCutoff', else nothing.
bigMark :: Cost -> Text
bigMark = \case
    Sized tokens | big tokens -> "  BIG"
    Sized _ -> ""
    Unsized -> ""

-- | What an item is, in a few words.
itemName :: ItemRef -> Text
itemName = \case
    NoteItem _ note -> "note " <> quoted note.topic
    FileItem _ file -> Text.pack (takeFileName (absPathText file.ref.path))
    UrlItem _ kind _ -> urlKindText kind
    SpanItem s -> "span " <> roleText s.role <> " " <> tshow s.spanId.spanSeq

{- | The command that loads an item: a file whose bytes the run never stored
is read at its path, a URL fetched.
-}
itemLoad :: (FilePath -> Text) -> RunId -> ItemRef -> Text
itemLoad pathWord runId = \case
    NoteItem n _ ->
        sqlLoad
            ("select text from notes where run_id = " <> run <> " and id = " <> tshow n)
    FileItem n file -> fileLoad pathWord runId n file
    UrlItem _ _ uri -> uriText uri
    SpanItem s ->
        sqlLoad
            ( "select brief, handback from spans where run_id = "
                <> run
                <> " and id = "
                <> tshow s.spanId.spanSeq
            )
  where
    run = sqlText (runIdText runId)

-- | The command that loads a file: its stored bytes, else its path.
fileLoad :: (FilePath -> Text) -> RunId -> Natural -> FileArtifact -> Text
fileLoad pathWord runId n file
    | snapshotted file.kind file.ref.size =
        "state artifact show " <> numberedText runId n
    | otherwise = "read " <> pathWord (absPathText file.ref.path)

costText :: Cost -> Text
costText = \case
    Sized tokens -> tokensText tokens
    Unsized -> "-"

-- | The latest handover, by the seq that logged it: why, its summary and its next steps, in full.
handover :: RunId -> (Natural, Handover) -> [Text]
handover run (n, handedOver) =
    block
        ( "handover "
            <> numberedText run n
            <> " ("
            <> handoverReasonText handedOver.reason
            <> "):"
        )
        (verbatimText handedOver.summary)
        <> ( "next:"
                : zipWith
                    (\i step -> "  " <> tshow i <> ". " <> verbatimText step)
                    [1 :: Int ..]
                    (toList handedOver.next)
           )
