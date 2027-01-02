{- | The resume packet's tiers, printed from its index
("Processes.Handover.Logic.Packet"): each core item in full, each useful item
a line with the command that loads it, the archive a count, and the rule for
loading them. And the latest handover, core's own fact of this feature.
-}
module Processes.Handover.View.Packet (
    coreItems,
    unsortedItems,
    mergedRows,
    usefulTier,
    archiveTier,
    loadingRule,
    handover,
    itemName,
    shortName,
    costText,
) where

import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Engine.Graph.Stored.AgentRole (roleText)
import Engine.Run.Codec (handoverReasonText)
import Facts.Notes.Api (
    Fact (..),
    Instruction (..),
    InstructionKind (PermissionInstruction),
    Reading (..),
    instructionKindText,
    standing,
 )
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
 )
import Processes.Handover.Data.Stored.Handover (Handover (..))
import Processes.Handover.Data.Stored.SelfResume (Tokens (..))
import Processes.Handover.Logic.Packet (
    big,
    bigCutoff,
    cost,
    digestLabel,
    fileCost,
 )
import Processes.Handover.View.Context (tokensText)
import Processes.Handover.View.Load (fileLoad, itemLoad)
import Shared.Artifact (Blob (..))
import Shared.Layout (
    Section (..),
    blocked,
    sectionLines,
    spaced,
    table,
    titled,
 )
import Shared.Show (clippedLine, onOneLine, quoted)
import Shared.Stored.Artifact (
    FileArtifact (..),
    FileRef (..),
    absPathText,
    fileKindText,
    fileName,
    uriText,
    urlKindText,
 )
import Shared.Stored.Artifact qualified as Artifact
import Shared.Stored.Id (RunId, SpanId (..), numberedText, runIdText)
import Shared.Stored.RunLabel (runLabelText)
import Shared.Stored.StepArtifact (nonBlankText)
import Shared.Stored.Text (verbatimText)
import Shared.Stored.Tier (Tier (..), tierFlag, tierPriority, tierText)
import Shared.Stored.Words (tshow)

-- | Each core item in full: the notes, then the plan, then the rest.
coreItems ::
    RunId ->
    -- | The stored bytes of each core file, by its seq.
    Map Natural Blob ->
    -- | What the packet prints for an item's text where that stands in another.
    (Item -> Maybe Text) ->
    -- | The items merged under one.
    (Item -> [Item]) ->
    [Item] ->
    [Section]
coreItems run bodies pointer under items =
    spaced
        (map (coreItem run bodies pointer under) (sortOn (coreRank . (.ref)) core))
  where
    core = [item | item <- items, item.tier == Core]

{- | The messages and facts nobody gave a place, each in full, before the rest
of the packet.
-}
unsortedItems ::
    RunId ->
    -- | Whether the last agent had no time to sort them.
    Bool ->
    (Item -> Maybe Text) ->
    (Item -> [Item]) ->
    [Item] ->
    [Section]
unsortedItems run first pointer under = \case
    [] -> []
    items ->
        Section
            Nothing
            [ "unsorted ("
                <> tshow (length items)
                <> ")"
                <> (if first then ", sort these first:" else ", in full:")
            ]
            : map (marked . coreItem run Map.empty pointer under) items
  where
    marked (Section title rows) = case title of
        Just text -> Section (Just ("unsorted " <> text)) rows
        Nothing -> Section Nothing (zipWith (<>) ("unsorted " : repeat "") rows)

-- | A line for each item merged under another, with the command that loads it.
mergedRows :: RunId -> [Item] -> [Text]
mergedRows run =
    map
        (\item -> Text.unwords ["  under it:", itemName item.ref, itemLoad run item.ref])

-- | Where core prints an item: the notes, then the plan, then the rest.
coreRank :: ItemRef -> Int
coreRank = \case
    NoteItem _ _ -> 0
    FileItem _ file | file.kind == Artifact.Plan -> 1
    FileItem _ _ -> 2
    UrlItem {} -> 2
    InstructionItem _ _ -> 2
    SpanItem _ -> 2
    MessageItem _ _ -> 2
    FactItem _ _ -> 2

{- | A core item in full: a note's text, a file's stored bytes, a URL. A file
whose bytes the run never stored prints its line and the command that loads it.
One whose text stands in another prints its line alone. Its digests follow, a line
each, in its section, titled by the item's first line: a page that starts at a
digest names the item.
-}
coreItem ::
    RunId ->
    Map Natural Blob ->
    (Item -> Maybe Text) ->
    (Item -> [Item]) ->
    Item ->
    Section
coreItem run bodies pointer under item
    | null item.digests && null (under item) = printed
    | otherwise =
        Section
            (listToMaybe shown)
            ( drop 1 shown
                <> table (map (digestRow run) item.digests)
                <> mergedRows run (under item)
            )
  where
    printed = coreBody run bodies pointer item
    shown = sectionLines printed

-- | The item alone, without its digests.
coreBody :: RunId -> Map Natural Blob -> (Item -> Maybe Text) -> Item -> Section
coreBody run bodies pointer item = case item.ref of
    NoteItem n note ->
        blocked
            ( "note "
                <> quoted note.topic
                <> bigMark item.cost
                <> " "
                <> numberedText run n
                <> ":"
            )
            note.text
    FileItem n file
        | Just instead <- pointer item ->
            Section
                Nothing
                [ Text.unwords
                    [ fileKindText file.kind
                    , numberedText run n
                    , Text.pack (absPathText file.ref.path) <> ":"
                    , instead
                    ]
                ]
    FileItem n file -> case Map.lookup n bodies of
        Just (Blob bytes) ->
            blocked
                ( Text.unwords
                    [ fileKindText file.kind
                    , numberedText run n
                    , Text.pack (absPathText file.ref.path) <> bigMark item.cost
                    , costText item.cost
                    , "tok:"
                    ]
                )
                (decodeUtf8Lenient bytes)
        Nothing -> row
    UrlItem n kind uri ->
        Section
            Nothing
            [Text.unwords [urlKindText kind, numberedText run n, uriText uri]]
    InstructionItem _ _ -> row
    SpanItem _ -> row
    MessageItem n said ->
        let printed = blocked ("message " <> numberedText run n <> ":") (words' (standing said))
         in case said of
                Plainly _ -> printed
                Beside _ edit ->
                    Section
                        Nothing
                        ( sectionLines printed
                            <> sectionLines (blocked "  the agent wrote it as:" (verbatimText edit))
                        )
    FactItem n fact ->
        blocked
            ( "fact "
                <> numberedText run n
                <> foldMap (\source -> " (" <> nonBlankText source <> ")") fact.source
                <> ":"
            )
            (verbatimText fact.text)
  where
    words' text = fromMaybe (verbatimText text) (pointer item)
    row = Section Nothing (table [itemRow run item])

{- | Each useful item, one line each, with its cost and the command that
loads it, and its digests indented under it.
-}
usefulTier :: RunId -> (Item -> [Item]) -> [Item] -> [Section]
usefulTier run under items =
    spaced $ case foldMap rowsOf (filter ((== Useful) . (.tier)) items) of
        [] -> [Section Nothing [tierTitle Useful <> ": none"]]
        rows -> titled (tierTitle Useful <> ": load on demand") (table rows)
  where
    rowsOf item =
        itemRow run item
            : map (digestRow run) item.digests <> map (indented . itemRow run) (under item)
    indented = \case
        [] -> []
        name : cells -> ("  under it: " <> name) : cells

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
    [Section]
archiveTier run events logBytes items =
    spaced $
        titled
            ( tierTitle Archive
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
            )
            ["state dump " <> runIdText run]
  where
    archived = [item | item <- items, item.tier == Archive]
    digests = foldMap (.digests) archived
    logCost = (cost logBytes).tokenCount

-- | How to load the tiers, with this run's core cost and the BIG cutoff.
loadingRule :: Tokens -> [Section]
loadingRule core =
    spaced
        [ Section
            (Just "How to load:")
            [ "- Core is " <> tokensText core <> " tok."
            , "- Load a core item now when only its load command or URL is above."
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
        ]

-- | A tier's section title, with its weight.
tierTitle :: Tier -> Text
tierTitle tier = tierText tier <> " [" <> tierPriority tier <> "]"

{- | An item's line: its name, BIG when it is, its cost and the command that
loads it. A permission's also says that it still holds.
-}
itemRow :: RunId -> Item -> [Text]
itemRow run item =
    [ itemName item.ref <> stillHolds item.ref <> bigMark item.cost
    , costText item.cost
    , itemLoad run item.ref
    ]

-- | What a permission's line adds: the run keeps the user's yes at any tier.
stillHolds :: ItemRef -> Text
stillHolds = \case
    InstructionItem _ instruction
        | instruction.kind == PermissionInstruction -> " (still the user's yes)"
        | otherwise -> ""
    NoteItem _ _ -> ""
    FileItem _ _ -> ""
    UrlItem {} -> ""
    SpanItem _ -> ""
    MessageItem _ _ -> ""
    FactItem _ _ -> ""

{- | A digest's line under its item: BIG when it is, stale when its source
has a newer snapshot.
-}
digestRow :: RunId -> Digest -> [Text]
digestRow run d =
    [ "  "
        <> runLabelText digestLabel
        <> bigMark (Sized tokens)
        <> case d.freshness of
            Fresh -> ""
            Stale -> "  stale"
    , tokensText tokens
    , fileLoad run d.seq d.file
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
    FileItem _ file -> fileName file
    UrlItem _ kind _ -> urlKindText kind
    InstructionItem _ instruction ->
        instructionKindText instruction.kind
            <> " "
            <> shortName (verbatimText instruction.text)
    SpanItem s -> "span " <> roleText s.role <> " " <> tshow s.spanId.spanSeq
    MessageItem _ said -> "message " <> shortName (verbatimText (standing said))
    FactItem _ fact -> "fact " <> shortName (verbatimText fact.text)

{- | A text cut to a short name and quoted, on one line whatever it holds: no
line break or terminal escape in it can fake a line.
-}
shortName :: Text -> Text
shortName = quoted . clippedLine nameWidth . onOneLine

-- | The characters of a text its short name holds.
nameWidth :: Int
nameWidth = 60

costText :: Cost -> Text
costText = \case
    Sized tokens -> tokensText tokens
    Unsized -> "-"

-- | The latest handover, by the seq that logged it: why, its summary and its next steps, in full.
handover :: RunId -> (Natural, Handover) -> [Section]
handover run (n, handedOver) =
    blocked
        ( "handover "
            <> numberedText run n
            <> " ("
            <> handoverReasonText handedOver.reason
            <> "):"
        )
        (verbatimText handedOver.summary)
        : titled
            "next:"
            ( zipWith
                (\i step -> tshow i <> ". " <> verbatimText step)
                [1 :: Int ..]
                (toList handedOver.next)
            )
