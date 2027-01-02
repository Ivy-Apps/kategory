{- | The resume packet's index (#651): every note, file, URL, instruction and
span a run holds, each with its tier and its estimated cost in tokens, and the
rules that read them: what is BIG and which span is still useful. Pure, so the
same log gives the same index; "Processes.Handover.View.Packet" prints it.
-}
module Processes.Handover.Logic.Packet (
    cost,
    textCost,
    fileCost,
    bigCutoff,
    big,
    spanTier,
    index,
    fixedBy,
    coreTokens,
    digestLabel,
) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Run.Stored.Span (SpanStart (..), closingText)
import Facts.Notes.Api (
    Fact (..),
    Instruction (..),
    Message (..),
    NoteEvent (..),
    Reading (..),
    reading,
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
    itemSeq,
 )
import Processes.Handover.Data.Stored.SelfResume (Tokens (..))
import Run.Event (Envelope (..), Event (..), artifactsOf, lastEnd, spansOf)
import Shared.List (lastMaybe)
import Shared.Show (utf8Bytes)
import Shared.Stored.Artifact (
    AbsPath,
    Artifact (..),
    FileArtifact (..),
    FileRef (..),
    Size (..),
    newest,
 )
import Shared.Stored.RunLabel (RunLabel, parseRunLabel)
import Shared.Stored.Text (Verbatim, verbatimText)
import Shared.Stored.Tier (Tier (..))

{- | Every item of the run's kept lines (voided ones out), by tier, then by
seq. A note's, an artifact's and an instruction's tier is the fold's
('Run.State.tiers' holds every live one, so a replaced instruction is no
item); a span's is 'spanTier''s. A digest lists under its
source, whatever its own tier, and not again on its own ('digestsOf').
-}
index :: Map Natural Tier -> [Envelope] -> [Item]
index tiers kept =
    sortOn
        (\item -> (item.tier, itemSeq item.ref))
        (notes <> files <> urls <> instructions <> spans <> captured)
  where
    tiered n = Map.lookup n tiers
    notes =
        [ Item (NoteItem line.seq (Note topic text)) tier (Sized (textCost text)) []
        | line <- kept
        , OfNote (Noted topic text _ _) <- [line.event]
        , Just tier <- [tiered line.seq]
        ]
    digested = digestsOf tiers kept
    files =
        [ Item
            (FileItem n file)
            tier
            (Sized (fileCost file))
            (sortOn (Down . (.seq)) [d | (source, d) <- Map.elems digested, source == path])
        | (path, (n, file)) <- Map.toList (newest (artifactsOf kept))
        , Map.notMember path digested
        , Just tier <- [tiered n]
        ]
    urls =
        [ Item (UrlItem n kind uri) tier Unsized []
        | (n, Url kind uri) <- artifactsOf kept
        , Just tier <- [tiered n]
        ]
    instructions =
        [ Item
            (InstructionItem line.seq instruction)
            tier
            (Sized (textCost (verbatimText instruction.text)))
            []
        | line <- kept
        , OfNote (Instructed instruction _) <- [line.event]
        , Just tier <- [tiered line.seq]
        ]
    spans =
        [ Item (SpanItem s) (spanTier handedOver s) (Sized (cost s.bytes)) []
        | s <- spansIn kept
        ]
    captured =
        [ Item ref tier (Sized (textCost (verbatimText text))) []
        | line <- kept
        , Just (ref, text) <-
            [ case line.event of
                OfNote (UserMessage message) ->
                    Just (MessageItem line.seq (Plainly message.text), message.text)
                OfNote (FactLogged fact) -> Just (FactItem line.seq fact, fact.text)
                _ -> Nothing
            ]
        , Just tier <- [tiered line.seq]
        ]
    handedOver = lastMaybe [line.seq | line <- kept, HandedOver _ <- [line.event]]

-- | The item as it reads with the newest fixed text of each line, by seq.
fixedBy :: Map Natural Verbatim -> Item -> Item
fixedBy fixes item = case Map.lookup (itemSeq item.ref) fixes of
    Nothing -> item
    Just fixed -> case item.ref of
        NoteItem n note -> sized [fixed] (NoteItem n (Note note.topic (verbatimText fixed)))
        FactItem n fact -> sized [fixed] (FactItem n (withText fixed fact))
        MessageItem n said ->
            let read' = reading (standing said) (Just fixed)
             in sized
                    (case read' of Plainly text -> [text]; Beside text edit -> [text, edit])
                    (MessageItem n read')
        -- The facts print an instruction; the rest hold no text of their own.
        InstructionItem _ _ -> item
        FileItem _ _ -> item
        UrlItem {} -> item
        SpanItem _ -> item
  where
    sized texts ref = item {ref, cost = Sized (textCost (foldMap verbatimText texts))}
    withText text Fact {source, origin, cited} = Fact {text, source, origin, cited}

{- | A span's tier, from the seq of the run's latest handover: useful if it
ended after it, else archive. With no handover yet every span is useful,
and so is one still running.
-}
spanTier :: Maybe Natural -> Span -> Tier
spanTier handedOver s = case (handedOver, s.ended) of
    (Nothing, _) -> Useful
    (Just _, Nothing) -> Useful
    (Just n, Just ended)
        | ended > n -> Useful
        | otherwise -> Archive

{- | Each digest path, with its source's path and the digest it lists as.

In PROV-O terms a snapshot @--from@ the same path is a revision of it
(@prov:wasRevisionOf@): a re-snapshot, which keeps the labels. One @--from@
a different path derives from it (@prov:wasDerivedFrom@). So a path is a
digest when a snapshot of it carries 'digestLabel' and derives from a
different path; the latest such snapshot names the source seq. It is
'Stale' when the source path has a newer snapshot than that seq.

It lists under its source only while the source is an item of its own: a
file the fold tiers and no digest itself, so a digest of a digest, or a
cycle, lists on its own and every item stays in exactly one place.
-}
digestsOf :: Map Natural Tier -> [Envelope] -> Map AbsPath (AbsPath, Digest)
digestsOf tiers kept =
    Map.fromList
        [ (path, (source, Digest n file freshness))
        | (path, (from, source)) <- Map.toList derived
        , Map.notMember source derived
        , Just (sourceNewest, _) <- [Map.lookup source latest]
        , Map.member sourceNewest tiers
        , let freshness = if sourceNewest > from then Stale else Fresh
        , Just (n, file) <- [Map.lookup path latest]
        ]
  where
    latest = newest (artifactsOf kept)
    pathAt = Map.fromList [(n, file.ref.path) | (n, File file) <- artifactsOf kept]
    derived =
        Map.fromList
            [ (file.ref.path, (from, source))
            | line <- kept
            , OfNote (ArtifactLogged (File file) (Just from) _ labels _) <- [line.event]
            , Set.member digestLabel labels
            , Just source <- [Map.lookup from pathAt]
            , source /= file.ref.path
            ]

-- | Each span these lines start, ended by the last line that names it, if any.
spansIn :: [Envelope] -> [Span]
spansIn kept =
    [ Span
        { spanId
        , role = started.role
        , ended = fst <$> end
        , bytes = utf8Bytes started.brief + maybe 0 utf8Bytes (closingText . snd =<< end)
        }
    | (spanId, started) <- spansOf kept
    , let end = lastEnd kept spanId
    ]

-- | What core costs to load: these kernel facts' tokens and every core item.
coreTokens :: Tokens -> [Item] -> Tokens
coreTokens facts items =
    Tokens
        ( facts.tokenCount
            + sum [costTokens item.cost | item <- items, item.tier == Core]
        )

{- | About 4 bytes per token for English across modern tokenizers: the
ratio @backends/claude-code/budget/budget-compare.sh@ counts with too. It
undercounts code by about 1.5x, accepted as a first ratio (#651).
-}
bytesPerToken :: Natural
bytesPerToken = 4

-- | Tokens of these many bytes, rounded up.
cost :: Natural -> Tokens
cost bytes = Tokens ((bytes + bytesPerToken - 1) `div` bytesPerToken)

-- | Tokens of a text's UTF-8 bytes.
textCost :: Text -> Tokens
textCost = cost . utf8Bytes

-- | Tokens of a file's logged size.
fileCost :: FileArtifact -> Tokens
fileCost file = cost file.ref.size.bytes

{- | Over this an item is BIG: a fixed cutoff, never the room left, so the
same log prints the same packet. A first guess, to tune after a real resume.
-}
bigCutoff :: Tokens
bigCutoff = Tokens 10000

big :: Tokens -> Bool
big tokens = tokens > bigCutoff

{- | The label that marks an artifact a digest of the one it is @--from@: a
summary (@prov:wasDerivedFrom@ a different path, see 'digestsOf'), never a hash.
-}
digestLabel :: RunLabel
digestLabel = case parseRunLabel "digest" of
    Just label -> label
    Nothing -> error "digest is a valid label"
