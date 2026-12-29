{- | What a comparison found, as a pure value and as the lines it prints. The
lines hold names and counts only: content comes from 'shown' alone.
-}
module SameKernel.Verdict (
    Seen (..),
    Streams,
    Difference (..),
    differing,
    Compared (..),
    Effect (..),
    Trouble (..),
    Verdict (..),
    Counts (..),
    verdict,
    verdictLines,
    exitOf,
    shown,
) where

import Control.Exception (Exception)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Merge.Strict (mapMissing, merge, zipWithMaybeMatched)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Fingerprint (Fingerprint)

-- | One stream of a case. Only @--show@ keeps the bytes.
data Seen = Digest Fingerprint | Content ByteString
    deriving stock (Eq, Show)

-- | All a command left, by name: its exit code, its output, each table.
type Streams = Map Text Seen

-- | How a stream is not the same: one kernel lacks it, or the content differs.
data Difference = OnlyOld Seen | OnlyNew Seen | Both Seen Seen
    deriving stock (Eq, Show)

-- | The streams that are not the same, from the base's and the branch's.
differing :: Streams -> Streams -> Map Text Difference
differing =
    merge
        (mapMissing (const OnlyOld))
        (mapMissing (const OnlyNew))
        (zipWithMaybeMatched (const both))
  where
    both old new = if old == new then Nothing else Just (Both old new)

data Compared = Compared
    { name :: Text
    , effect :: Effect
    , differs :: Map Text Difference
    }
    deriving stock (Eq, Show)

-- | Whether the case was to write an event again, and the base kernel did.
data Effect = NoWrite | Wrote | WroteNothing
    deriving stock (Eq, Show)

-- | Why there is no verdict.
data Trouble = Trouble
    { at :: Text
    -- ^ A case or a step.
    , why :: Text
    , detail :: Text
    -- ^ Can quote a row or a path: for @--show@ only.
    }
    deriving stock (Eq, Show)

instance Exception Trouble

data Verdict
    = Same Counts
    | Different (NonEmpty (Text, NonEmpty Text))
    | NoVerdict Trouble
    deriving stock (Eq, Show)

-- | How many cases had each 'Effect'.
data Counts = Counts
    { noWrite :: Int
    , wrote :: Int
    , wroteNothing :: Int
    }
    deriving stock (Eq, Show)

verdict :: Either Trouble [Compared] -> Verdict
verdict = \case
    Left trouble -> NoVerdict trouble
    Right [] -> NoVerdict (Trouble "the cases" "none has this name" "")
    Right cases ->
        maybe (same cases) Different . nonEmpty $
            [ (one.name, streams)
            | one <- cases
            , Just streams <- [nonEmpty (Map.keys one.differs)]
            ]
  where
    same cases =
        Same
            Counts
                { noWrite = count NoWrite
                , wrote = count Wrote
                , wroteNothing = count WroteNothing
                }
      where
        count effect = length (filter ((== effect) . (.effect)) cases)

verdictLines :: Verdict -> [Text]
verdictLines = \case
    Same counts ->
        let writes = counts.wrote + counts.wroteNothing
         in [ "same: "
                <> Text.show (counts.noWrite + writes)
                <> " cases, "
                <> Text.show counts.wrote
                <> " of "
                <> Text.show writes
                <> " write commands wrote their event"
            ]
    Different cases ->
        [ "different: " <> name <> ": " <> Text.intercalate ", " (NonEmpty.toList streams)
        | (name, streams) <- NonEmpty.toList cases
        ]
    NoVerdict trouble -> ["no verdict: " <> trouble.at <> ": " <> trouble.why]

-- | As @diff@: 0 same, 1 different, 2 trouble.
exitOf :: Verdict -> Int
exitOf = \case
    Same _ -> 0
    Different _ -> 1
    NoVerdict _ -> 2

{- | A case's differing streams, each from its first line that differs to its
last: the base's lines with @-@, the branch's with @+@.
-}
shown :: Compared -> ByteString
shown one = foldMap stream (Map.toList one.differs)
  where
    stream (name, difference) =
        Char8.pack ("@@ " <> Text.unpack name <> "\n") <> case difference of
            OnlyOld old -> apart (linesOf old) []
            OnlyNew new -> apart [] (linesOf new)
            Both old new -> apart (linesOf old) (linesOf new)
    linesOf = \case
        Content bytes -> Char8.lines bytes
        Digest _ -> []
    apart old new = marked "-" (middle old) <> marked "+" (middle new)
      where
        before = common old new
        after = common (reverse (drop before old)) (reverse (drop before new))
        middle list = take (length list - before - after) (drop before list)
    common old new = length (takeWhile id (zipWith (==) old new))
    marked sign = Char8.unlines . map (sign <>)
