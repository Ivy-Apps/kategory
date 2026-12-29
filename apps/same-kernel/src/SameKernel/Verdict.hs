{- | What a comparison found, as a pure value and as the lines it prints. The
lines hold names and counts only: content comes from 'shown' alone.
-}
module SameKernel.Verdict (
    Seen (..),
    Streams,
    differing,
    Compared (..),
    Effect (..),
    Trouble (..),
    Verdict (..),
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

-- | The streams that are not the same, a missing one too, base first.
differing :: Streams -> Streams -> Map Text (Maybe Seen, Maybe Seen)
differing old new = Map.filter (uncurry (/=)) (Map.fromSet both names)
  where
    names = Map.keysSet old <> Map.keysSet new
    both name = (Map.lookup name old, Map.lookup name new)

data Compared = Compared
    { name :: Text
    , effect :: Effect
    , differs :: Map Text (Maybe Seen, Maybe Seen)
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
    = -- | The cases, the write commands and those that wrote their event.
      Same Int Int Int
    | Different (NonEmpty (Text, NonEmpty Text))
    | NoVerdict Trouble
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
    same cases = Same (length cases) (length writes) (count Wrote writes)
      where
        writes = filter (/= NoWrite) (map (.effect) cases)
    count one = length . filter (== one)

verdictLines :: Verdict -> [Text]
verdictLines = \case
    Same cases writes wrote ->
        [ "same: "
            <> Text.show cases
            <> " cases, "
            <> Text.show wrote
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
    Same {} -> 0
    Different _ -> 1
    NoVerdict _ -> 2

{- | A case's differing streams, each from its first line that differs to its
last: the base's lines with @-@, the branch's with @+@.
-}
shown :: Compared -> ByteString
shown one = foldMap stream (Map.toList one.differs)
  where
    stream (name, (old, new)) =
        Char8.pack ("@@ " <> Text.unpack name <> "\n")
            <> apart (linesOf old) (linesOf new)
    linesOf = \case
        Just (Content bytes) -> Char8.lines bytes
        Just (Digest _) -> []
        Nothing -> []
    apart old new = marked "-" (middle old) <> marked "+" (middle new)
      where
        before = common old new
        after = common (reverse (drop before old)) (reverse (drop before new))
        middle list = take (length list - before - after) (drop before list)
    common old new = length (takeWhile id (zipWith (==) old new))
    marked sign = Char8.unlines . map (sign <>)
