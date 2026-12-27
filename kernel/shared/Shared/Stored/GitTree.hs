-- | The entries of a git tree, as @git ls-tree@ lists them.
module Shared.Stored.GitTree (
    Mode (..),
    BlobId (..),
    Listed (..),
    Spec (..),
    pathspec,
    parseListing,
    listed,
    modeOf,
    blobIdOf,
    sizeOf,
) where

import Data.Char (isDigit, isHexDigit)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Shared.Stored.FilePath (Path, parsePath, pathText)

-- | A blob's file mode as git stores it. Trees and submodules are not blobs.
data Mode = Regular | Executable | Symlink
    deriving stock (Eq, Show, Enum, Bounded)

-- | A blob's object name, as @git ls-tree@ prints it.
newtype BlobId = BlobId Text
    deriving stock (Eq, Show)

-- | One blob of a tree listing, with its size in bytes.
data Listed = Listed {path :: Path, mode :: Mode, blob :: BlobId, size :: Int}
    deriving stock (Eq, Show)

{- | What one listing asks for. The root has no 'Path', so a root file is
asked for by its exact name.
-}
data Spec
    = -- | The entry of exactly this name.
      Exact Path
    | -- | The entries directly in this directory.
      Children Path
    deriving stock (Eq, Show)

-- | The spec as a literal git pathspec: a trailing @/@ lists a directory's entries.
pathspec :: Spec -> Text
pathspec = \case
    Exact path -> pathText path
    Children dir -> pathText dir <> "/"

{- | The blobs of @git ls-tree -z -l@ output, records of
@\<mode> \<type> \<object> \<size>\\t\<name>@ ended by NUL. Trees,
submodules and any record that does not read, a name 'parsePath' refuses
among them, are dropped.
-}
parseListing :: Text -> [Listed]
parseListing = mapMaybe listed . Text.splitOn "\NUL"

listed :: Text -> Maybe Listed
listed record = do
    name <- Text.stripPrefix "\t" rest
    [modeText, "blob", object, sizeText] <- pure (Text.words meta)
    Listed
        <$> parsePath name
        <*> modeOf modeText
        <*> blobIdOf object
        <*> sizeOf sizeText
  where
    (meta, rest) = Text.breakOn "\t" record

modeOf :: Text -> Maybe Mode
modeOf = \case
    "100644" -> Just Regular
    "100755" -> Just Executable
    "120000" -> Just Symlink
    _ -> Nothing

blobIdOf :: Text -> Maybe BlobId
blobIdOf object
    | not (Text.null object) && Text.all isHexDigit object = Just (BlobId object)
    | otherwise = Nothing

-- | Digits only, and few enough that an 'Int' holds them.
sizeOf :: Text -> Maybe Int
sizeOf text
    | not (Text.null text) && Text.length text <= 18 && Text.all isDigit text =
        Just (read (Text.unpack text))
    | otherwise = Nothing
