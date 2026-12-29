{- | An artifact's bytes: read once, hashed, and kept as a 'Blob' when
'snapshotted'. The saved types are in "Shared.Stored.Artifact".
-}
module Shared.Artifact (
    Blob (..),
    blobKey,
    Snapshot (..),
    register,
    Contents (..),
    resnapshot,
    blobsOf,
    blobsByKey,
    sha256Of,
    sizeOf,
) where

import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Shared.Stored.Artifact (
    AbsPath,
    Artifact (..),
    FileArtifact (..),
    FileKind,
    FileRef (..),
    Sha256,
    Size (..),
    keepsContent,
    sha256OfHash,
    snapshotted,
 )

-- | A file's bytes as the store keeps them, once per content.
newtype Blob = Blob ByteString
    deriving stock (Eq, Show)

-- | The key a blob is stored under: the digest of its bytes, never given apart from them.
blobKey :: Blob -> Sha256
blobKey (Blob bytes) = sha256Of bytes

-- | A file registered from the bytes read: its artifact, and its blob when 'snapshotted'.
data Snapshot = Snapshot {file :: FileArtifact, blob :: Maybe Blob}
    deriving stock (Eq, Show)

register :: FileKind -> AbsPath -> ByteString -> Snapshot
register kind path bytes =
    Snapshot
        { file = FileArtifact {kind, ref = FileRef {path, sha256 = sha256Of bytes, size}}
        , blob = if snapshotted kind size then Just (Blob bytes) else Nothing
        }
  where
    size = sizeOf bytes

-- | A file's bytes, read once, or none: it is gone or may not be read.
data Contents = Readable ByteString | Unreadable
    deriving stock (Eq, Show)

{- | The files to register again, from the newest artifact of each path and
its bytes read now: one whose bytes changed, and the paths that could not be
read, which are skipped. A file whose bytes are the same, or one whose kind
never keeps its bytes (a transcript), adds nothing. Idempotent: run again on
its own output with the same bytes, it adds nothing.
-}
resnapshot :: [(FileArtifact, Contents)] -> ([Snapshot], [AbsPath])
resnapshot files =
    ( [ fresh
      | (artifact, Readable bytes) <- kept
      , let fresh = register artifact.kind artifact.ref.path bytes
      , fresh.file.ref.sha256 /= artifact.ref.sha256
      ]
    , [artifact.ref.path | (artifact, Unreadable) <- kept]
    )
  where
    kept = [file | file@(artifact, _) <- files, keepsContent artifact.kind]

{- | The blobs these artifacts register, from the bytes read for them: one
per 'snapshotted' file whose digest a read has. A file read that no artifact
names, or an artifact over the cap, adds none.
-}
blobsOf :: [ByteString] -> [Artifact] -> [Blob]
blobsOf bytesRead artifacts =
    [ blob
    | File file <- artifacts
    , snapshotted file.kind file.ref.size
    , Just blob <- [Map.lookup file.ref.sha256 byKey]
    ]
  where
    byKey = blobsByKey bytesRead

-- | The bytes read, each a blob under its key.
blobsByKey :: [ByteString] -> Map Sha256 Blob
blobsByKey bytesRead = Map.fromList [(blobKey blob, blob) | blob <- map Blob bytesRead]

sha256Of :: ByteString -> Sha256
sha256Of = sha256OfHash . ByteString.unpack . SHA256.hash

sizeOf :: ByteString -> Size
sizeOf = Size . fromIntegral . ByteString.length
