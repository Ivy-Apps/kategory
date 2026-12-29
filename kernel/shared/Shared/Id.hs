-- | The ids made from bytes: a new session's, and the digest of a hook record.
module Shared.Id (newSessionId, digestOf) where

import Data.Bits (xor, (.&.), (.|.))
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word64, Word8)
import Numeric (showHex)
import Shared.Stored.Id (Digest (..), SessionId (..))
import Shared.Stored.Words (hexText)

{- | The id of a session the kernel starts, from 16 random bytes: a UUID
version 4, lowercase (RFC 9562 4), its version and variant bits set over
theirs (5.4).
-}
newSessionId :: BS.ByteString -> SessionId
newSessionId random =
    SessionId . Text.intercalate "-" $
        [ hexText . take size . drop start $ marked
        | (start, size) <- [(0, 4), (4, 2), (6, 2), (8, 2), (10, 6)]
        ]
  where
    marked = zipWith mark [0 :: Int ..] (BS.unpack random)
    mark at byte = case at of
        6 -> 0x40 .|. (byte .&. 0x0f)
        8 -> 0x80 .|. (byte .&. 0x3f)
        _ -> byte

{- | The digest of these parts: FNV-1a 64 (RFC 9923), over their UTF-8 joined
by NUL, as 16 lowercase hex digits, zero padded. A dedupe key, no security.
-}
digestOf :: [Text] -> Digest
digestOf =
    Digest
        . Text.justifyRight 16 '0'
        . Text.pack
        . (`showHex` "")
        . BS.foldl' step 0xcbf29ce484222325
        . encodeUtf8
        . Text.intercalate "\0"
  where
    step :: Word64 -> Word8 -> Word64
    step hash byte = (hash `xor` fromIntegral byte) * 0x100000001b3
