-- | Bytes of @/dev/urandom@.
module Shared.Effects.Impl.Random (
    runRandomIO,
    randomBytesIO,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Effectful (Eff, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Shared.Effects.Random (Random (..))
import System.IO (IOMode (ReadMode), withBinaryFile)

runRandomIO :: (IOE :> es) => Eff (Random : es) a -> Eff es a
runRandomIO = interpret $ \_ -> \case
    RandomBytes n -> liftIO (randomBytesIO n)

-- | That many bytes of @/dev/urandom@, for a caller below the effect stack (the store's retry).
randomBytesIO :: Int -> IO ByteString
randomBytesIO n = withBinaryFile "/dev/urandom" ReadMode (`BS.hGet` n)
