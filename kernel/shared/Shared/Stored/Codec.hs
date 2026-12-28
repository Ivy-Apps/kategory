-- | The JSON of the shared words.
module Shared.Stored.Codec (ijsonNatural) where

import Data.Aeson.Types (Parser)
import Numeric.Natural (Natural)
import Shared.Stored.IJson (maxIJsonInteger)

{- | An I-JSON integer (RFC 7493 s2.2): under 2^53, so every JSON reader
reads it exactly. One at or above does not fit, so its row reads as
'Unknown'. The bound is sound for a voided seq: @appendTo@
("Run.Fold") logs a void only of a seq the run already logged, and no
run logs 2^53 events.
-}
ijsonNatural :: Natural -> Parser Natural
ijsonNatural n
    | toInteger n <= maxIJsonInteger = pure n
    | otherwise = fail (show n <> " is no I-JSON integer: it is 2^53 or more")
