-- | An HTTP status GitHub answered with.
module Shared.Stored.HttpStatus (
    HttpStatus (statusCode),
    parseHttpStatus,
) where

import Numeric.Natural (Natural)

-- | An HTTP response's status code, a three-digit 100 to 599 (RFC 9110 s15).
newtype HttpStatus = HttpStatus {statusCode :: Natural}
    deriving stock (Eq, Show)

parseHttpStatus :: Natural -> Maybe HttpStatus
parseHttpStatus n = if n >= 100 && n <= 599 then Just (HttpStatus n) else Nothing
