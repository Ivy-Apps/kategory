-- | What an answer to a question says.
module Shared.Stored.Reply (
    Reply (..),
) where

import Data.Text (Text)

{- | An answer from above: one of the options the question offered, or a
reply that is none of them, which may be a new request.
-}
data Reply = Chose Text | Other Text
    deriving stock (Eq, Show)
