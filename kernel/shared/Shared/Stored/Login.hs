-- | Whose GitHub account it is.
module Shared.Stored.Login (Login (..)) where

import Data.Function (on)
import Data.Text (Text)
import Data.Text qualified as Text

-- | A GitHub account's login. GitHub ignores its case, so equality does too.
newtype Login = Login Text
    deriving stock (Show)

instance Eq Login where
    (==) = (==) `on` \(Login raw) -> Text.toCaseFold raw
