-- | Why the store does not open.
module Engine.Store.Open (
    OpenRefusal (..),
    Foreign (..),
) where

import Data.Int (Int64)

{- | Why a file is not opened as the store: it is another application's, or
no SQLite database at all, or a newer kernel's schema. Nothing is written
to it first.
-}
data OpenRefusal
    = NotAStateStore FilePath Foreign
    | -- | The file's schema version, and the latest this kernel knows.
      NewerSchema FilePath Int Int
    deriving stock (Eq, Show)

data Foreign = ApplicationId Int64 | NotSQLite
    deriving stock (Eq, Show)
