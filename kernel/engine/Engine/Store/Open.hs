-- | Why the store does not open.
module Engine.Store.Open (
    OpenRefusal (..),
    Foreign (..),
) where

import Data.Int (Int64)

{- | Why a file is not opened as the store: it is another application's, or
no SQLite database at all, or a newer kernel's schema; or, at an open that
refuses stale projections, its projections are not this kernel's. Nothing
is written to it first, bar the migrations an older schema is due.
-}
data OpenRefusal
    = NotAStateStore FilePath Foreign
    | -- | The file's schema version, and the latest this kernel knows.
      NewerSchema FilePath Int Int
    | -- | The projections' DDL or versions differ from this kernel's.
      StaleProjections FilePath
    deriving stock (Eq, Show)

data Foreign = ApplicationId Int64 | NotSQLite
    deriving stock (Eq, Show)
