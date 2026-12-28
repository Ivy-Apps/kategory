-- | Why a statement does not run.
module Engine.Store.Refused (
    Refused (..),
) where

import Data.Text (Text)

-- | Why a statement is not run.
data Refused
    = -- | It would write, attach, run a PRAGMA or recurse: a guard denied it.
      NotReadOnly
    | -- | It is no statement, or more than one.
      NotOneStatement
    | -- | SQLite could not prepare or run it, in SQLite's words.
      Failed Text
    deriving stock (Eq, Show)
