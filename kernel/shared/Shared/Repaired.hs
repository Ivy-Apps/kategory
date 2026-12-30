{- | A typed value whose meaning was clear though its text was not the one we
write: what it was read as, and the line that says so.
-}
module Shared.Repaired (
    Repaired (..),
    Repair (flag, given, form),
    readAs,
    repairLine,
) where

import Data.Text (Text)

-- | A value read from a flag or a named argument, and its repair where the text needed one.
data Repaired a = Repaired {value :: a, repair :: Maybe Repair}
    deriving stock (Eq, Show)

{- | A flag's or a named argument's text read as another. Only 'readAs' makes
one, so the two always differ.
-}
data Repair = Repair
    { flag :: Text
    -- ^ With its dashes, as @--role@; a named argument in its brackets, as @\<brief\>@.
    , given :: Text
    , form :: Text
    -- ^ The canonical text of the value it was read as.
    }
    deriving stock (Eq, Show)

-- | The value this flag's text was read as, by how such a value is written.
readAs :: Text -> (a -> Text) -> Text -> a -> Repaired a
readAs flag written given value
    | given == form = Repaired {value, repair = Nothing}
    | otherwise = Repaired {value, repair = Just Repair {flag, given, form}}
  where
    form = written value

-- | What the command prints of a repair.
repairLine :: Repair -> Text
repairLine repair =
    "read " <> repair.flag <> " " <> repair.given <> " as " <> repair.form
