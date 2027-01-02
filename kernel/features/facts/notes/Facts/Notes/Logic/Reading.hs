-- | How a line of the user's reads once an agent fixed its text.
module Facts.Notes.Logic.Reading (
    Reading (..),
    reading,
    standing,
) where

import Data.Text qualified as Text
import Shared.Stored.Text (Verbatim, verbatimText)

data Reading
    = -- | The user's words, or the fixed text where the fix is small.
      Plainly Verbatim
    | -- | The user's words, then the agent's larger edit of them.
      Beside Verbatim Verbatim
    deriving stock (Eq, Show)

-- | The user's words as they read with this newest fix, if any.
reading :: Verbatim -> Maybe Verbatim -> Reading
reading said = \case
    Nothing -> Plainly said
    Just fixed
        | within smallFix (wordsOf said) (wordsOf fixed) -> Plainly fixed
        | otherwise -> Beside said fixed
  where
    wordsOf = Text.words . verbatimText

-- | The text that stands for the user's words.
standing :: Reading -> Verbatim
standing = \case
    Plainly text -> text
    Beside said _ -> said

-- | The words a fix may add, drop or change and still be one of a misheard word.
smallFix :: Int
smallFix = 5

-- | Whether this many words added, dropped or changed turn one list into the other.
within :: (Eq a) => Int -> [a] -> [a] -> Bool
within left (a : as) (b : bs)
    | a == b = within left as bs
    | left == 0 = False
    | otherwise =
        within (left - 1) as bs
            || within (left - 1) as (b : bs)
            || within (left - 1) (a : as) bs
within left as bs = length as + length bs <= left
