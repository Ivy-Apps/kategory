-- | How a report reads the store: pure in the monad the store runs it in.
module Engine.Store.Reader (Reader (..), giveUp) where

import Data.Text (Text)
import Engine.Store.Refused (Refused)
import Engine.Store.Table (Value)
import Engine.Store.Tsv (Result)

-- | What a report reads with: a statement, or giving up, as the store broke a promise.
data Reader n = Reader
    { select :: Text -> [Value] -> n (Either Refused Result)
    , broken :: forall x. String -> n x
    }

-- | 'broken', which no dot selects: its type is rank 2.
giveUp :: Reader n -> String -> n x
giveUp Reader {broken} = broken
