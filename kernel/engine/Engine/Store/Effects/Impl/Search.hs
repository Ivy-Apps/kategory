{- | Full-text ranking on SQLite's FTS5, in a database of its own that lives
in memory only: the texts and words touch no disk, and the store none of it.
-}
module Engine.Store.Effects.Impl.Search (ranked) where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Database.SQLite.Simple (
    Only (..),
    executeMany,
    execute_,
    query,
    withConnection,
    withTransaction,
 )
import Engine.Store.Search (Doc (..), Word, matchText)
import Prelude hiding (Word)

{- | The runs with a text that holds any of the words, each once, best first.
Of equal runs the one whose matching text came first leads.
-}
ranked :: NonEmpty Word -> [Doc] -> IO [Text]
ranked words' docs = withConnection ":memory:" $ \conn -> do
    execute_ conn "PRAGMA temp_store = MEMORY"
    execute_
        conn
        "CREATE VIRTUAL TABLE docs USING fts5(run UNINDEXED, text, tokenize = 'unicode61 remove_diacritics 2')"
    withTransaction conn $
        executeMany
            conn
            "INSERT INTO docs (run, text) VALUES (?, ?)"
            [(doc.run, doc.text) | doc <- docs]
    -- min(rank) is the whole rule from a run's texts to its rank: its best one, as a better rank is lower.
    map fromOnly
        <$> query
            conn
            "SELECT run FROM docs WHERE docs MATCH ? GROUP BY run ORDER BY min(rank), min(rowid)"
            (Only (matchText words'))
