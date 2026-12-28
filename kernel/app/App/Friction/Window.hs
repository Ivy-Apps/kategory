{- | How far back the friction report goes, on its own so that "App.Command"
can name it without importing the rows "App.Friction" ranks.
-}
module App.Friction.Window (defaultDays) where

-- | The days the window goes back when no start is given.
defaultDays :: Int
defaultDays = 3
