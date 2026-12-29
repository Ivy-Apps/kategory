{- | What chief did for the user, read from its own log alone, so one log always
gives one list.
-}
module Processes.Chief.View.Acts (
    Row (..),
    actsDone,
    newestShown,
) where

import Data.List (genericLength, genericSplitAt, sortOn)
import Data.Ord (Down (..))
import Data.Time (UTCTime)
import Engine.Run.Stored.Event (AgentLaunch, EngineEvent (Launched))
import Numeric.Natural (Natural)
import Processes.Chief.Data.Stored.Event (Act (..), ChiefEvent (..), Deed)
import Run.Event (Envelope (..), Event (Chief, OfEngine))

data Row
    = DeedRow UTCTime Deed
    | -- | An agent it launched, a round's too.
      LaunchRow UTCTime AgentLaunch
    | -- | How many acts are older than those shown.
      MoreRow Natural
    deriving stock (Eq, Show)

{- | The newest acts in chief's kept lines, newest first. By seq: a clock can
step back.
-}
actsDone :: [Envelope] -> [Row]
actsDone kept =
    shown <> [MoreRow (genericLength older) | not (null older)]
  where
    (shown, older) =
        genericSplitAt newestShown (foldMap rowOf (sortOn (Down . (.seq)) kept))
    rowOf line = case line.event of
        Chief (Acted (Did deed _)) -> [DeedRow line.ts deed]
        Chief (Acted (Marked _ _)) -> []
        Chief (ItemsShown _) -> []
        OfEngine (Launched launch) -> [LaunchRow line.ts launch]
        _ -> []

newestShown :: Natural
newestShown = 50
