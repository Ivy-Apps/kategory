{- | What chief did for the user, read from its own log alone, so one log always
gives one list.
-}
module State.Protocol.ActsView (
    Row (..),
    actsDone,
    newestShown,
) where

import Data.List (genericDrop, genericLength, genericTake, sortOn)
import Data.Ord (Down (..))
import Data.Time (UTCTime)
import Numeric.Natural (Natural)
import State.Run.ChiefEvent (Act (Did), ChiefEvent (Acted), Deed)
import State.Run.Event (AgentLaunch, Envelope (..), Event (Chief, Launched))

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
    genericTake newestShown done <> [MoreRow more | more > 0]
  where
    done = concatMap rowOf (sortOn (Down . (.seq)) kept)
    more = genericLength (genericDrop newestShown done)
    rowOf line = case line.event of
        Chief (Acted (Did deed _)) -> [DeedRow line.ts deed]
        Launched launch -> [LaunchRow line.ts launch]
        _ -> []

newestShown :: Natural
newestShown = 50
