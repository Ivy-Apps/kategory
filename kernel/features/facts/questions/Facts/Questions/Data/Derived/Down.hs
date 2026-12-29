-- | An answer on its way from the run that holds it to the child that asked.
module Facts.Questions.Data.Derived.Down (
    Down (..),
    Sent (..),
) where

import Facts.Questions.Data.Stored.Decider (Decider (..))
import Shared.Stored.Id (RunId)
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply qualified as Ask (Reply (..))
import Shared.Stored.Text (OneLine)

{- | An answer on its way down: the run that holds it, the child that asked
it of that run, the question and its answer.
-}
data Down = Down {above :: RunId, child :: RunId, qid :: QId, sent :: Sent}

-- | What goes down: the answer and who decided it, or why the question is parked.
data Sent = Replied Ask.Reply Decider | ParkedFor OneLine
