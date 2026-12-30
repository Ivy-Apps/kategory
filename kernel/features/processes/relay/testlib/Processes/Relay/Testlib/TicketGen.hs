-- | Tickets for the relay's specs.
module Processes.Relay.Testlib.TicketGen (genTicket, mostly) where

import Data.Set qualified as Set
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Relay.Data.Derived.Backend (Command (..))
import Processes.Relay.Data.Derived.Environment (parseName)
import Processes.Relay.Data.Derived.Process (Process (..), StartTime (..))
import Processes.Relay.Data.Derived.Ticket (Ticket (..))
import Processes.Relay.Testlib.ProcessGen (genPid)
import Shared.Testlib.IdGen (genRunId)
import Shared.Testlib.PathGen (genAbsPath)
import Shared.Testlib.TextGen (genText)

genTicket :: Gen Ticket
genTicket =
    Ticket
        <$> genRunId
        <*> genAbsPath
        <*> genAbsPath
        <*> (Command <$> genAbsPath <*> Gen.list (Range.linear 0 4) genText)
        <*> (Set.fromList <$> Gen.list (Range.linear 0 4) (Gen.mapMaybe parseName genText))
        <*> (Process <$> genPid <*> (StartTime <$> genText))

-- | The answer that goes on, nine times in ten, so a walk gets deep.
mostly :: a -> [a] -> Gen a
mostly good others = Gen.frequency [(9, pure good), (1, Gen.element (good : others))]
