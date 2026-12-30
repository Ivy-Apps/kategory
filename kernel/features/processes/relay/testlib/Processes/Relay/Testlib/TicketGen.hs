-- | Tickets for the relay's specs.
module Processes.Relay.Testlib.TicketGen (genTicket, genLaunchName, mostly) where

import Data.Set qualified as Set
import Data.Text (Text)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Relay.Data.Derived.Backend (Command (..))
import Processes.Relay.Data.Derived.Environment (parseName)
import Processes.Relay.Data.Derived.Process (Process (..), StartTime (..))
import Processes.Relay.Data.Derived.Ticket (
    LaunchName,
    Ticket (..),
    parseLaunchName,
 )
import Processes.Relay.Testlib.ProcessGen (genPid)
import Shared.Testlib.IdGen (genRunId)
import Shared.Testlib.PathGen (genAbsPath)
import Shared.Testlib.TextGen (genNonBlank)

genTicket :: Gen Ticket
genTicket =
    Ticket
        <$> genLaunchName
        <*> genRunId
        <*> genAbsPath
        <*> genAbsPath
        <*> genNonBlank
        <*> (Command <$> genAbsPath <*> Gen.list (Range.linear 0 4) genText)
        <*> (Set.fromList <$> Gen.list (Range.linear 0 4) (Gen.mapMaybe parseName genText))
        <*> (Process <$> genPid <*> (StartTime <$> genText))

genLaunchName :: Gen LaunchName
genLaunchName =
    Gen.mapMaybe parseLaunchName $
        Gen.text (Range.linear 1 12) (Gen.choice [Gen.alphaNum, Gen.element ['_', '-']])

genText :: Gen Text
genText = Gen.text (Range.linear 0 8) Gen.unicode

-- | The answer that goes on, nine times in ten, so a walk gets deep.
mostly :: a -> [a] -> Gen a
mostly good others = Gen.frequency [(9, pure good), (1, Gen.element (good : others))]
