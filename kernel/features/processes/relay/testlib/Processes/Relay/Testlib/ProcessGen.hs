-- | Process ids for the relay's specs.
module Processes.Relay.Testlib.ProcessGen (genPid, knownPid) where

import Data.Maybe (fromMaybe)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Relay.Data.Derived.Process (Pid, pidOf)

genPid :: Gen Pid
genPid = knownPid <$> Gen.integral (Range.linear 1 (2 ^ (31 :: Int) - 1))

knownPid :: Natural -> Pid
knownPid number =
    fromMaybe (error ("not a process id: " <> show number)) (pidOf number)
