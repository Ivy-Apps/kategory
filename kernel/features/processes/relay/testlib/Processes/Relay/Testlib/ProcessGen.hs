-- | Process ids for the relay's specs.
module Processes.Relay.Testlib.ProcessGen (genPid, knownPid) where

import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Relay.Data.Derived.Process (Pid, pidOf)
import Shared.Testlib.Spelled (spelled)

genPid :: Gen Pid
genPid = knownPid <$> Gen.integral (Range.linear 1 (2 ^ (31 :: Int) - 1))

knownPid :: Natural -> Pid
knownPid = spelled "not a process id" pidOf
