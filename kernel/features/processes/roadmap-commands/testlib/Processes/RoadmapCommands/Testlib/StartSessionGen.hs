-- | What is known of the session of a start.
module Processes.RoadmapCommands.Testlib.StartSessionGen (genStartSession, overAt) where

import Data.Time (UTCTime (..), fromGregorian)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Processes.RoadmapCommands.Api (StartSession (..))

-- | Each case there is, a run of its own over at 'overAt'.
genStartSession :: Gen StartSession
genStartSession =
    Gen.element [OwnRunOver overAt, OwnRunGoesOn, NoRunAndDead, NoRunMaybeAlive]

overAt :: UTCTime
overAt = UTCTime (fromGregorian 2026 12 28) 0
