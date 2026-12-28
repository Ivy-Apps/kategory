-- | A generator of the design decisions a run logs.
module Engine.Testlib.DecisionGen (genDecision) where

import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Decision (DecidedBy (..), Decision (..))
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Shared.Stored.Text (parseVerbatim)
import Shared.Testlib.TextGen (genWildText)

-- | Any decision, its role and words rich in line breaks and control characters.
genDecision :: Gen Decision
genDecision =
    Decision
        <$> Gen.choice [pure Lead, Worker . AgentRole <$> genWildText]
        <*> Gen.enumBounded
        <*> Gen.mapMaybe parseVerbatim genWildText
