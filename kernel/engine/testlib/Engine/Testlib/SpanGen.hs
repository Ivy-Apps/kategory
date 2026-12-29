-- | Generators of an agent's span: how it starts, ends and what it used.
module Engine.Testlib.SpanGen (
    genAgentRole,
    genSpanStart,
    genSpanEnding,
    genTold,
    genUsage,
    genResponse,
    genModel,
    genCheckout,
    genAgentGone,
) where

import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Run.Stored.Concern (Concern (..))
import Engine.Run.Stored.Span (
    AgentGone (..),
    Checkout (..),
    Model (..),
    Provider (..),
    Response (..),
    SpanEnding (..),
    SpanOrigin (..),
    SpanStart (..),
    Told (..),
    Usage (..),
    parseHarness,
    parseModelId,
 )
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Id (SpanId (..))
import Shared.Testlib.ArtifactGen (genSha)
import Shared.Testlib.JsonGen (genIJsonNatural)
import Shared.Testlib.PathGen (genAbsPath)
import Shared.Testlib.TextGen (genNonBlank, genOneLine, genText)

genSpanStart :: Gen SpanStart
genSpanStart = do
    role <- AgentRole <$> genText
    -- Its own family, which the line leaves out, or another's.
    family <- Gen.choice [pure role, AgentRole <$> genText]
    SpanStart role family
        <$> Gen.mapMaybe parseHarness genText
        <*> genText
        <*> Gen.maybe (SpanId <$> genIJsonNatural)
        <*> Gen.maybe genModel
        <*> Gen.maybe (StateName <$> genText)
        <*> genCheckout
        <*> Gen.choice [pure Fresh, Continues . SpanId <$> genIJsonNatural]

-- | Each way a span ends: a hand-back of any token, or none with or without a closing message.
genSpanEnding :: Gen SpanEnding
genSpanEnding =
    Gen.choice
        [ WithHandback <$> genTold <*> genText
        , pure (NoHandback Nothing)
        , NoHandback . Just <$> genText
        ]

-- | A hand-back as told: by any token, or rejected with a reason.
genTold :: Gen Told
genTold =
    Gen.choice
        [ Told <$> Gen.enumBounded
        , Concerned
            <$> Gen.enumBounded
            <*> (Concern <$> Gen.nonEmpty (Range.linear 1 3) genText)
        , Rejected <$> genNonBlank
        ]

-- | Token counts, each reported or not, independently.
genUsage :: Gen Usage
genUsage =
    Usage
        <$> Gen.maybe genIJsonNatural
        <*> Gen.maybe genIJsonNatural
        <*> Gen.maybe genIJsonNatural
        <*> Gen.maybe genIJsonNatural
        <*> Gen.maybe genIJsonNatural

-- | Token counts and the model that answered, each reported or not.
genResponse :: Gen Response
genResponse = Response <$> genUsage <*> Gen.maybe (Gen.mapMaybe parseModelId genText)

-- | A model, its provider told or not.
genModel :: Gen Model
genModel = Model <$> genText <*> Gen.maybe (Provider <$> genText)

genAgentRole :: Gen AgentRole
genAgentRole =
    AgentRole
        <$> Gen.element ["implementer", "researcher", "fixer", "engineer", "reviewer"]

genCheckout :: Gen Checkout
genCheckout = Gen.choice [pure NoRepo, InRepo <$> genAbsPath <*> genSha]

-- | Why a child's agent is gone: its own handover, or the lead's release.
genAgentGone :: Gen AgentGone
genAgentGone = Gen.choice [HandoverBy <$> Gen.enumBounded, Released <$> genOneLine]
