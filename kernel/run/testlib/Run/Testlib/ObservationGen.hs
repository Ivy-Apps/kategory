-- | Generators of what hooks and hand-backs observe of a run.
module Run.Testlib.ObservationGen (
    genObservation,
    genDenial,
    genWakeDecision,
    genQuiet,
    aWait,
    genWatchdogWait,
    genHandbackRefusal,
    genSelfResume,
    genTokens,
) where

import Data.Maybe (fromMaybe)
import Data.Time (UTCTime (..), addUTCTime)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Testlib.DecisionGen (genDecision)
import Engine.Testlib.SpanGen (genAgentRole)
import Facts.Review.Testlib.FindingGen qualified as Review
import Facts.Review.Testlib.ReviewerGen (genRepair)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Handbacks.Data.Stored.Refusal qualified as HandbackRefusal
import Processes.Handover.Data.Stored.SelfResume (
    Launch (..),
    SelfResume (..),
    Successor (..),
    Tokens (..),
 )
import Processes.Hooks.Data.Stored.Denial (
    Denial (..),
    DeniedCall (..),
    Denier (..),
    GuardName (..),
    RuleName (..),
    ToolCallId (..),
    ToolName (..),
    Verdict (..),
 )
import Processes.Hooks.Data.Stored.Observation (
    FlagName (..),
    InputRepair (..),
    Observation (..),
    Quiet (..),
    WakeDecision (..),
    WatchdogWait,
    parseAttempts,
    watchdogWait,
 )
import Shared.Stored.HttpStatus (parseHttpStatus)
import Shared.Stored.Id (AgentId (..), Key (..), SpanId (..))
import Shared.Testlib.ArtifactGen (genSha)
import Shared.Testlib.IdGen (genKey, genRunId, genTime)
import Shared.Testlib.JsonGen (genIJsonNatural)
import Shared.Testlib.TextGen (genNonBlank, genText, genWildText)

-- | Any observation, of every case.
genObservation :: Gen Observation
genObservation =
    Gen.choice
        [ AgentErrored
            <$> genKey
            <*> Gen.enumBounded
            <*> genText
        , SessionEnded <$> Gen.enumBounded <*> Gen.maybe genIJsonNatural
        , WatchdogWaited <$> genWatchdogWait
        , WakeArmed <$> genQuiet
        , WakeChecked <$> genWakeDecision <*> genQuiet
        , HandoverContext <$> genTokens
        , ResumeContext <$> genTokens
        , ItemLoaded <$> genIJsonNatural <*> genTokens
        , HandbackRefused
            <$> genKey
            <*> genAgentRole
            <*> Gen.maybe (SpanId <$> genIJsonNatural)
            <*> genHandbackRefusal
            <*> genText
        , HandbackRepaired
            <$> genAgentRole
            <*> Review.genFindingId
            <*> genRepair
        , DecisionMade <$> genDecision
        , CallDenied <$> genDenial
        , InputRepaired <$> (InputRepair . FlagName <$> genText <*> genText <*> genText)
        ]

-- | Any denial, of every case, its names rich in line breaks and control characters.
genDenial :: Gen Denial
genDenial =
    Denial
        <$> Gen.choice [pure Main, AgentKey . AgentId <$> genWildText]
        <*> Gen.maybe (ToolCallId <$> genWildText)
        <*> Gen.choice
            [ ShellCall <$> genWildText
            , OtherCall . ToolName <$> genWildText
            ]
        <*> Gen.choice
            [ Guard . GuardName <$> genWildText
            , Reviewer . Denied <$> Gen.maybe (RuleName <$> genWildText)
            , pure (Reviewer NoVerdict)
            , pure (Reviewer Unavailable)
            ]
        <*> genWildText

-- | Any hand-back refusal, of every case.
genHandbackRefusal :: Gen HandbackRefusal.Refusal
genHandbackRefusal =
    Gen.choice
        [ pure HandbackRefusal.NoToken
        , HandbackRefusal.NoArea <$> genText
        , HandbackRefusal.NoSimplified <$> Gen.maybe genSha
        , HandbackRefusal.NotAwaitable <$> genText <*> Gen.maybe genRunId
        , HandbackRefusal.Why <$> genText
        ]

-- | Any wake decision, of every case.
genWakeDecision :: Gen WakeDecision
genWakeDecision = Gen.choice [Woke <$> Gen.enumBounded, Slept <$> Gen.enumBounded]

genQuiet :: Gen Quiet
genQuiet = Quiet <$> Gen.integral (Range.linear 0 (24 * 3600))

-- | Any self-resume step, of every case.
genSelfResume :: Gen SelfResume
genSelfResume =
    Gen.choice
        [ HardStopCrossed <$> genTokens
        , DrainStarted <$> genTokens
        , SpawnRefused <$> Gen.maybe (AgentRole <$> genText) <*> Gen.enumBounded
        , pure DrainFinished
        , SuccessorLaunched
            <$> ( Launch
                    <$> (Successor <$> genNonBlank <*> genNonBlank <*> genNonBlank)
                    <*> Gen.integral (Range.linear 1 50)
                )
        , RelayRefused <$> Gen.enumBounded
        , pure PredecessorEnded
        , pure Revived
        ]

-- | Any context size, up to two million tokens.
genTokens :: Gen Tokens
genTokens = Tokens <$> Gen.integral (Range.linear 0 2000000)

{- | A wait from and to these times, of this many failed attempts, the last
with this HTTP status: a test's own, so a bad one is the test's bug.
-}
aWait :: UTCTime -> UTCTime -> Natural -> Natural -> WatchdogWait
aWait from to tries got = fromMaybe (error "a test's wait is no wait") $ do
    failed <- parseAttempts tries
    status <- parseHttpStatus got
    watchdogWait from to failed status

-- | A wait of whole milliseconds, its end at or after its start.
genWatchdogWait :: Gen WatchdogWait
genWatchdogWait = do
    from <- genTime
    lasted <- Gen.integral (Range.linear 0 (6 * 3600 * 1000))
    tries <- Gen.mapMaybe parseAttempts (Gen.integral (Range.linear 1 1000))
    got <- Gen.mapMaybe parseHttpStatus (Gen.integral (Range.linear 100 599))
    Gen.just
        (pure (watchdogWait from (addUTCTime (fromInteger lasted / 1000) from) tries got))
