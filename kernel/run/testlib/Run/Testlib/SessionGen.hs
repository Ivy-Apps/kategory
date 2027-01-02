-- | Generators of a run's start, its sessions and its labels.
module Run.Testlib.SessionGen (
    genHandover,
    handoverOf,
    genSession,
    genAgentLaunch,
    genStart,
    genRunLabels,
    genRunLabel,
    runLabels,
    genWorker,
    genStanding,
    launchIn,
    sessionBegun,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Event (
    AgentLaunch (..),
    EngineEvent (..),
    Session (..),
    Start (..),
 )
import Engine.Run.Stored.Span (HandoverReason (..), Harness (..), parseHarness)
import Engine.Testlib.ChildGen (genPrincipal, genStop)
import Engine.Testlib.SpanGen (genAgentRole, genModel)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handover.Data.Stored.Handover (Handover (..))
import Run.Event
import Run.Lifecycle (Standing (..))
import Run.State (Worker (..), WorkerNode (OnNoNode))
import Shared.Stored.Id (AgentId (..), SessionId (..), parseSessionId)
import Shared.Stored.RunLabel (RunLabel, parseRunLabel)
import Shared.Stored.StepArtifact (
    Branch (..),
    Repo (..),
 )
import Shared.Stored.Trigger (Trigger (..))
import Shared.Testlib.IdGen (genTime)
import Shared.Testlib.JsonGen (genIJsonNatural)
import Shared.Testlib.PathGen (genAbsPath)
import Shared.Testlib.Spelled (absolutePath, titled, verbatim)
import Shared.Testlib.TaskGen (genRepo, genRunFlow)
import Shared.Testlib.TextGen (genNonBlank, genSet, genText, genVerbatim)

genHandover :: Gen Handover
genHandover =
    Handover
        <$> Gen.enumBounded
        <*> genVerbatim
        <*> Gen.nonEmpty (Range.linear 1 3) genVerbatim
        <*> Gen.set (Range.linear 0 3) genIJsonNatural

-- | A hand-over for this reason, with these next steps.
handoverOf :: HandoverReason -> NonEmpty Text -> Handover
handoverOf reason next = Handover reason (verbatim "s") (fmap verbatim next) mempty

genSession :: Gen Session
genSession =
    Session
        <$> Gen.mapMaybe parseHarness genText
        <*> Gen.maybe genAbsPath
        <*> Gen.maybe genAbsPath
        <*> Gen.choice
            [ByInit <$> Gen.maybe (AgentId <$> genText), ByHarness <$> Gen.enumBounded]
        <*> Gen.maybe genModel

genAgentLaunch :: Gen AgentLaunch
genAgentLaunch =
    AgentLaunch
        <$> genRepo
        <*> genAbsPath
        <*> (Branch <$> genText)
        <*> genNonBlank
        <*> Gen.mapMaybe parseSessionId genText

genWorker :: Gen Worker
genWorker =
    Worker
        <$> genAgentRole
        <*> genAgentRole
        <*> Gen.integral (Range.linear 1 99)
        <*> pure OnNoNode

-- | Labels for a test, each a valid one.
runLabels :: [Text] -> Set RunLabel
runLabels =
    Set.fromList . map (fromMaybe (error "a test's label is valid") . parseRunLabel)

{- | None to a few labels, half the time none, as most events carry: the
shortest and longest a label may be, and its every character, drawn.
-}
genRunLabels :: Gen (Set RunLabel)
genRunLabels =
    Gen.frequency
        [ (1, pure Set.empty)
        , (1, Set.fromList <$> Gen.list (Range.linear 1 3) genRunLabel)
        ]

genRunLabel :: Gen RunLabel
genRunLabel =
    Gen.just
        ( parseRunLabel
            <$> Gen.choice
                [ Text.singleton <$> end
                , (\a middle b -> Text.cons a (Text.snoc middle b))
                    <$> end
                    <*> Gen.text (Range.linear 0 61) (Gen.choice [end, Gen.element ['-', '_', '.']])
                    <*> end
                ]
        )
  where
    end = Gen.choice [Gen.alphaNum, Gen.element ['A', 'Z', 'a', 'z', '0', '9']]

genStart :: Gen Start
genStart =
    Start
        <$> genRunFlow
        <*> Gen.string (Range.linear 1 30) Gen.unicode
        <*> genPrincipal
        <*> genSet Gen.enumBounded
        <*> genAbsPath
        <*> Gen.maybe genRepo
        <*> Gen.maybe genTime

genStanding :: Gen Standing
genStanding = Gen.choice [pure RunActive, pure RunFinished, RunStopped <$> genStop]

-- | A session of Claude Code starting on the run, for this reason.
sessionBegun :: Trigger -> Event
sessionBegun trigger =
    OfEngine
        (SessionStarted (Session (Harness "claude-code") Nothing Nothing trigger Nothing))

-- | An agent launched in this session.
launchIn :: SessionId -> AgentLaunch
launchIn session =
    AgentLaunch
        { repo = Repo "o" "r"
        , worktree = absolutePath "/work/b"
        , branch = Branch "fix/login"
        , title = titled "Fix the login redirect"
        , session
        }
