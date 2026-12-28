-- | Generators of a run's start, its sessions and its labels.
module Run.Testlib.SessionGen (
    genHandover,
    genSession,
    genAgentLaunch,
    genNeed,
    genStart,
    genAsker,
    genRunLabels,
    genRunLabel,
    runLabels,
    genWorker,
    genStanding,
    launchIn,
    sessionBegun,
) where

import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Testlib.ChildGen (genPrincipal, genStop)
import Engine.Testlib.SpanGen (genAgentRole, genModel)
import Facts.Questions.Data.Stored.Asking (Asker (..))
import Facts.Questions.Data.Stored.Need (Need (..))
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Run.Event
import Run.Fold (Worker (..), WorkerNode (OnNoNode))
import Run.Lifecycle (Standing (..))
import Shared.Stored.Trigger (Trigger (..))
import Shared.Testlib.IdGen (genRunId, genTaskRef, genTime)
import Shared.Testlib.PathGen (genAbsPath, genUri)
import Shared.Testlib.Spelled (absolutePath, titled)
import Shared.Testlib.TaskGen (genRepo, genRunFlow)
import Shared.Testlib.TextGen (genNonBlank, genSet, genText, genVerbatim)

genHandover :: Gen Handover
genHandover =
    Handover
        <$> Gen.enumBounded
        <*> genVerbatim
        <*> Gen.nonEmpty (Range.linear 1 3) genVerbatim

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

genNeed :: Gen Need
genNeed =
    Need
        <$> genNonBlank
        <*> (Set.fromList <$> Gen.list (Range.linear 0 3) genTaskRef)
        <*> Gen.maybe genUri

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

genAsker :: Gen Asker
genAsker =
    Gen.choice
        [pure Itself, Subagent . AgentRole <$> genText, ChildRun <$> genRunId]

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
    SessionStarted (Session (Harness "claude-code") Nothing Nothing trigger Nothing)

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
