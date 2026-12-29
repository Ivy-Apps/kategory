-- | Generators for the protocol's advice: the actions 'App.Next.deliver' prints.
module App.Testlib.ActionGen (genAction) where

import App.Next (Action, Assignment (..), End (..))
import App.Next qualified as Advice
import App.Record (Option, commandOption)
import Data.List.NonEmpty (NonEmpty)
import Engine.Testlib.ChildGen (genStop)
import Engine.Testlib.SpanGen (genAgentRole)
import Facts.Questions.Testlib.QuestionGen (genQuestion)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Run.Fold (Triaging (..))
import Run.Testlib.SessionGen (genWorker)
import Shared.Stored.StepArtifact (Url (..))
import Shared.Testlib.IdGen (genRunId, genSliceId, genTaskId)
import Shared.Testlib.TextGen (genOneLine, genText)

-- | An action of any arm 'App.Next.deliver' prints.
genAction :: Gen Action
genAction =
    Gen.choice
        [ Advice.Spawn <$> genAgentRole <*> Gen.maybe genAssignment
        , Advice.Ask <$> Gen.enumBounded <*> genText
        , Advice.Triage
            <$> genQuestion
            <*> Gen.element [RulesOrForwards, RulesOnly, ForwardsOnly]
        , Advice.AwaitAnswer <$> genQuestion
        , Advice.OnHold <$> genQuestion <*> genOneLine
        , Advice.AwaitOn
            <$> Gen.choice
                [ Advice.CiOn . Advice.PrsKnown <$> few genUrl
                , pure (Advice.CiOn Advice.PrUnknown)
                , Advice.MergeOf <$> genText
                ]
        , Advice.Resume <$> genRunId <*> genText
        , Advice.TriageStop <$> genRunId <*> Gen.maybe genTaskId <*> genStop
        , Advice.TriageHandback <$> genAgentRole <*> genOneLine
        , Advice.AwaitWorker <$> genWorker
        , Advice.AwaitChildren <$> few genTaskId
        , Advice.AwaitMerge <$> few ((,) <$> genTaskId <*> Gen.maybe genUrl)
        , Advice.Run <$> few genOption
        , Advice.Stopped <$> genStop
        , Advice.Done
            <$> Gen.choice
                [ OutputEnd <$> Gen.maybe genUrl
                , ArchitectEnd "/notes.md"
                    <$> Gen.maybe genUrl
                    <*> Gen.list (Range.linear 0 2) genUrl
                , pure (ReviewEnd Nothing)
                ]
        ]
  where
    few :: Gen a -> Gen (NonEmpty a)
    few = Gen.nonEmpty (Range.linear 1 3)
    genAssignment =
        Gen.choice [ForTask <$> genTaskId, ForSlice <$> genSliceId]
    genUrl = Url <$> Gen.element ["https://pr/1", "https://pr/2"]
    -- The kinds of command the kernel offers: a @state@ call, a wait, a shell command.
    genOption :: Gen Option
    genOption =
        commandOption
            <$> Gen.element
                [ "state record plan.done"
                , "state slice drop <id>"
                , "end your turn"
                , "wait for each reviewer"
                , "gh pr checks <n>"
                ]
            <*> genText
