-- | Generators for the protocol's advice: the actions 'State.Protocol.Advice.deliver' prints.
module State.Protocol.ActionGen (genAction) where

import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Protocol.Advice (Action, Assignment (..), End (..))
import State.Protocol.Advice qualified as Advice
import State.Protocol.Record (Option, commandOption)
import State.Run.EventGen (
    genAgentRole,
    genOneLine,
    genQuestion,
    genRunId,
    genSliceId,
    genStop,
    genTaskId,
    genText,
    genWorker,
 )
import State.Run.Fold (Triaging (..))
import State.Step.Artifact (Url (..))

-- | An action of any arm 'State.Protocol.Advice.deliver' prints.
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
                [ Advice.CiOn . Advice.PrsKnown <$> Gen.nonEmpty (Range.linear 1 3) genUrl
                , pure (Advice.CiOn Advice.PrUnknown)
                , Advice.MergeOf <$> genText
                ]
        , Advice.Resume <$> genRunId <*> genText
        , Advice.TriageStop <$> genRunId <*> Gen.maybe genTaskId <*> genStop
        , Advice.TriageHandback <$> genAgentRole <*> genOneLine
        , Advice.AwaitWorker <$> genWorker
        , Advice.AwaitChildren <$> Gen.nonEmpty (Range.linear 1 3) genTaskId
        , Advice.AwaitMerge
            <$> Gen.nonEmpty (Range.linear 1 3) ((,) <$> genTaskId <*> Gen.maybe genUrl)
        , Advice.Run <$> Gen.nonEmpty (Range.linear 1 3) genOption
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
