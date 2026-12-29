-- | A task's state, as the CLI writes it.
module Facts.Workgraph.Data.Stored.CodecSpec (spec) where

import Data.Text qualified as Text
import Facts.Workgraph.Data.Stored.Codec (
    prStates,
    taskStateArgs,
    taskStateName,
 )
import Facts.Workgraph.Data.Stored.TaskState (TaskState (..))
import Facts.Workgraph.Testlib.SliceGen (genTaskState)
import Hedgehog (forAll, (===))
import Shared.Stored.StepArtifact (Url (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Run.Codec" $ do
    {- @state record task <id> <state> <pr>@ reads its word off 'prStates';
    the advice writes it with 'taskStateName': the two lists name the same states. -}
    it "reads_back_every_state_naming_its_pr_as_the_cli_writes_it" . hedgehog $ do
        moved <- forAll genTaskState
        let (name, pr) = Text.breakOn " " (taskStateArgs moved)
        case lookup name prStates of
            Just state -> state (Url (Text.drop 1 pr)) === moved
            Nothing -> taskStateName moved === "parked"

    it "names delivered as the CLI writes it" $
        taskStateArgs (Delivered (Url "https://github.com/o/r/pull/7"))
            `shouldBe` "delivered https://github.com/o/r/pull/7"
