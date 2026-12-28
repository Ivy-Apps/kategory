-- | What a run's hand-back tells the run above of its tasks' IMPORTANT rulings.
module Processes.Handbacks.Logic.ImportantSpec (spec) where

import Engine.Run.Stored.Weight (Weight (..))
import Facts.Questions.Api (handback)
import Facts.Workgraph.Api (importantLines)
import Facts.Workgraph.Testlib.TaskWorks (ruledInReview)
import Processes.Handbacks.Logic.Handback (Handback (..), parseHandback)
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Processes.Handbacks.Logic.Important" $ do
    describe "a task whose child ruled IMPORTANT" $ do
        it
            "makes its run's READY important to the run above, naming the task and its PR"
            $ map
                ( fmap
                    ( \fan ->
                        (.important)
                            <$> parseHandback
                                (handback "READY done" (runId "sub") (importantLines fan) [])
                    )
                    . ruledInReview
                )
                [Routine, Important]
                `shouldBe` [ Right (Right [])
                           , Right
                                ( Right
                                    ["task t1 https://pr/1: a ruling on its work is IMPORTANT: bold in its PR body"]
                                )
                           ]
