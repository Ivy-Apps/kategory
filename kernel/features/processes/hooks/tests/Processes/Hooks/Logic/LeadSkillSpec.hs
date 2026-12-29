module Processes.Hooks.Logic.LeadSkillSpec (spec) where

import Data.Char (isSpace)
import Data.Foldable (for_)
import Data.Text qualified as Text
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Hooks.Data.Derived.Job
import Processes.Hooks.Logic.LeadSkill
import Shared.Stored.FlowName (LedFlow (TenX))
import Shared.Stored.Text (parseVerbatim, verbatimText)
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the hooks" $
    describe "the words typed after a lead skill" $ do
        it
            "ask to take a run over at any leading resume, with a run id or not, never a goal"
            $ map
                typedOf
                [ "resume 0a1b2c3d"
                , "  resume   0a1b2c3d\n"
                , "resume"
                , " resume\n"
                , "resume the old work"
                , "resume 0a1b2c3d now"
                ]
                `shouldBe` replicate 6 (Just Resume)

        it "take a run over under its flow's skill when a resume prompt is typed" $ do
            resumePrompt TenX (runId "0a1b2c3d") `shouldBe` "/10x-engineer resume 0a1b2c3d"
            for_ [minBound ..] $ \flow -> do
                let (skill, args) = Text.breakOn " " (resumePrompt flow (runId "0a1b2c3d"))
                (leadSkill =<< Text.stripPrefix "/" skill, typedOf args)
                    `shouldBe` (Just (flowSkill flow), Just Resume)

        it "are a goal when resume does not lead them" $
            map typedOf ["fix the resume page", "resumed work"]
                `shouldBe` map (fmap Goal . parseVerbatim) ["fix the resume page", "resumed work"]

        it "are a goal word for word, a take-over, or nothing when blank" $
            hedgehog $ do
                typed <-
                    forAll
                        ( Gen.choice
                            [ Gen.text (Range.linear 0 40) Gen.unicode
                            , Gen.element ["", " \n\t", "resume 0a1b2c3d", "resume", "fix  it\nnow "]
                            ]
                        )
                case typedOf typed of
                    Just (Goal goal) -> verbatimText goal === typed
                    Just Resume -> take 1 (Text.words typed) === ["resume"]
                    Nothing -> Text.all isSpace typed === True
