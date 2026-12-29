module Processes.Handover.View.ContextSpec (spec) where

import Control.Monad ((<=<))
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Hedgehog (Gen, annotateShow, assert, cover, failure, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Handover.Data.Stored.SelfResume (Tokens (..))
import Processes.Handover.Logic.Context
import Processes.Handover.View.Context
import Shared.Stored.FlowName (FlowName (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)
import Text.Read (readMaybe)

spec :: Spec
spec = describe "Processes.Handover.View.Context" $ do
    describe "crossings" $ do
        it "takes a role's limits, else other's, and the main session's for no role" $ do
            let own = Limits (Tokens 1) (Tokens 2)
                other = Limits (Tokens 3) (Tokens 4)
                main = Limits (Tokens 5) (Tokens 6)
                table = ContextLimits main (Map.fromList [("engineer", own)]) mempty other
            for_
                [ (Nothing, main)
                , (Just (AgentRole "engineer"), own)
                , (Just (AgentRole "reviewer"), other)
                ]
                $ \(role, expected) -> limitsFor table role `shouldBe` expected
        it
            "gives a flow the table names its own limits, and every other flow the main session's"
            $ do
                let fleet = Limits (Tokens 1) (Tokens 2)
                    role = Limits (Tokens 3) (Tokens 4)
                    main = Limits (Tokens 5) (Tokens 6)
                    table =
                        ContextLimits
                            main
                            (Map.fromList [("engineer", role)])
                            (Map.fromList [("fleet", fleet)])
                            role
                [(flow, flowLimits table flow) | flow <- [minBound .. maxBound]]
                    `shouldBe` [ (EngineerFlow, main)
                               , (TenXFlow, main)
                               , (ArchitectFlow, main)
                               , (UpgraderFlow, main)
                               , (FleetFlow, fleet)
                               , (ReviewFlow, main)
                               , (PrReviewFlow, main)
                               ]

    describe "contextLine" $ do
        let mainLimits = Limits (Tokens 300000) (Tokens 600000)
        it "shows a main lead its room to the handover limit" $
            contextLine mainLimits (Tokens 77000)
                `shouldBe` "context 77k · handover 300k · room 223k\n"
        it "floors the context to whole k, so context and room add up to the handover" $
            contextLine mainLimits (Tokens 189999)
                `shouldBe` "context 189k · handover 300k · room 111k\n"
        it "shows the drain and the hard stop, no room, at the handover limit" $
            contextLine mainLimits (Tokens 300000)
                `shouldBe` "context 300k · draining · hard stop 600k\n"
        it "shows the drain past the hard stop" $
            contextLine mainLimits (Tokens 612400)
                `shouldBe` "context 612k · draining · hard stop 600k\n"
        it
            "shows below the handover limit the context within 1k below it, and room of at least 1k that fills it up to the handover"
            . hedgehog
            $ do
                limits <- forAll genWholeKLimits
                context <- forAll (Gen.integral (Range.linear 0 (count limits.warn - 1)))
                case shown (contextLine limits (Tokens context)) of
                    ShownRoom contextK handoverK room -> do
                        assert (contextK * 1000 <= context && context < contextK * 1000 + 1000)
                        handoverK * 1000 === count limits.warn
                        contextK + room === handoverK
                        assert (room >= 1)
                    other -> annotateShow other >> failure
        it "shows the drain form exactly when the context reached the handover limit"
            . hedgehog
            $ do
                limits <- forAll genWholeKLimits
                context <- forAll (Tokens <$> Gen.integral (Range.linear 0 900000))
                let crossed = WarnCrossed `elem` reached limits context
                cover 10 "crossed" crossed
                cover 10 "below" (not crossed)
                case shown (contextLine limits context) of
                    ShownDrain contextK hardStopK -> do
                        assert crossed
                        contextK === count context `div` 1000
                        hardStopK * 1000 === count limits.stop
                    ShownRoom {} -> assert (not crossed)
                    other -> annotateShow other >> failure
        it "never leaves the drain and never grows the room as the context grows"
            . hedgehog
            $ do
                limits <- forAll genWholeKLimits
                smaller <- forAll (Gen.integral (Range.linear 0 900000))
                larger <- forAll (Gen.integral (Range.linear smaller 900000))
                let at = shown . contextLine limits . Tokens
                case (at smaller, at larger) of
                    (ShownRoom _ _ before, ShownRoom _ _ after) -> assert (after <= before)
                    (ShownRoom {}, ShownDrain {}) -> pure ()
                    (ShownDrain {}, ShownDrain {}) -> pure ()
                    other -> annotateShow other >> failure

    describe "tokensText" $ do
        it
            "prints tokens, tenths of a thousand below 10k, thousands from it, rounded down"
            $ map (tokensText . Tokens) [850, 1449, 9999, 10000, 18999]
                `shouldBe` ["~850", "~1.4k", "~9.9k", "~10k", "~18k"]
  where
    count (Tokens tokens) = tokens

-- | Limits in whole k, as @hooks/context.json@ sets them: the hard stop at or past the handover.
genWholeKLimits :: Gen Limits
genWholeKLimits = do
    warnK <- Gen.integral (Range.linear 1 700)
    stopK <- Gen.integral (Range.linear warnK 800)
    pure (Limits (Tokens (warnK * 1000)) (Tokens (stopK * 1000)))

-- | A context line as its reader takes it, each number in k.
data Shown
    = -- | The context, the handover limit and the room left to it.
      ShownRoom Natural Natural Natural
    | -- | The context and the hard stop.
      ShownDrain Natural Natural
    | ShownOther Text
    deriving stock (Show)

shown :: Text -> Shown
shown said = fromMaybe (ShownOther said) $ case Text.words said of
    ["context", context, "·", "handover", handover, "·", "room", room] ->
        ShownRoom <$> k context <*> k handover <*> k room
    ["context", context, "·", "draining", "·", "hard", "stop", hardStop] ->
        ShownDrain <$> k context <*> k hardStop
    _ -> Nothing
  where
    k = readMaybe . Text.unpack <=< Text.stripSuffix "k"
