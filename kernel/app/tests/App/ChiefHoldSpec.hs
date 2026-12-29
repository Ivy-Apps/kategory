-- | Which chief commands wait for the pages of a handover, a verdict for each.
module App.ChiefHoldSpec (spec) where

import App.ChiefHold (waitsForPages)
import App.Command (Command (Chief), parseCommand)
import App.Testlib.ChiefWorld (heldActs)
import App.Testlib.World (launchOf)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Run.Testlib.RunGen (loadSteps)
import Test.Hspec (
    Expectation,
    Spec,
    describe,
    expectationFailure,
    it,
    shouldBe,
 )

spec :: Spec
spec = describe "waitsForPages" $ do
    for_ heldActs $ \argv ->
        it ("holds " <> shown argv) (argv `waits` True)
    for_ free $ \argv ->
        it ("lets " <> shown argv <> " through") (argv `waits` False)
  where
    shown = Text.unpack . Text.unwords . take 4
    free =
        [ ["chief", "check"]
        , launchOf "main work"
        , ["chief", "revived", "0a1b2c3d", "--session", "s7"]
        , ["chief", "round-started", "ab00"]
        , ["chief", "archive", "0a1b2c3d", "--ended", "gone", "--session", "s7"]
        , ["chief", "open"]
        , ["chief", "acts"]
        , ["chief", "watch"]
        , ["chief", "seen", "ab00"]
        , ["chief", "take", "ab00"]
        ]

waits :: [Text] -> Bool -> Expectation
waits argv verdict = do
    steps <- loadSteps
    case parseCommand steps argv of
        Right (_, Right (Chief step)) -> waitsForPages step `shouldBe` verdict
        _ -> expectationFailure ("no chief command: " <> show argv)
