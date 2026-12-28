{- | @state feedback@ over the test doubles: it logs the user's sentiment and
words, and the run reads it nowhere.
-}
module App.Shell.FeedbackSpec (spec) where

import App.Testlib.World
import Data.Foldable (for_)
import Data.Text qualified as Text
import Facts.Feedback.Api (FeedbackEvent (FedBack))
import Facts.Feedback.Data.Stored.Feedback (Sentiment (..))
import Run.Event (Envelope (..), Event (OfFeedback))
import Shared.Testlib.Spelled (titled)
import Test.Hspec (Spec, before, describe, it, shouldBe)

spec :: Spec
spec = describe "the user's feedback over the doubles" $ before newWorld $ do
    for_
        [ ("a run just started", [])
        , ("a run at implement", Record ["fuel.set", "balanced"] : toImplement)
        , ("a finished run", balancedPath)
        ]
        $ \(name, acts) ->
            it ("logs it at " <> name <> ", state next byte for byte as before") $ \world -> do
                _ <- driveOut world acts
                next <- state world ["next"]
                fed <-
                    called world ["feedback", "--sentiment", "negative", "make", "it", "blue"]
                again <- state world ["next"]
                events <- map (.event) <$> logged world
                ( map (Text.takeWhile (/= ' ')) (recorded fed)
                    , drop 1 fed
                    , take 1 (reverse events)
                    , (again.code, again.stdout, again.err)
                    )
                    `shouldBe` ( ["feedback"]
                               , ["next: state next"]
                               , [OfFeedback (FedBack Negative (titled "make it blue"))]
                               , (next.code, next.stdout, next.err)
                               )

    it
        "refuses a sentiment other than negative, neutral or positive, logging nothing"
        $ \world -> do
            _ <- startedRun world
            ran <-
                loggingNothing world $
                    state world ["feedback", "--sentiment", "angry", "make", "it", "blue"]
            ran
                `shouldRefuseWith` [ "state feedback: --sentiment angry - a sentiment is negative|neutral|positive"
                                   , "fix: state help"
                                   ]

    it "refuses feedback with no sentiment, logging nothing" $ \world -> do
        _ <- startedRun world
        ran <- loggingNothing world $ state world ["feedback", "make", "it", "blue"]
        ran `shouldRefuseSaying` "Missing: --sentiment negative|neutral|positive"
