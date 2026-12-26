{- | @state feedback@ over the test doubles: it logs the user's sentiment and
words, and the run reads it nowhere.
-}
module State.Cli.Shell.FeedbackSpec (spec) where

import Data.Foldable (for_)
import Data.IORef (IORef)
import Data.Text (Text)
import Data.Text qualified as Text
import State.Cli.Shell.World
import State.Run.Event (Envelope (..), Event (FedBack))
import State.Run.EventGen (titled)
import State.Run.Feedback (Sentiment (..))
import Test.Hspec (Spec, before, describe, it, shouldBe, shouldReturn)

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
                               , [FedBack Negative (titled "make it blue")]
                               , (next.code, next.stdout, next.err)
                               )

    it
        "refuses a sentiment other than negative, neutral or positive, logging nothing"
        $ \world -> do
            _ <- startedRun world
            ran <- unlogged world ["feedback", "--sentiment", "angry", "make", "it", "blue"]
            ran
                `shouldRefuseWith` [ "state feedback: --sentiment angry - a sentiment is negative|neutral|positive"
                                   , "fix: state help"
                                   ]

    it "refuses feedback with no sentiment, logging nothing" $ \world -> do
        _ <- startedRun world
        ran <- unlogged world ["feedback", "make", "it", "blue"]
        ran `shouldRefuseSaying` "Missing: --sentiment negative|neutral|positive"

-- | How the call ran, once checked that it logged nothing.
unlogged :: IORef World -> [Text] -> IO Ran
unlogged world argv = do
    before' <- loggedEvents world
    ran <- state world argv
    loggedEvents world `shouldReturn` before'
    pure ran
