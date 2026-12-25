-- | @state chief acts@ over the doubles: chief's own log, read and left as it is.
module State.Cli.Shell.ActsSpec (spec) where

import Data.Text qualified as Text
import State.Cli.Shell.ChiefWorld
import State.Cli.Shell.World
import State.Run.Event (runIdText)
import Test.Hspec (Spec, before, describe, it, shouldBe)

spec :: Spec
spec = describe "state chief acts over the doubles" $ before newWorld $ do
    it "lists what chief did, newest first, and writes nothing" $ \world -> do
        _ <- handedOver world
        launchedS2 world
        run <- runIdText <$> otherRun world
        _ <- succeeded =<< state world ["chief", "tell", run, "go on"]
        before' <- logged world

        listed <- state world ["chief", "acts"]

        ( listed.code
            , listed.err
            , [act : drop 1 cells | act : cells <- map (Text.splitOn "\t") listed.out]
            )
            `shouldBe` ( 0
                       , []
                       , [["told", run, "go on"], ["launched", "the parser", "feat-a"]]
                       )
        logged world >>= (`shouldBe` before')

    it "leaves out a line that was voided" $ \world -> do
        _ <- handedOver world
        launchedS2 world
        lastVoided world

        listed <- state world ["chief", "acts"]

        (listed.code, listed.out) `shouldBe` (0, [])

    it "tells a session that is not chief nothing, exit 2" $ \world -> do
        sessionExported world

        listed <- state world ["chief", "acts"]

        (listed.code, listed.out) `shouldBe` (2, [])

    it "takes no argument" $ \world -> do
        _ <- handedOver world

        listed <- state world ["chief", "acts", "o/r"]

        (listed.code, listed.out) `shouldBe` (2, [])
