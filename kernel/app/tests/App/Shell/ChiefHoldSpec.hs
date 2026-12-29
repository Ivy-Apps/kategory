-- | Chief's acts over the doubles while its session has pages of the handover due.
module App.Shell.ChiefHoldSpec (spec) where

import App.Testlib.ChiefWorld (heldActs, neverHeld)
import App.Testlib.World
import Control.Monad (replicateM, replicateM_)
import Data.Aeson (Value (Null))
import Data.Foldable (for_)
import Data.IORef (IORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Test.Hspec (Spec, before, describe, it, shouldBe)

spec :: Spec
spec = describe "state chief with a page due, over the doubles" $ before newWorld $ do
    for_ heldActs $ \argv ->
        it
            ("refuses " <> Text.unpack (Text.unwords (take 4 argv)) <> ", logging nothing")
            $ \world -> do
                _ <- onPageOne world

                ran <- loggingNothing world (state world argv)

                (ran.code, ran.out, fixLines ran.err) `shouldBe` (2, [], [nextAt "/work"])
                ran `complainsOf` "page 2 of the handover"

    it "lets an act through once its fix printed every page" $ \world -> do
        _ <- onPageOne world
        replicateM_ 2 $ fixesOf world merging >>= traverse (ranAsWritten world)

        ran <- state world merging

        notHeld ran

    for_ neverHeld $ \argv ->
        it ("does not hold " <> Text.unpack (Text.unwords (take 4 argv))) $ \world -> do
            _ <- onPageOne world

            ran <- state world argv

            notHeld ran

    for_ heldActs $ \argv ->
        it
            ( "refuses "
                <> Text.unpack (Text.unwords (take 4 argv))
                <> " with the read error when the log cannot be read"
            )
            $ \world -> do
                _ <- onPageOne world
                editLog world appendUnread

                ran <- state world argv

                fixLines ran.err `shouldBe` ["upgrade state"]
                ran `complainsOf` "has an event this state cannot read"
                notHeld ran

    it
        "still holds the successor when its predecessor read every page, then asked again"
        $ \world -> do
            run <- onPageOne world
            pages <- replicateM 2 (called world ["next"])
            map pageLines pages `shouldBe` [["page 2 of 3"], ["page 3 of 3"]]
            exported world "STATE_SESSION" "s2"
            takenOverBy world "s2" Null run
            exported world "STATE_SESSION" "s1"
            replicateM_ 3 (succeeds world ["next"])
            exported world "STATE_SESSION" "s2"

            ran <- state world merging

            ran `complainsOf` "page 2 of the handover"
  where
    merging = ["chief", "merge", prUrl]
    notHeld ran = filter ("of the handover of run" `Text.isInfixOf`) ran.err `shouldBe` []

-- | A fleet run session @s1@ took over, its packet three pages long and page 1 out: its id.
onPageOne :: IORef World -> IO Text
onPageOne world = do
    sessionExported world
    fleet <- startedFleet world
    succeeds world longNote
    fleet <$ takenOverBy world "s1" Null fleet
