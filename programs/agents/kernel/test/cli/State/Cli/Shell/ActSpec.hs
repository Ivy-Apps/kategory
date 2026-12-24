-- | Chief's acts on what a watch printed: each consumes its own item, and nothing when it is refused.
module State.Cli.Shell.ActSpec (spec) where

import Data.IORef (IORef, modifyIORef')
import Data.Text (Text)
import Data.Text qualified as Text
import Effects.Sessions (SessionState (Dead))
import State.Cli.Shell qualified as Shell
import State.Cli.Shell.ChiefWorld
import State.Cli.Shell.WatchSpec (asksIn)
import State.Cli.Shell.World
import State.Run.ChiefEvent (Act (Answered, Taken, Told), ChiefEvent (Acted))
import State.Run.ChiefEvent qualified as ChiefEvent (Act)
import State.Run.Event (Envelope (..), Event (Chief), SessionId (..), runIdText)
import Test.Hspec (Spec, before, describe, it, shouldBe, shouldContain)

spec :: Spec
spec = before newWorld . describe "chief's acts" $ do
    it "wakes chief no more for an item that was seen" $ \world -> do
        handle <- printed world

        seen <- state world ["chief", "seen", handle]
        again <- ranFor 60 world (Shell.main ["chief", "watch"])

        (seen.code, seen.out) `shouldBe` (0, ["seen " <> handle])
        again.out `shouldBe` []

    it "takes an item by the start of its handle" $ \world -> do
        handle <- printed world

        taken <- state world ["chief", "take", Text.take 6 handle]

        taken.out `shouldBe` ["taken " <> handle]
        acts world >>= (`shouldBe` [Taken])

    it "refuses an item no watch printed, naming those it did, and consumes none" $ \world -> do
        handle <- printed world

        refused' <- state world ["chief", "seen", handle, "zz"]

        refused'.code `shouldBe` 2
        refused'.err `shouldContain` ["fix: one of " <> handle]
        acts world >>= (`shouldBe` [])

    it "tells a run: its address, the text, and the item as told" $ \world -> do
        handle <- printed world
        run' <- runIdText <$> otherRun world

        told <- state world ["chief", "tell", run', "--item", handle, "go\non"]

        (told.code, told.out) `shouldBe` (0, ["address: uds:/s2", "text:", "go", "on"])
        acts world >>= (`shouldBe` [Told])

    it "tells nobody when the session is gone, and names the revive" $ \world -> do
        handle <- printed world
        run' <- runIdText <$> otherRun world
        gone world

        told <- state world ["chief", "tell", run', "--item", handle, "go on"]

        (told.code, told.out) `shouldBe` (2, [])
        Text.unlines told.err `contains` ("chief start revive " <> run')
        acts world >>= (`shouldBe` [])

    it "refuses the acts of a session that is not chief" $ \world -> do
        handle <- printed world
        exported world "STATE_SESSION" "s3"

        seen <- state world ["chief", "seen", handle]

        seen.code `shouldBe` 2
        acts world >>= (`shouldBe` [])

    it "stores an answer, consumes its question and prints what to send" $ \world -> do
        code <- asking' world

        answered <- state world ["chief", "answer", code <> " A", "--said", "A"]

        (answered.code, filter ("address: " `Text.isPrefixOf`) answered.out)
            `shouldBe` (0, ["address: uds:/s2"])
        acts world >>= (`shouldBe` [Answered, Told])

    it "stores the answer of a dead session, and names the revive" $ \world -> do
        code <- asking' world
        gone world

        answered <- state world ["chief", "answer", code <> " A", "--said", "A"]

        answered.code `shouldBe` 0
        Text.unlines answered.out `contains` "chief start revive "
        acts world >>= (`shouldBe` [Answered])
  where
    contains text part = Text.isInfixOf part text `shouldBe` True
    -- The handle of the approved PR a watch printed.
    printed world = do
        _ <- handedOver world
        firstAfter "item " =<< state world ["chief", "watch"]
    -- The code of the question a watch printed.
    asking' world = do
        _ <- handedOverThen world []
        asker <- otherRun world
        inWorld world (asksIn asker)
        firstAfter "  question " =<< state world ["chief", "watch"]

firstAfter :: Text -> Ran -> IO Text
firstAfter start' ran =
    case [ word
         | Just rest <- map (Text.stripPrefix start') ran.out
         , word : _ <- [Text.words rest]
         ] of
        word : _ -> pure word
        [] -> fail ("no line starts so: " <> show ran.out)

gone :: IORef World -> IO ()
gone world = modifyIORef' world $ \w -> w {sessions = [(SessionId "s2", Dead)]}

-- | How chief acted, one for each act logged.
acts :: IORef World -> IO [ChiefEvent.Act]
acts world =
    (\events -> [act | Chief (Acted act _) <- events]) . map (.event)
        <$> logged world
