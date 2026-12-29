-- | A takeover over the doubles: @state next@ hands out each page of the packet, then the next step.
module App.Shell.TakeoverSpec (spec) where

import App.Testlib.World
import Data.IORef (IORef, modifyIORef')
import Data.Text (Text)
import Data.Text qualified as Text
import Shared.Testlib.Doubles.Console (Stdout (..))
import Test.Hspec (Spec, before, describe, it, shouldBe, shouldContain, shouldReturn, shouldSatisfy)

spec :: Spec
spec = describe "a takeover over the doubles" $ before newWorld $ do
    it "hands out every page, then the next step" $ \world -> do
        run <- longRun world
        first <- called world ["init", "--resume", run]
        take 3 first `shouldBe` ["resumed " <> run, "run " <> run, "page 1 of 3"]
        second <- called world ["next"]
        third <- called world ["next"]
        map (take 1) [second, third] `shouldBe` [["page 2 of 3"], ["page 3 of 3"]]
        map nextPage [first, second, third] `shouldBe` replicate 3 ["next"]
        step <- called world ["next"]
        step `shouldSatisfy` (not . any ("page " `Text.isPrefixOf`))
        handouts world
            `shouldReturn` ["taken_over", "page_out", "page_out", "last_page_out"]

    it "refuses a piped page once, naming the command" $ \world -> do
        run <- longRun world
        succeeds world ["init", "--resume", run]
        writingTo world ToPipe
        refused <- state world ["next"]
        (refused.code, refused.out) `shouldBe` (2, [])
        fixLines refused.err `shouldSatisfy` any ("&& state next" `Text.isSuffixOf`)
        page <- called world ["next"]
        take 1 page `shouldBe` ["page 2 of 3"]

    it "prints page 1 again after a piped init" $ \world -> do
        run <- longRun world
        writingTo world ToPipe
        succeeds world ["init", "--resume", run]
        writingTo world ToFile
        page <- called world ["next"]
        take 1 page `shouldBe` ["page 1 of 3"]

    it "leaves a page due that could not be written" $ \world -> do
        run <- longRun world
        succeeds world ["init", "--resume", run]
        writingTo world ToFullDisk
        _ <- state world ["next"]
        writingTo world ToFile
        page <- called world ["next"]
        take 1 page `shouldBe` ["page 2 of 3"]

    it "hands the page out before it awaits a reviewer" $ \world -> do
        run <- longRun world
        succeeds world ["init", "--resume", run]
        page <- called world ["await"]
        take 1 page `shouldBe` ["page 2 of 3"]

    it "counts no page of next --json" $ \world -> do
        run <- longRun world
        succeeds world ["init", "--resume", run]
        before' <- handouts world
        _ <- state world ["next", "--json"]
        handouts world `shouldReturn` before'
        before' `shouldContain` ["page_out"]

-- | A run whose packet takes three pages: its id.
longRun :: IORef World -> IO Text
longRun world = do
    run <- startedIn world ["--goal", "ship the packet"]
    run
        <$ succeeds
            world
            ["note", "--tier", "core", "--topic", "long", Text.replicate 40000 "n"]

handouts ::IORef World -> IO [Text]
handouts world =
    filter (`elem` ["taken_over", "page_out", "page_refused", "last_page_out"])
        <$> loggedEvents world

writingTo :: IORef World -> Stdout -> IO ()
writingTo world target = modifyIORef' world (\w -> w {stdoutTo = target})
