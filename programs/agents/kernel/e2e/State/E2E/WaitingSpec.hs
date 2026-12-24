-- | @state report waiting@ on the built @state@ binary and its real store.
module State.E2E.WaitingSpec (spec) where

import Data.Text qualified as Text
import State.Cli.Shell.World (codeFor)
import State.E2E.Drive
import State.E2E.Harness
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = stateSpec $ \bin _hookBin ->
    describe "report waiting"
        $ it
            "shows each root's question with its own code, and never one a child asked and no root forwarded"
        $ \repo -> do
            let toUser at = askedQid bin at "Design" ["--to", "user", "which", "store?"]
            originNamed repo "alpha"
            tenX <- tenXAtFanOut bin repo
            first <- toUser repo
            w1 <- worktree repo "w1"
            _ <- childRun bin w1 tenX "n1" "t1"
            _ <- askedQid bin w1 "Design" ["which", "queue?"]
            originNamed repo "beta"
            w2 <- worktree repo "w2"
            _ <- startedIn bin w2 ["--notes", repo.root </> "n2"]
            second <- toUser w2
            rows <- succeeded =<< state bin repo ["report", "waiting"]
            map (take 3 . Text.splitOn "\t") rows
                `shouldBe` [ ["question", codeFor "A" first, first]
                           , ["question", codeFor "B" second, second]
                           ]
