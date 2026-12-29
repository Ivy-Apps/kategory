{- | @state chief start item@ over the doubles: the JSON it prints, what it
merges on GitHub first and the worktree it places.
-}
module App.Shell.RoadmapStartSpec (spec) where

import App.Testlib.ItemDrafts
import App.Testlib.Starts
import App.Testlib.World
import Data.Aeson (object, (.=))
import Data.IORef (IORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.RoadmapStart.Testlib.DraftReads (acme)
import Shared.Stored.StepArtifact (Branch (..), repoText)
import Test.Hspec (Spec, before, describe, it, shouldBe, shouldContain)

spec :: Spec
spec = describe "state chief start item over the doubles" $ before startWorld $ do
    it "prints the start of the item's agent, and says nothing else" $ \world -> do
        drafted world "lower" "engineer" lowerBranch

        ran <- state world (starting "lower")

        shouldSucceedCleanly ran
        printed "case" ran
            `shouldBe` Just
                ( object
                    [ "kind" .= ("launch" :: Text)
                    , "repo" .= repoText acme
                    , "branch" .= ("roadmap-lower" :: Text)
                    , "roadmap"
                        .= object ["item" .= ("lower" :: Text), "bases" .= ([] :: [Text])]
                    ]
                )
        take 2 (promptOf ran)
            `shouldBe` ["/engineer Base: main", pullsFirst "roadmap-lower"]
        promptOf ran
            `shouldContain` ["Fuel: max", "Repository: " <> repoText acme]

-- | 'draftWorld', its repository the one of the main checkout here.
startWorld :: IO (IORef World)
startWorld = do
    world <- draftWorld
    world <$ withOrigin world ("https://github.com/" <> repoText acme <> ".git")

-- | Chief's roadmap has this item for this role, its draft PR open from this branch.
drafted :: IORef World -> Text -> Text -> Branch -> IO ()
drafted world item role branch = do
    chiefsItem world item role
    succeeds world (drafting item)
    showsPr world firstPull branch "OPEN" (repoText acme)

starting :: Text -> [Text]
starting item = ["chief", "start", "item", item, "--repo", "/work", "--fuel", "max"]

promptOf :: Ran -> [Text]
promptOf = foldMap Text.lines . printed "prompt"

-- | The line that has an agent pull this branch.
pullsFirst :: Text -> Text
pullsFirst branch =
    "Commit what is here, then git pull --no-rebase origin "
        <> branch
        <> ". Never reset, rebase or force push."

lowerBranch :: Branch
lowerBranch = Branch "roadmap-lower"
