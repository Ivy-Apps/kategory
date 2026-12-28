-- | Who logs each roadmap event: the item edits are any run's, the rest chief's.
module Facts.Roadmap.Logic.WriterSpec (spec) where

import Data.Text (Text)
import Facts.Roadmap.Api
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Facts.Roadmap.Logic.Writer" $ do
    it "lets any run edit the items" $
        namesLoggedBy AnyRun
            `shouldBe` [ "roadmap_item_added"
                       , "roadmap_item_changed"
                       , "roadmap_item_dropped"
                       , "roadmap_item_moved_first"
                       , "roadmap_item_pr_set"
                       ]

    it "leaves the starts, the parks and the deploys to chief's agent" $
        namesLoggedBy ChiefsAgent
            `shouldBe` [ "roadmap_code_taken_out"
                       , "roadmap_item_building"
                       , "roadmap_pr_left_open"
                       , "roadmap_item_parked"
                       , "roadmap_item_released"
                       , "roadmap_deploy_requested"
                       , "roadmap_deploy_live"
                       ]

    it "leaves the sightings of a pull request to chief's watch" $
        namesLoggedBy ChiefsWatch `shouldBe` ["roadmap_pr_seen"]

-- | The types this writer logs, as the log spells them.
namesLoggedBy :: Writer -> [Text]
namesLoggedBy writer =
    [ roadmapEventTypeText eventKind
    | eventKind <- [minBound ..]
    , loggedBy eventKind == writer
    ]
