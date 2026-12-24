-- | How long each act of chief's hides its item.
module State.Run.ChiefEventSpec (spec) where

import State.Run.ChiefEvent
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "State.Run.ChiefEvent" $ do
    it "hides an item for good once chief dealt with it or showed it to the user" $
        map settles [Answered, Merged, Archived, Seen]
            `shouldBe` [ForGood, ForGood, ForGood, ForGood]

    it
        "hides an item from every session for 15 minutes after a message or a revive, as either may not arrive"
        $ map settles [Told, Revived] `shouldBe` [HidesFor 900, HidesFor 900]

    it "lets the session that took an item claim it for 30 minutes" $
        settles Taken `shouldBe` ClaimsFor 1800
