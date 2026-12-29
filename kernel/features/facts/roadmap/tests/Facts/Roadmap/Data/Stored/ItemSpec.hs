module Facts.Roadmap.Data.Stored.ItemSpec (spec) where

import Data.Either (isLeft)
import Facts.Roadmap.Data.Stored.Item (itemIdText, newItemId, parseItemId)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "an item's id" $ do
    it "is one word with no comma" $ do
        newItemId "ci speed" `shouldSatisfy` isLeft
        newItemId "ci,speed" `shouldSatisfy` isLeft
        itemIdText <$> newItemId "ci-speed" `shouldBe` Right "ci-speed"

    it "is never a new one that reads as none, which --after takes for no item" $ do
        newItemId "none" `shouldSatisfy` isLeft
        itemIdText <$> parseItemId "none" `shouldBe` Right "none"
