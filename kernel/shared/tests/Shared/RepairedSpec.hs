module Shared.RepairedSpec (spec) where

import Data.Text (Text)
import Shared.Repaired
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Shared.Repaired" $ do
    it "says how a text that differs from the form was read" $
        repairLine <$> (reading "10x").repair
            `shouldBe` Just "read --role 10x as 10x-engineer"

    it "gives the flag, the given text and the form of a repair" $
        [(found.flag, found.given, found.form) | Just found <- [(reading "10x").repair]]
            `shouldBe` [("--role", "10x", "10x-engineer")]

    it "says nothing of a text that is the form" $
        repairLine <$> (reading "10x-engineer").repair `shouldBe` Nothing

    it "keeps the value it read, repaired or not" $
        map ((.value) . reading) ["10x", "10x-engineer"] `shouldBe` [TenX, TenX]

data Role = TenX
    deriving stock (Eq, Show)

-- | The role this text was read as.
reading :: Text -> Repaired Role
reading given = readAs "--role" (\TenX -> "10x-engineer") given TenX
