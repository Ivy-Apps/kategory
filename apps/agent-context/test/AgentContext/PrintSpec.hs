module AgentContext.PrintSpec (spec) where

import AgentContext.Client (Client (..), ToolName (..))
import AgentContext.Delivery (
    Owner (Ours, SentBy),
    Part (..),
    Request (..),
    Sender (..),
    ToolBlocks (..),
 )
import AgentContext.Delivery qualified as Delivery
import AgentContext.Gen (genRequest)
import AgentContext.Lock (Flavor (..), Key (..))
import AgentContext.Print (render)
import AgentContext.Testlib (clean, goldenOf, name)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (cover, forAll, (===))
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "render" $ do
    it "names the capture, then the block and owner of each part, the tools last" $
        goldenOf "print" (shown whole)

    it "holds every byte of the request, in order" $ hedgehog $ do
        request <- forAll genRequest
        let parts = concat request
        cover
            30
            "a part ends in a newline"
            (any (("\n" `Text.isSuffixOf`) . (.text)) parts)
        cover
            30
            "a part ends in none"
            (any (not . ("\n" `Text.isSuffixOf`) . (.text)) parts)
        textsIn (shown request) === map (.text) parts
  where
    shown = render (Flavor "claude") (name "role/r") . clean ClaudeCode

-- | The text under each line that names a part. No generated text has such a line.
textsIn :: Text -> [Text]
textsIn =
    map (Text.drop 1 . Text.dropWhile (/= '\n'))
        . drop 1
        . Text.splitOn "\n==== "
        . Text.dropEnd 1

whole :: Request [Part]
whole =
    Request
        { texts =
            [ ("system", [Part Delivery.Client "You are an agent.\n"])
            ,
                ( "system"
                ,
                    [ Part (Ours (Key "agent.md")) "# Agent\na"
                    , Part Delivery.Client "\n\n"
                    , Part (Ours (Key "role.md")) "# Role\nr"
                    ]
                )
            , ("user message", [Part (SentBy Kernel) "state: go", Part Delivery.Client "\n"])
            , ("user message", [Part (SentBy Brief) "Do it"])
            ]
        , tools =
            [ ToolBlocks
                { name = ToolName "Read"
                , description = [Part Delivery.Client "Reads a file."]
                , schema = [Part Delivery.Client "{\"type\":\"object\"}"]
                }
            ]
        }
