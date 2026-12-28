-- | A captured request for a person to read.
module AgentContext.Print (render) where

import AgentContext.Client (ToolName (..))
import AgentContext.Delivery (
    Capture (..),
    Owner (..),
    Part (..),
    Request (..),
    Sender (..),
    Split (..),
    ToolBlocks (..),
 )
import AgentContext.Lock (Key (..), flavorText, nameText)
import Data.Text (Text)
import Data.Text qualified as Text

{- | Every byte of the request, in its canonical spelling and its order. Each part
follows a line with its block and owner. Its last newline is not the request's.
-}
render :: Capture -> Split -> Text
render capture result =
    Text.unlines $
        (nameText capture.name <> ", " <> flavorText capture.flavor)
            : foldMap (uncurry block) (numbered <> foldMap ofTool result.request.tools)
  where
    numbered =
        [ (kind <> " " <> Text.show place, parts)
        | (place, (kind, parts)) <- zip [1 :: Int ..] result.request.texts
        ]
    ofTool tool =
        [ ("tool " <> tool.name.text <> " description", tool.description)
        , ("tool " <> tool.name.text <> " schema", tool.schema)
        ]

block :: Text -> [Part] -> [Text]
block name parts =
    concat
        [["==== " <> name <> ": " <> ownerText part.owner, part.text] | part <- parts]

ownerText :: Owner -> Text
ownerText = \case
    Ours (Key key) -> "ours " <> key
    SentBy Kernel -> "kernel"
    SentBy Brief -> "brief"
    Client -> "client"
