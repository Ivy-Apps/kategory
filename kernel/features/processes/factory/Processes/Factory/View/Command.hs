-- | The arguments of @kategory-factory@.
module Processes.Factory.View.Command (Asks (..), Spare (..), readAsks, usageText) where

import Data.Text (Text)
import Data.Text qualified as Text

-- | With the folders as the user typed them. None means all.
data Asks
    = AskStart [Text]
    | AskStop [Text]
    | AskRestart Spare [Text]
    | AskStatus
    | -- | With the URL, or whatever else git clones.
      AskAdd Text
    | AskUpdate
    deriving stock (Eq, Show)

-- | @update@ spares admin, who may be the only way in from the phone.
data Spare = SpareNobody | SpareAdmin
    deriving stock (Eq, Show)

readAsks :: [Text] -> Maybe Asks
readAsks = \case
    "start" : folders | plain folders -> Just (AskStart folders)
    "stop" : folders | plain folders -> Just (AskStop folders)
    "restart" : "--spare-admin" : folders
        | plain folders -> Just (AskRestart SpareAdmin folders)
    "restart" : folders | plain folders -> Just (AskRestart SpareNobody folders)
    ["status"] -> Just AskStatus
    ["add", url] | plain [url] -> Just (AskAdd url)
    ["update"] -> Just AskUpdate
    _ -> Nothing
  where
    plain = not . any (\word -> Text.null word || "-" `Text.isPrefixOf` word)

usageText :: Text
usageText =
    "usage: kategory-factory start [folder...] | stop [folder...] | restart [--spare-admin] [folder...] | status | add <url> | update"
