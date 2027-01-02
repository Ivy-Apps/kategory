-- | What @kategory-factory@ tells the user.
module Processes.Factory.View.Report (
    statusText,
    leftText,
    usersText,
    stateText,
    nameOfFolder,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Factory.Data.Derived.Found
import Processes.Factory.Data.Derived.Served (Served (..))
import Shared.Stored.Artifact (AbsPath, pathText)

-- | The kinds found in that folder, none when nothing runs there.
statusText :: [Kind] -> Served -> Text
statusText kinds served =
    Text.justifyLeft 22 ' ' (stateText kinds) <> pathText served.folder

stateText :: [Kind] -> Text
stateText kinds
    | Server `elem` kinds = "runs"
    | Waiting `elem` kinds = "waits to start again"
    | otherwise = "off"

-- | One that a command did not end.
leftText :: Found (Maybe Served) -> Text
leftText program = what <> " still runs" <> placeText ((.folder) <$> program.place)
  where
    what = case program.kind of
        Server -> "a server"
        Waiting -> "a server that waits to start again"
        Relayed -> "an agent in a tab of its own"
        Detached -> "an agent in tmux"

usersText :: Maybe Served -> Text
usersText place =
    "left alone, as you started it by hand: an agent"
        <> placeText ((.folder) <$> place)

placeText :: Maybe AbsPath -> Text
placeText = maybe ", in a folder git does not know" ((" in " <>) . pathText)

nameOfFolder :: AbsPath -> Text
nameOfFolder = Text.takeWhileEnd (/= '/') . pathText
