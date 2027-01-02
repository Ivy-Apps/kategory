-- | What @kategory-factory@ tells the user.
module Processes.Factory.View.Report (
    statusRow,
    statusText,
    leftText,
    sparedText,
    leftByStop,
    nameOfFolder,
) where

import Control.Monad (guard)
import Data.Maybe (isNothing, mapMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Factory.Data.Derived.Found
import Processes.Factory.Data.Derived.Request (Scope, inScope)
import Processes.Factory.Data.Derived.Served (Repository, Served (..))
import Processes.Factory.Logic.End (isSpared)
import Processes.Factory.Logic.Find (fileName)
import Shared.Stored.Artifact (AbsPath, pathText)

-- | A line of @status@, the second word of each in one column.
statusRow :: Text -> Text -> Text
statusRow what = (Text.justifyLeft 22 ' ' what <>)

-- | The kinds found in that folder, none when nothing runs there.
statusText :: [Kind] -> Served -> Text
statusText kinds served = statusRow (stateText kinds) (pathText served.folder)

stateText :: [Kind] -> Text
stateText kinds
    | any isServer kinds = "runs"
    | any isServing kinds = "waits to start again"
    | otherwise = "off"

{- | What still runs after a stop, and why. An agent whose folder is gone may be
of any scope.
-}
leftByStop :: Set Repository -> Scope -> [Seen (Maybe Served)] -> [Text]
leftByStop caller scope = mapMaybe $ \case
    Users place -> usersText place <$ guard (inScope scope place)
    Ours program ->
        (if isSpared caller program then sparedText else leftText) program
            <$ guard (inScope scope program.place || isNothing program.place)

-- | One that a command did not end.
leftText :: Found (Maybe Served) -> Text
leftText program = kindText program.kind <> " still runs" <> placeText program.place

-- | One kept for the caller.
sparedText :: Found (Maybe Served) -> Text
sparedText program =
    "left running, as you may reach this machine through it: "
        <> kindText program.kind
        <> placeText program.place

kindText :: Kind -> Text
kindText = \case
    Server _ _ -> "a server"
    Waiting _ _ -> "a server that waits to start again"
    Relayed _ _ -> "an agent in a tab of its own"
    Detached _ -> "an agent in tmux"

usersText :: Maybe Served -> Text
usersText place =
    "left alone, as you started it by hand: an agent" <> placeText place

placeText :: Maybe Served -> Text
placeText = maybe ", in a folder git does not know" ((" in " <>) . pathText . (.folder))

nameOfFolder :: AbsPath -> Text
nameOfFolder = fileName . pathText
