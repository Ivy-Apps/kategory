-- | The stored rows of a root run whose log does not read, read back for who led it.
module Processes.Chief.View.Pull.Reads (unreadRoot) where

import Control.Monad ((<=<))
import Data.Aeson (decodeStrictText, withObject, (.:))
import Data.Aeson.Types (parseMaybe)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Processes.Chief.Logic.Pull.Reads (UnreadRoot (..))
import Shared.Stored.Id (RunId, SessionId (..))

{- | The run of these rows ('App.Effects.Log.rows'). A session that only wrote to it
does not lead it: chief relays answers into the runs of others.
-}
unreadRoot :: RunId -> [Text] -> UnreadRoot
unreadRoot run rows =
    UnreadRoot {run, leads = mapMaybe (ledBy <=< decodeStrictText) rows, rows}
  where
    ledBy = parseMaybe . withObject "row" $ \row ->
        row .: "type" >>= \case
            ("session_started" :: Text) -> SessionId <$> row .: "session_id"
            _ -> fail "it binds no session"
