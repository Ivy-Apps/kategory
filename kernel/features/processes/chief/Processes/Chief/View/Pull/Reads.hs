-- | The stored rows of a root run whose log does not read, read back for who led it.
module Processes.Chief.View.Pull.Reads (unreadRoot) where

import Control.Monad ((<=<))
import Data.Aeson (decodeStrictText, withObject, (.:))
import Data.Aeson.Types (parseMaybe)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Processes.Chief.Logic.Pull.Reads (UnreadRoot (..))
import Shared.Stored.Id (RunId, SessionId (..))

{- | The run of these rows ('App.Effects.Log.rows'). The session of its first row
started it, so it led it, as in 'Processes.Chief.Logic.Lineage.leadersOf'. One that
only wrote to it later does not: chief relays answers into the runs of others.
-}
unreadRoot :: RunId -> [Text] -> UnreadRoot
unreadRoot run rows =
    UnreadRoot {run, leads = told sessionOf first <> told boundTo later, rows}
  where
    (first, later) = splitAt 1 rows
    told parse = mapMaybe (parseMaybe (withObject "row" parse) <=< decodeStrictText)
    sessionOf row = SessionId <$> row .: "session_id"
    boundTo row =
        row .: "type" >>= \case
            ("session_started" :: Text) -> sessionOf row
            _ -> fail "it binds no session"
