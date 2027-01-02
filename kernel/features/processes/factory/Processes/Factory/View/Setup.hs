-- | The backend's data file (RFC 8259).
module Processes.Factory.View.Setup (readSetup) where

import Control.Monad ((>=>))
import Data.Aeson (Value, decodeStrict, (.:))
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString (ByteString)
import Processes.Factory.Data.Derived.Found (Names (..))
import Processes.Factory.Data.Derived.Setup
import Processes.Relay.Api (commandOf)
import Shared.Stored.Codec (closed, pathOf)

readSetup :: ByteString -> Maybe Setup
readSetup = decodeStrict >=> parseMaybe setupOf

setupOf :: Value -> Parser Setup
setupOf = closed "factory" keys $ \obj ->
    Setup
        <$> (obj .: "names" >>= namesOf)
        <*> (obj .: "inside" >>= commandOf)
        <*> (obj .: "prepare" >>= pathOf)
        <*> (obj .: "launcher" >>= commandOf)
        <*> (obj .: "ownFolders" >>= ownFoldersOf)
        <*> obj .: "homeFlags"
        <*> (obj .: "tmux" >>= tmuxOf)
        <*> (obj .: "seconds" >>= timesOf)
  where
    keys =
        [ "names"
        , "inside"
        , "prepare"
        , "launcher"
        , "ownFolders"
        , "homeFlags"
        , "tmux"
        , "seconds"
        ]

namesOf :: Value -> Parser Names
namesOf = closed "names" ["agents", "serve", "remoteFlag", "loop", "relay"] $ \obj ->
    Names
        <$> obj .: "agents"
        <*> obj .: "serve"
        <*> obj .: "remoteFlag"
        <*> obj .: "loop"
        <*> obj .: "relay"

ownFoldersOf :: Value -> Parser OwnFolders
ownFoldersOf = closed "ownFolders" ["folder", "chief", "admin"] $ \obj ->
    OwnFolders <$> obj .: "folder" <*> obj .: "chief" <*> obj .: "admin"

tmuxOf :: Value -> Parser Tmux
tmuxOf = closed "tmux" ["program", "prefixes", "except"] $ \obj ->
    Tmux <$> (obj .: "program" >>= pathOf) <*> obj .: "prefixes" <*> obj .: "except"

timesOf :: Value -> Parser Times
timesOf = closed "seconds" ["up", "steady", "end"] $ \obj ->
    Times <$> obj .: "up" <*> obj .: "steady" <*> obj .: "end"
