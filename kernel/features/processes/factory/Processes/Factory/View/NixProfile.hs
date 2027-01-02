-- | What @nix profile list --json@ says the user installed.
module Processes.Factory.View.NixProfile (EntryName (..), readProfile) where

import Control.Monad ((>=>))
import Data.Aeson (FromJSONKey, decodeStrict, withObject, (.:))
import Data.Aeson.Types (parseMaybe)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Codec (pathOf)

-- | What @nix profile upgrade@ takes.
newtype EntryName = EntryName {text :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (FromJSONKey)

{- | The store paths of each entry. Nothing for a Nix before 2.20, whose entries
have no names.
-}
readProfile :: ByteString -> Maybe (Map EntryName [AbsPath])
readProfile = decodeStrict >=> parseMaybe profileOf
  where
    profileOf = withObject "profile" $ (.: "elements") >=> traverse pathsOf
    pathsOf = withObject "entry" $ (.: "storePaths") >=> traverse pathOf
