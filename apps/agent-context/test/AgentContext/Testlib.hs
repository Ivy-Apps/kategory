-- | Values the specs share. Each is loud on a bad input: no example may vanish.
module AgentContext.Testlib (name, skill, dirAt, config, replaced) where

import AgentContext.Canonical (ConfigDir, configDir)
import AgentContext.Lock (Name, SkillId, parseName, skillId)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text

name :: Text -> Name
name text = fromMaybe (error ("no name: " <> show text)) (parseName text)

skill :: Text -> SkillId
skill text = fromMaybe (error ("no skill: " <> show text)) (skillId text)

dirAt :: Text -> ConfigDir
dirAt path = fromMaybe (error ("no config dir: " <> show path)) (configDir path)

-- | A config dir in the store.
config :: Text
config = "/nix/store/" <> Text.replicate 32 "a" <> "-config"

-- | With each match of a part swapped, which must be there.
replaced :: Text -> Text -> Text -> Text
replaced from to text
    | from `Text.isInfixOf` text = Text.replace from to text
    | otherwise = error ("not in the text: " <> show from)
