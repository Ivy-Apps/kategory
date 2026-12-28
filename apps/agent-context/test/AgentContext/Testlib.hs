-- | Values the specs share. Each is loud on a bad input: no example may vanish.
module AgentContext.Testlib (
    name,
    role,
    skill,
    dirAt,
    config,
    replaced,
    captured,
    goldenOf,
) where

import AgentContext.Canonical (ConfigDir, configDir)
import AgentContext.Client (Client)
import AgentContext.Delivery (Capture (..), Part, Request, Split (..))
import AgentContext.Lock (
    Flavor (..),
    Name (Role),
    RoleId,
    SkillId,
    parseName,
    skillId,
 )
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Test.Hspec.Golden (Golden (..), defaultGolden)

name :: Text -> Name
name text = fromMaybe (error ("no name: " <> show text)) (parseName text)

role :: Text -> RoleId
role who = case name ("role/" <> who) of
    Role known -> known
    other -> error ("no role: " <> show other)

skill :: Text -> SkillId
skill text = fromMaybe (error ("no skill: " <> show text)) (skillId text)

dirAt :: Text -> ConfigDir
dirAt path = fromMaybe (error ("no config dir: " <> show path)) (configDir path)

-- | A config dir in the store.
config :: Text
config = "/nix/store/" <> Text.replicate 32 "a" <> "-config"

{- | A split request of a name in a flavor. The raw capture has no texts: what
reads a split takes them from there.
-}
captured :: Text -> Client -> Text -> Request [Part] -> (Capture, Split)
captured flavor client who request =
    ( Capture
        { flavor = Flavor flavor
        , name = name who
        , system = []
        , messages = []
        , tools = []
        , sent = []
        }
    , Split {client, request, problems = []}
    )

-- | Compares with a file in @test/golden@, and never writes it.
goldenOf :: FilePath -> Text -> Golden String
goldenOf file output =
    (defaultGolden file (Text.unpack output))
        { goldenFile = path
        , actualFile = Just (path <> ".actual")
        , failFirstTime = True
        }
  where
    path = "test/golden/" <> file <> ".txt"

-- | With each match of a part swapped, which must be there.
replaced :: Text -> Text -> Text -> Text
replaced from to text
    | from `Text.isInfixOf` text = Text.replace from to text
    | otherwise = error ("not in the text: " <> show from)
