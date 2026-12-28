-- | The built @agent-context@'s @split@, over files in a temp dir.
module SplitSpec (spec) where

import Data.Aeson (Value, encodeFile, object, (.=))
import Data.Foldable (for_)
import Data.Text (Text)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, shouldReturn)
import Testlib (agentContext, refuses, withFiles)

spec :: Spec
spec = describe "agent-context's split" $ do
    it "exits 0 and says nothing when each text arrived once" $
        splits
            [capture "claude" "role/r" held, capture "claude" "role/r" (listed : held)]
            `shouldReturn` (ExitSuccess, "", "")

    for_
        [ ("a lost text", drop 1 held, "lost role.md")
        , ("a doubled text", held <> held, "role.md arrived 2 times, not 1")
        ,
            ( "a text of another name"
            , "# QA\nTest.\nReport.\n" : held
            , "foreign text qa/SKILL.md"
            )
        , ("a line of such a text", "# QA" : held, "foreign line of qa/SKILL.md: # QA")
        ,
            ( "a text of another name behind words of the client"
            , "Hook: # QA\nTest.\nReport. Now." : held
            , "foreign text qa/SKILL.md"
            )
        ,
            ( "an altered text"
            , "# QA\nTest it.\nReport.\n" : held
            , "foreign line of qa/SKILL.md: # QA (and 1 more)"
            )
        ,
            ( "half a held text again"
            , "Since 2026-12-28." : held
            , "foreign line of role.md: Since 2026-12-28."
            )
        ,
            ( "a description twice"
            , listed : listed : held
            , "the description in qa/SKILL.md arrived 2 times, not 1"
            )
        ]
        $ \(what, system, line) ->
            it ("exits 1 on " <> what) $
                splits [capture "claude" "role/r" held, capture "claude" "role/r" system]
                    `shouldReturn` (ExitFailure 1, "claude role/r: " <> line <> "\n", "")

    it "exits 1 on a text of another name in a tool's schema" $
        splits [captureWith [schemaOf "# QA\nTest.\nReport.\n"] "claude" "role/r" held]
            `shouldReturn` (ExitFailure 1, "claude role/r: foreign text qa/SKILL.md\n", "")

    for_
        [ ("a flavor the manifest lacks", capture "gone" "role/r" held)
        , ("a name the manifest lacks", capture "claude" "role/gone" held)
        , ("a name the flavor does not install", capture "claude" "skill/qa" held)
        , ("a file that is no capture", object [])
        ]
        $ \(what, value) ->
            it ("exits 2 on " <> what) $
                refuses (splits [capture "claude" "role/r" [], value])

splits :: [Value] -> IO (ExitCode, String, String)
splits captures = withFiles $ \dir -> do
    let files = [dir </> show i <> ".json" | i <- [1 .. length captures]]
    for_ (zip files captures) (uncurry encodeFile)
    agentContext ("split" : (dir </> "manifest.json") : files)

held :: [Text]
held = ["# Role\nSince 2026-12-28.\n"]

listed :: Text
listed = "- qa: Runs QA"

schemaOf :: Text -> Value
schemaOf about =
    object
        [ "name" .= ("Run" :: Text)
        , "description" .= ("Runs" :: Text)
        , "schema" .= object ["description" .= about]
        ]

capture :: Text -> Text -> [Text] -> Value
capture = captureWith []

captureWith :: [Value] -> Text -> Text -> [Text] -> Value
captureWith tools flavor name system =
    object
        [ "flavor" .= flavor
        , "name" .= name
        , "system" .= system
        , "messages" .= ([] :: [Value])
        , "tools" .= tools
        , "sent" .= ([] :: [Value])
        ]
