-- | Runs the built @agent-context@, over files in a temp dir.
module Testlib (
    binary,
    agentContext,
    refuses,
    withFiles,
    writeManifest,
    captureOf,
    toolOf,
) where

import Data.Aeson (Value, encodeFile, object, (.=))
import Data.Aeson.Types (Pair)
import Data.Foldable (for_)
import Data.List (isInfixOf)
import Data.String (fromString)
import Data.Text (Text)
import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Hspec (Expectation, shouldBe, shouldSatisfy)

binary :: IO FilePath
binary = getEnv "AGENT_CONTEXT_BIN"

agentContext :: [String] -> IO (ExitCode, String, String)
agentContext args = do
    bin <- binary
    readProcessWithExitCode bin args ""

-- | Exits 2, with its reason on stderr only.
refuses :: IO (ExitCode, String, String) -> Expectation
refuses result = do
    (code, out, err) <- result
    (code, out) `shouldBe` (ExitFailure 2, "")
    err `shouldSatisfy` isInfixOf "agent-context: "

{- | A dir with a manifest of a role's text and its installed file, a skill's text,
and a note both flavors install.
-}
withFiles :: (FilePath -> IO a) -> IO a
withFiles act = withSystemTempDirectory "agent-context" $ \dir -> do
    writeManifest dir ["claude", "opencode"]
    for_ ["role.md", "installed.md"] $ \file ->
        writeFile (dir </> file) "# Role\nSince 2026-12-28.\n"
    writeFile (dir </> "note.md") "# Note\nn\n"
    writeFile
        (dir </> "qa.md")
        "---\ndescription: Runs QA\n---\n\n# QA\nTest.\nReport.\n"
    act dir

-- | Of two flavors, where only the named ones install the note.
writeManifest :: FilePath -> [Text] -> IO ()
writeManifest dir = encodeFile (dir </> "manifest.json") . manifest dir

manifest :: FilePath -> [Text] -> Value
manifest dir withNote =
    object
        [ "texts"
            .= object
                [ "role.md" .= source "role.md" "markdown"
                , "qa/SKILL.md" .= source "qa.md" "skill"
                , "note.md" .= source "note.md" "markdown"
                ]
        , -- Nothing installs the skill.
          "contexts"
            .= object ["role/r" .= [text "role.md"], "skill/qa" .= [text "qa/SKILL.md"]]
        , "installed"
            .= object
                [ "claude" .= install "claude" [at "installed.md" ["context" .= text "role/r"]]
                , "opencode" .= install "opencode" []
                ]
        ]
  where
    source file kind = object ["file" .= (dir </> file), "kind" .= text kind]
    install flavor files =
        object
            [ "configDir" .= text "~/.claude"
            , "everyAgent" .= ([] :: [Text])
            , "preloads" .= text "message"
            , "files" .= object (files <> [note | flavor `elem` withNote])
            ]
    note = at "note.md" ["text" .= text "note.md"]
    at file holds = fromString (dir </> file) .= object holds
    text = id :: Text -> Text

-- | A captured request of a name in a flavor, empty but for these fields.
captureOf :: Text -> Text -> [Pair] -> Value
captureOf flavor name fields =
    object $
        ["flavor" .= flavor, "name" .= name]
            <> [field .= ([] :: [Value]) | field <- ["system", "messages", "tools", "sent"]]
            <> fields

-- | A tool in one, by its name, description and schema.
toolOf :: Text -> Text -> Value -> Value
toolOf name description schema =
    object ["name" .= name, "description" .= description, "schema" .= schema]
