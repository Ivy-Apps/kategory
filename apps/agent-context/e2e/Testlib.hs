-- | Runs the built @agent-context@, over files in a temp dir.
module Testlib (binary, agentContext, refuses, withFiles) where

import Data.Aeson (Value, encodeFile, object, (.=))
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

-- | A dir with a manifest of a role's text, its installed file and a skill's text.
withFiles :: (FilePath -> IO a) -> IO a
withFiles act = withSystemTempDirectory "agent-context" $ \dir -> do
    encodeFile (dir </> "manifest.json") (manifest dir)
    for_ ["role.md", "installed.md"] $ \file ->
        writeFile (dir </> file) "# Role\nSince 2026-12-28.\n"
    writeFile
        (dir </> "qa.md")
        "---\ndescription: Runs QA\n---\n\n# QA\nTest.\nReport.\n"
    act dir

manifest :: FilePath -> Value
manifest dir =
    object
        [ "texts"
            .= object
                [ "role.md" .= source "role.md" "markdown"
                , "qa/SKILL.md" .= source "qa.md" "skill"
                ]
        , -- Nothing installs the skill.
          "contexts"
            .= object ["role/r" .= [text "role.md"], "skill/qa" .= [text "qa/SKILL.md"]]
        , "installed" .= object ["claude" .= install]
        ]
  where
    source file kind = object ["file" .= (dir </> file), "kind" .= text kind]
    install =
        object
            [ "configDir" .= text "~/.claude"
            , "everyAgent" .= ([] :: [Text])
            , "preloads" .= text "message"
            , "files"
                .= object
                    [ fromString (dir </> "installed.md")
                        .= object ["context" .= text "role/r"]
                    ]
            ]
    text = id :: Text -> Text
