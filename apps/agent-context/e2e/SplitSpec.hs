-- | The built @agent-context@'s @split@, over files in a temp dir.
module SplitSpec (spec) where

import Data.Aeson (Value, encodeFile, object, (.=))
import Data.Foldable (for_)
import Data.List (isInfixOf)
import Data.Text (Text)
import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Hspec (
    Spec,
    describe,
    it,
    runIO,
    shouldBe,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "agent-context's split" $ do
    bin <- runIO (getEnv "AGENT_CONTEXT_BIN")
    let run dir files =
            readProcessWithExitCode
                bin
                ("split" : map (dir </>) ("manifest.json" : files))
                ""
        splits captures = withFiles $ \dir -> do
            let files = [show i <> ".json" | i <- [1 .. length captures]]
            for_ (zip files captures) $ \(file, value) -> encodeFile (dir </> file) value
            run dir files
        errs result = do
            (code, out, err) <- result
            (code, out) `shouldBe` (ExitFailure 2, "")
            err `shouldSatisfy` isInfixOf "agent-context: "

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
            ( "an altered text"
            , "# QA\nTest it.\nReport.\n" : held
            , "foreign line of qa/SKILL.md: # QA (and 1 more)"
            )
        , ("half a held text again", "Do it." : held, "foreign line of role.md: Do it.")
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

    for_
        [ ("a flavor the manifest lacks", capture "gone" "role/r" held)
        , ("a name the manifest lacks", capture "claude" "role/gone" held)
        , ("a file that is no capture", object [])
        ]
        $ \(what, value) ->
            it ("exits 2 on " <> what) $
                errs (splits [capture "claude" "role/r" [], value])

    it "exits 2 on no capture at all" $ do
        (code, _, _) <- withFiles (`run` [])
        code `shouldBe` ExitFailure 2

held :: [Text]
held = ["# Role\nDo it.\n"]

listed :: Text
listed = "- qa: Runs QA"

capture :: Text -> Text -> [Text] -> Value
capture flavor name system =
    object
        [ "flavor" .= flavor
        , "name" .= name
        , "system" .= system
        , "messages" .= ([] :: [Value])
        , "tools" .= ([] :: [Value])
        , "sent" .= ([] :: [Value])
        ]

-- | A dir with a manifest of a role's text and a skill's.
withFiles :: (FilePath -> IO a) -> IO a
withFiles act = withSystemTempDirectory "agent-context" $ \dir -> do
    writeFile (dir </> "role.md") "# Role\nDo it.\n"
    writeFile
        (dir </> "qa.md")
        "---\ndescription: Runs QA\n---\n\n# QA\nTest.\nReport.\n"
    encodeFile (dir </> "manifest.json") $
        object
            [ "texts"
                .= object
                    [ "role.md" .= source (dir </> "role.md") "markdown"
                    , "qa/SKILL.md" .= source (dir </> "qa.md") "skill"
                    ]
            , "contexts" .= object ["role/r" .= ["role.md" :: Text]]
            , "installed" .= object ["claude" .= install]
            ]
    act dir
  where
    source file kind = object ["file" .= file, "kind" .= (kind :: Text)]
    install =
        object
            [ "configDir" .= ("~/.claude" :: Text)
            , "everyAgent" .= ([] :: [Text])
            , "preloads" .= ("message" :: Text)
            , "files" .= object []
            ]
