-- | The built @agent-context@'s @record@ and @print@, over files in a temp dir.
module RecordSpec (spec) where

import Data.Aeson (Value, encodeFile, object, (.=))
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)
import Testlib (agentContext, refuses, withFiles)

spec :: Spec
spec = describe "agent-context's views of a capture" $ do
    it
        "records the same for new prose of ours, another day and a skill dir elsewhere"
        $ withFiles
        $ \dir -> do
            recordAs dir "old.lock" "# Role\nSince 2026-12-28.\n" (client "2026-12-28")
            recordAs dir "new.lock" "# Role\nBe brief.\n## New\n" (client "2027-03-01")
            diff dir `shouldReturn` (ExitSuccess, "", "")

    it "records a new word of the client, and names the block and heading" $
        withFiles $ \dir -> do
            recordAs dir "old.lock" "# Role\n" "You are an agent.\n# Tone\nBe kind."
            recordAs dir "new.lock" "# Role\n" "You are an agent.\n# Tone\nBe very kind."
            (code, out, _) <- diff dir
            code `shouldBe` ExitFailure 1
            lines out `shouldSatisfy` elem "  role/r > system: Tone"

    it "refuses two captures of one name" $ withFiles $ \dir -> do
        write dir "# Role\n" "Hi."
        refuses (run dir "record" ["capture.json", "capture.json"])

    it "prints the whole request, each part under its block and owner" $
        withFiles $ \dir -> do
            write dir "# Role\nr\n" "Hi."
            run dir "print" ["capture.json"]
                `shouldReturn` ( ExitSuccess
                               , unlines
                                    [ "role/r, flavor claude"
                                    , "==== system 1: client"
                                    , "Hi."
                                    , "==== system 2: ours role.md"
                                    , "# Role"
                                    , "r"
                                    , "==== system 2: client"
                                    , ""
                                    , ""
                                    , "==== user message 3: brief"
                                    , "Do it"
                                    , "==== tool Read description: client"
                                    , "Runs"
                                    , "==== tool Read schema: client"
                                    , "{}"
                                    ]
                               , ""
                               )

    for_ ["record", "print"] $ \command ->
        it (command <> " exits 2 on a file that is no capture") $ withFiles $ \dir -> do
            write dir "# Role\n" "Hi."
            refuses (run dir command ["manifest.json"])
  where
    client day = "Today's date is " <> day <> "."
    run dir command captures =
        agentContext (command : map (dir </>) ("manifest.json" : captures))
    diff dir = agentContext ["diff", dir </> "old.lock", dir </> "new.lock"]
    recordAs dir file ours theirs = do
        write dir ours theirs
        (code, out, err) <- run dir "record" ["capture.json"]
        (code, err) `shouldBe` (ExitSuccess, "")
        writeFile (dir </> file) out

-- | The role's text, its installed file, and a request with it after the client's text.
write :: FilePath -> Text -> Text -> IO ()
write dir ours theirs = do
    writeFile (dir </> "role.md") (Text.unpack ours)
    writeFile
        (dir </> "installed.md")
        ("---\ntools: Read\n---\n\n" <> Text.unpack ours)
    encodeFile (dir </> "capture.json") $
        object
            [ "flavor" .= ("claude" :: Text)
            , "name" .= ("role/r" :: Text)
            , "system" .= [theirs, ours]
            , "messages" .= [object ["role" .= ("user" :: Text), "text" .= ("Do it" :: Text)]]
            , "tools" .= [tool]
            , "sent" .= [object ["owner" .= ("brief" :: Text), "text" .= ("Do it" :: Text)]]
            ]
  where
    tool :: Value
    tool =
        object
            [ "name" .= ("Read" :: Text)
            , "description" .= ("Runs" :: Text)
            , "schema" .= object []
            ]
