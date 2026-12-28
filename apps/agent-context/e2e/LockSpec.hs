-- | The built @agent-context@'s @lock@ and @diff@, over files in a temp dir.
module LockSpec (spec) where

import Data.Aeson (Value, encodeFile, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Data.List (isInfixOf)
import Data.String (fromString)
import Data.Text (Text)
import System.Directory (removeFile)
import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hClose)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (
    CreateProcess (std_out),
    StdStream (UseHandle),
    createPipe,
    proc,
    readCreateProcessWithExitCode,
    waitForProcess,
    withCreateProcess,
 )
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
spec = describe "agent-context's locks" $ do
    bin <- runIO (getEnv "AGENT_CONTEXT_BIN")
    let run args = readCreateProcessWithExitCode (proc bin args) ""
        lock dir = run ["lock", dir </> "manifest.json"]
        diff dir = run ["diff", dir </> "old.lock", dir </> "new.lock"]
        -- The lock of the files as they are, kept under a name.
        lockAs dir name = do
            (code, out, err) <- lock dir
            (code, err) `shouldBe` (ExitSuccess, "")
            writeFile (dir </> name) out
        errs result = do
            (code, out, err) <- result
            (code, out) `shouldBe` (ExitFailure 2, "")
            err `shouldSatisfy` isInfixOf "agent-context: "
        finds dir what = do
            (code, out, err) <- lock dir
            (code, take 1 out) `shouldBe` (ExitFailure 1, "{")
            err `shouldSatisfy` isInfixOf what

    it "exits 0 and says nothing for the same texts" $ withFiles $ \dir -> do
        lockAs dir "old.lock"
        lockAs dir "new.lock"
        diff dir `shouldReturn` (ExitSuccess, "", "")

    it "exits 1 on a changed date, and says whom it reaches" $ withFiles $ \dir -> do
        lockAs dir "old.lock"
        ByteString.writeFile (dir </> "role.md") "# Role\nSince 2026-12-29.\n"
        ByteString.writeFile (dir </> "installed.md") "# Role\nSince 2026-12-29.\n"
        lockAs dir "new.lock"
        diff dir
            `shouldReturn` ( ExitFailure 1
                           , unlines
                                [ "agent-context: what agents read changed."
                                , "  role.md > Role"
                                , "    changed, still 25 bytes"
                                , "    reaches: role r"
                                ]
                           , ""
                           )

    it "reads an empty old file as a lock of nothing" $ withFiles $ \dir -> do
        writeFile (dir </> "old.lock") ""
        lockAs dir "new.lock"
        (code, out, _) <- diff dir
        (code, "role r: new start context" `isInfixOf` out)
            `shouldBe` (ExitFailure 1, True)

    it "exits 1 on an installed file that is not its texts, the lock printed" $
        withFiles $ \dir -> do
            ByteString.appendFile (dir </> "installed.md") "\nstray\n"
            finds dir "installed.md is not the texts of role/r"

    it "exits 1 on a store path that is none of the texts" $ withFiles $ \dir -> do
        ByteString.writeFile (dir </> "role.md") ("# Role\nRead " <> storePath <> ".\n")
        ByteString.writeFile
            (dir </> "installed.md")
            ("# Role\nRead " <> storePath <> ".\n")
        finds dir ("role.md names " <> Char8.unpack storePath)

    for_
        [ ("a file that is not there", \dir -> removeFile (dir </> "role.md"))
        ,
            ( "a text that is not UTF-8"
            , \dir -> ByteString.writeFile (dir </> "role.md") "\xff"
            )
        , ("a manifest that is none", \dir -> writeFile (dir </> "manifest.json") "{}")
        ]
        $ \(what, spoil) ->
            it ("exits 2 on " <> what) $ withFiles $ \dir -> do
                spoil dir
                errs (lock dir)

    for_
        [ ("a doubled key in the lock", doubled)
        , ("an empty new lock", const "")
        ]
        $ \(what, spoil) ->
            it ("exits 2 on " <> what) $ withFiles $ \dir -> do
                lockAs dir "old.lock"
                ByteString.writeFile (dir </> "new.lock") . spoil
                    =<< ByteString.readFile (dir </> "old.lock")
                errs (diff dir)

    it "exits 2 when the lock cannot be written out" $ withFiles $ \dir -> do
        (readEnd, writeEnd) <- createPipe
        hClose readEnd
        let command = (proc bin ["lock", dir </> "manifest.json"]) {std_out = UseHandle writeEnd}
        withCreateProcess command (\_ _ _ process -> waitForProcess process)
            `shouldReturn` ExitFailure 2
  where
    doubled lock =
        let (before, rest) = Char8.breakSubstring "    \"role.md\": [" lock
         in before <> "    \"role.md\": [],\n" <> rest

storePath :: ByteString
storePath = "/nix/store/" <> Char8.replicate 32 'a' <> "-gone.md"

-- | A dir with a manifest of one role, its text and its installed file.
withFiles :: (FilePath -> IO a) -> IO a
withFiles act = withSystemTempDirectory "agent-context" $ \dir -> do
    encodeFile (dir </> "manifest.json") (manifest dir)
    for_ ["role.md", "installed.md"] $ \file ->
        ByteString.writeFile (dir </> file) "# Role\nSince 2026-12-28.\n"
    act dir

manifest :: FilePath -> Value
manifest dir =
    object
        [ "texts"
            .= object
                ["role.md" .= object ["file" .= (dir </> "role.md"), "kind" .= text "markdown"]]
        , "contexts" .= object ["role/r" .= [text "role.md"]]
        , "installed"
            .= object
                [ "claude"
                    .= object
                        [ "configDir" .= text "~/.claude"
                        , "everyAgent" .= ([] :: [Text])
                        , "preloads" .= text "message"
                        , "files"
                            .= object
                                [ fromString (dir </> "installed.md")
                                    .= object ["context" .= text "role/r"]
                                ]
                        ]
                ]
        ]
  where
    text = id :: Text -> Text
