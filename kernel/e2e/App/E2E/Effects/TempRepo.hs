-- | Files and git on a temp repo, for the specs that run a real binary on one.
module App.E2E.Effects.TempRepo (gitIn, commitIn, headIn, inTree, writeIn) where

import Data.ByteString qualified as ByteString
import Data.Foldable (for_, traverse_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Shared.Stored.StepArtifact (Sha (..))
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process qualified as Process

-- | Git's stdout, run in the directory; a failure throws.
gitIn :: FilePath -> [String] -> IO String
gitIn dir args =
    Process.readCreateProcess (Process.proc "git" args) {Process.cwd = Just dir} ""

-- | A commit of these files, by path and content, on the repo's HEAD: its sha.
commitIn :: FilePath -> [(FilePath, String)] -> String -> IO Sha
commitIn dir files message = do
    for_ files $ \(path, text) -> do
        createDirectoryIfMissing True (takeDirectory (dir </> path))
        writeFile (dir </> path) text
    _ <- gitIn dir ["add", "--all"]
    _ <-
        gitIn
            dir
            [ "-c"
            , "user.name=t"
            , "-c"
            , "user.email=t@example.com"
            , "-c"
            , "commit.gpgsign=false"
            , "commit"
            , "--quiet"
            , "--allow-empty"
            , "-m"
            , message
            ]
    headIn dir

headIn :: FilePath -> IO Sha
headIn dir = Sha . Text.strip . Text.pack <$> gitIn dir ["rev-parse", "HEAD"]

-- | The action on a temp directory holding these files, by path and content.
inTree :: [(FilePath, Text)] -> (FilePath -> IO a) -> IO a
inTree files act = withSystemTempDirectory "e2e-tree" $ \root ->
    traverse_ (writeIn root) files *> act root

-- | The file at the path below the directory, its parents made, as UTF-8.
writeIn :: FilePath -> (FilePath, Text) -> IO ()
writeIn dir (path, content) = do
    createDirectoryIfMissing True (takeDirectory (dir </> path))
    ByteString.writeFile (dir </> path) (encodeUtf8 content)
