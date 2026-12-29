-- | What every case sees beside the kernel, the same bytes on every machine.
module SameKernel.Fixture (
    Fixture (..),
    Tools (..),
    makeFixture,
) where

import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.List (dropWhileEnd)
import Data.Word (Word32, Word8)
import System.Directory (
    createDirectory,
    getPermissions,
    setOwnerExecutable,
    setPermissions,
 )
import System.FilePath ((</>))
import System.Process (CreateProcess (..), proc, readCreateProcess)

{- | The folder @$SAME_KERNEL_TOOLS@ names (default.nix): in @bin@ bubblewrap,
bash, git and coreutils, in @lib@ libfaketime.
-}
newtype Tools = Tools FilePath

data Fixture = Fixture
    { tools :: Tools
    , folder :: FilePath
    {- ^ Holds @repo@, on branch @feat@ one commit past @main@; its
    @origin.git@; @bin/gh@, scripted; @stub@, the content of every stub
    file; and @random@, what @/dev/urandom@ gives.
    -}
    , headCommit :: String
    -- ^ The full hash of the HEAD of @repo@.
    }

-- | Fills an empty folder. Throws when git fails.
makeFixture :: Tools -> FilePath -> IO Fixture
makeFixture tools@(Tools installed) folder = do
    traverse_ (createDirectory . (folder </>)) ["repo", "bin"]
    traverse_
        git
        [ ["init", "-qb", "main"]
        , ["commit", "-q", "--allow-empty", "-m", "a"]
        , ["clone", "-q", "--bare", ".", folder </> "origin.git"]
        , ["remote", "add", "origin", "/origin.git"]
        , ["update-ref", "refs/remotes/origin/main", "main"]
        , ["checkout", "-qb", "feat"]
        ]
    ByteString.writeFile (repo </> "a") "a\n"
    traverse_ git [["add", "a"], ["commit", "-qm", "b"]]
    ByteString.writeFile gh fakeGh
    setPermissions gh . setOwnerExecutable True =<< getPermissions gh
    ByteString.writeFile (folder </> "stub") "stub\n"
    ByteString.writeFile (folder </> "random") randomBytes
    headCommit <- dropWhileEnd (== '\n') <$> git ["rev-parse", "HEAD"]
    pure Fixture {tools, folder, headCommit}
  where
    repo = folder </> "repo"
    gh = folder </> "bin/gh"
    git arguments =
        readCreateProcess
            (proc (installed </> "bin/git") arguments)
                { cwd = Just repo
                , env = Just (("PATH", installed </> "bin") : gitSettings)
                }
            ""

-- | No settings of this machine, and a fixed author and date: fixed hashes.
gitSettings :: [(String, String)]
gitSettings =
    [("GIT_CONFIG_GLOBAL", "/dev/null"), ("GIT_CONFIG_SYSTEM", "/dev/null")]
        <> [ ("GIT_" <> role <> "_" <> key, value)
           | role <- ["AUTHOR", "COMMITTER"]
           , (key, value) <-
                [ ("NAME", "r")
                , ("EMAIL", "r@x")
                , ("DATE", "2026-01-01T00:00:00Z")
                ]
           ]

-- | Knows one open pull request, of @feat@ into @main@. Refuses all else.
fakeGh :: ByteString
fakeGh =
    "#!/bin/sh\n\
    \case \"$1 $2\" in\n\
    \  \"pr view\")\n\
    \    case \"$3\" in https://*) url=$3 ;; *) url=https://github.com/o/r/pull/1 ;; esac\n\
    \    printf '{\"url\":\"%s\",\"baseRefName\":\"main\",\"baseRefOid\":\"%s\",\"headRefName\":\"feat\",\"isDraft\":false,\"state\":\"OPEN\"}' \"$url\" \"$(git rev-parse main)\"\n\
    \    exit 0 ;;\n\
    \esac\n\
    \echo \"fake gh: refused\" >&2\n\
    \exit 1\n"

-- | 1 MiB of a linear congruential generator: varied, not secret.
randomBytes :: ByteString
randomBytes = fst (ByteString.unfoldrN (1024 * 1024) step 351)
  where
    step :: Word32 -> Maybe (Word8, Word32)
    step n = Just (fromIntegral (n `shiftR` 16), n * 1103515245 + 12345)
