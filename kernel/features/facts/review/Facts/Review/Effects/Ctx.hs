{- | A branch's diff as the @ctx@ on PATH writes it, run in the directory
'Shared.Effects.FileSystem.inDirectory' scopes: the merge base of two commits to the second, read back from the
folder @ctx diff@ prints. A @ctx@ that fails, as on a commit the repo lacks,
or one too old to write the attributes file, throws 'CtxFailed': a review
never reads a diff it could not get.
-}
module Facts.Review.Effects.Ctx (
    Ctx (..),
    CtxDiff (..),
    CtxFailed (..),
    branchDiff,
    readFolder,
    runCtxIO,
) where

import Control.Exception (Exception)
import Control.Exception qualified as Exception
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Effectful (
    Dispatch (Dynamic),
    DispatchOf,
    Eff,
    Effect,
    IOE,
    liftIO,
    (:>),
 )
import Effectful.Dispatch.Dynamic (interpret, send)
import Effectful.Exception (throwIO)
import Facts.Review.Logic.Gather (DiffFolder (..))
import Shared.Effects.FileSystem (RoFileSystem, procHere)
import Shared.Stored.StepArtifact (Branch (..), Sha, shaText)
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readCreateProcessWithExitCode)

data Ctx :: Effect where
    BranchDiff :: Branch -> Sha -> Ctx m CtxDiff

type instance DispatchOf Ctx = Dynamic

-- | The files of a @ctx diff@ folder a review gathers.
data CtxDiff = CtxDiff
    { folder :: DiffFolder
    , rules :: Text
    -- ^ The repo's rule files for the changed paths, one per line.
    , similar :: Text
    -- ^ Earlier commits on the changed paths, @<sha> <subject>@ per line.
    }
    deriving stock (Eq, Show)

{- | What @ctx@ printed on stderr when it failed, or why its folder is
unusable: a message and a fix line.
-}
newtype CtxFailed = CtxFailed Text
    deriving stock (Show)

instance Exception CtxFailed

{- | @ctx diff <base> <head>@: merge-base(base, head) .. head, committed
files only. The base is any ref git reads: a branch or a sha.
-}
branchDiff :: (Ctx :> es) => Branch -> Sha -> Eff es CtxDiff
branchDiff base = send . BranchDiff base

runCtxIO :: (IOE :> es, RoFileSystem :> es) => Eff (Ctx : es) a -> Eff es a
runCtxIO = interpret $ \_ -> \case
    BranchDiff (Branch base) head' ->
        procHere "ctx" ["diff", Text.unpack base, Text.unpack (shaText head')]
            >>= liftIO . (`readCreateProcessWithExitCode` "")
            >>= \case
                (ExitSuccess, out, _) -> liftIO (readFolder (takeWhile (/= '\n') out))
                (ExitFailure _, _, err) -> throwIO (CtxFailed (Text.pack err))

{- | The folder @ctx diff@ wrote. Bytes decoded leniently: a diff holds
whatever encoding its files use, and a byte that is not UTF-8 reads as
U+FFFD. Throws 'CtxFailed' when the folder has no attributes file.
-}
readFolder :: FilePath -> IO CtxDiff
readFolder dir =
    CtxDiff
        <$> ( DiffFolder
                <$> file "index"
                <*> file "status"
                <*> file "diff"
                <*> attributes
            )
        <*> file "rules"
        <*> file "similar"
  where
    file name = decodeUtf8Lenient <$> ByteString.readFile (dir </> name)
    -- An older ctx on PATH writes no attributes: reading on would drop the
    -- repo's opt-outs without a word, so it fails loudly instead.
    attributes =
        doesFileExist (dir </> "attributes") >>= \case
            True -> file "attributes"
            False ->
                Exception.throwIO
                    ( CtxFailed
                        ( "ctx wrote no attributes file in "
                            <> Text.pack dir
                            <> ": the ctx on PATH is older than state\nfix: put the ctx of this state's build first on PATH"
                        )
                    )
