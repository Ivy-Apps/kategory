-- | The @ctx@ on PATH, and the folder it writes.
module Facts.Review.Effects.Impl.Ctx (
    runCtxIO,
    readFolder,
) where

import Control.Exception qualified as Exception
import Data.ByteString qualified as ByteString
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Effectful (Eff, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.Exception (throwIO)
import Facts.Review.Effects.Ctx (Ctx (..), CtxDiff (..), CtxFailed (..))
import Facts.Review.Logic.Gather (DiffFolder (..))
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.Impl.FileSystem (procHere)
import Shared.Stored.StepArtifact (Branch (..), shaText)
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readCreateProcessWithExitCode)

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
