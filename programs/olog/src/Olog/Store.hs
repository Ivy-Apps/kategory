{- | The published ologs: one directory per slug under the data dir, each
holding 'ologFiles'. The only module that knows that layout.
-}
module Olog.Store (
    Store,
    Missing (..),
    openStore,
    storeAt,
    publish,
    save,
    published,
    readSvg,
) where

import Control.Exception (tryJust)
import Control.Monad (filterM, guard)
import Data.ByteString qualified as ByteString
import Data.List (sort)
import Data.Maybe (isJust, mapMaybe)
import Data.Text qualified as Text
import Olog.Slug (Slug, parseSlug, slugText)
import System.Directory (
    XdgDirectory (XdgData),
    copyFile,
    createDirectory,
    createDirectoryIfMissing,
    doesDirectoryExist,
    getXdgDirectory,
    listDirectory,
    removePathForcibly,
    renameDirectory,
 )
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError)
import System.Posix.Files (
    fileExist,
    getSymbolicLinkStatus,
    isDirectory,
    isRegularFile,
    setFileMode,
 )

-- | The data dir, @$XDG_DATA_HOME/olog@.
newtype Store = Store FilePath

-- | A file 'copyOlog' found missing in its source dir.
newtype Missing = Missing FilePath
    deriving stock (Eq, Show)

{- | The XDG data dir, read the way 'getXdgDirectory' does: a user unit
without @XDG_DATA_HOME@ and a shell with it set to the default agree.
-}
openStore :: IO Store
openStore = Store <$> getXdgDirectory XdgData "olog"

storeAt :: FilePath -> Store
storeAt = Store

{- | The olog in @from@ published as @slug@, replacing an earlier one.

Both files are staged in a sibling dir, then swapped in by two renames: a
reader finds the old pair, no olog for that instant, or the new pair, never
one file of each. The staging names start with a dot, which no 'Slug' does,
so 'published' never lists them; a publish a crash cut short leaves them,
and the next one clears them. Two publishes of one slug at once may still
clash: one person publishes, so that is left alone.
-}
publish :: Store -> Slug -> FilePath -> IO (Either Missing ())
publish (Store root) slug from = do
    let to = root </> slugDir slug
        staged = root </> ('.' : slugDir slug <> ".new")
        old = root </> ('.' : slugDir slug <> ".old")
    createDirectoryIfMissing True root
    mapM_ removePathForcibly [staged, old]
    createDirectory staged
    -- Owner only: the store and each olog in it.
    mapM_ (`setFileMode` 0o700) [root, staged]
    copyOlog from staged >>= \case
        Left missing -> Left missing <$ removePathForcibly staged
        Right () -> do
            -- No earlier olog: nothing to move aside.
            _ <- tryJust (guard . isDoesNotExistError) (renameDirectory to old)
            renameDirectory staged to
            Right () <$ removePathForcibly old

{- | The olog published as @slug@ copied into @to@, made if missing. It
reads the two files by path, so a publish of the same slug between the two
reads would mix the pair: one person runs both, so that is left alone.
-}
save :: Store -> Slug -> FilePath -> IO (Either Missing ())
save (Store root) slug to = do
    createDirectoryIfMissing True to
    copyOlog (root </> slugDir slug) to

{- | 'ologFiles' copied from one dir into another, all checked first so a
missing one copies nothing. 'copyFile' writes a temp file then renames it,
so a reader never sees half a file.
-}
copyOlog :: FilePath -> FilePath -> IO (Either Missing ())
copyOlog from to = do
    absent <- filterM (fmap not . fileExist) [from </> file | file <- ologFiles]
    case absent of
        missing : _ -> pure (Left (Missing missing))
        [] -> Right <$> mapM_ (\file -> copyFile (from </> file) (to </> file)) ologFiles

{- | The source and its drawing. The notes beside them stay out: the
server may sit on a shared network.
-}
ologFiles :: [FilePath]
ologFiles = ["olog.d2", svgFile]

svgFile :: FilePath
svgFile = "olog.svg"

-- | Every slug with a drawing, sorted.
published :: Store -> IO [Slug]
published (Store root) =
    doesDirectoryExist root >>= \case
        False -> pure []
        True -> do
            names <- listDirectory root
            let slugs = mapMaybe (parseSlug . Text.pack) names
            sort <$> filterM (fmap isJust . drawingOf root) slugs

-- | The drawing published as @slug@, if any.
readSvg :: Store -> Slug -> IO (Maybe ByteString.ByteString)
readSvg (Store root) slug =
    drawingOf root slug >>= traverse ByteString.readFile

{- | The drawing's path when its dir is a real directory and the drawing a
regular file: a symlink planted in the store never leads the server out.
-}
drawingOf :: FilePath -> Slug -> IO (Maybe FilePath)
drawingOf root slug = do
    let dir = root </> slugDir slug
        file = dir </> svgFile
    dirOk <- statIs isDirectory dir
    fileOk <- statIs isRegularFile file
    pure $ case (dirOk, fileOk) of
        (True, True) -> Just file
        _ -> Nothing
  where
    statIs kind path =
        fileExist path >>= \case
            False -> pure False
            True -> kind <$> getSymbolicLinkStatus path

slugDir :: Slug -> FilePath
slugDir = Text.unpack . slugText
