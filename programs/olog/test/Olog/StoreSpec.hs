module Olog.StoreSpec (spec) where

import Data.Bits ((.&.))
import Data.List (nub, sort)
import Data.Maybe (mapMaybe)
import Hedgehog (evalIO, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Olog.Gen (genSlug)
import Olog.Slug (parseSlug)
import Olog.Store (
    Missing (..),
    Store,
    copyOlog,
    publish,
    published,
    readSvg,
    save,
    storeAt,
 )
import System.Directory (
    createDirectory,
    createDirectoryIfMissing,
    listDirectory,
 )
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createSymbolicLink, fileMode, getFileStatus)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the store" $ do
    it "makes the store and each olog's dir owner-only" $ inTemp $ \tmp -> do
        source <- olog tmp "src" "<svg/>"
        _ <- publish (store tmp) levels source
        modes <-
            mapM
                (fmap ((.&. 0o777) . fileMode) . getFileStatus)
                [tmp </> "data", tmp </> "data/levels"]
        modes `shouldBe` [0o700, 0o700]

    it "replaces a published drawing on republish" $ inTemp $ \tmp -> do
        first <- olog tmp "first" "<svg>1</svg>"
        second <- olog tmp "second" "<svg>2</svg>"
        _ <- publish (store tmp) levels first
        _ <- publish (store tmp) levels second
        readSvg (store tmp) levels `shouldReturn` Just "<svg>2</svg>"

    it "copies nothing when a file is missing" $ inTemp $ \tmp -> do
        createDirectory (tmp </> "from")
        writeFile (tmp </> "from/olog.svg") "<svg/>"
        createDirectory (tmp </> "to")
        result <- copyOlog (tmp </> "from") (tmp </> "to")
        files <- listDirectory (tmp </> "to")
        (result, files) `shouldBe` (Left (Missing (tmp </> "from/olog.d2")), [])

    it "saves a published olog's two files, and refuses an unpublished slug" $
        inTemp $ \tmp -> do
            source <- olog tmp "src" "<svg/>"
            _ <- publish (store tmp) levels source
            saved <- save (store tmp) levels (tmp </> "docs/levels")
            files <- listDirectory (tmp </> "docs/levels")
            missing <- save (store tmp) other (tmp </> "docs/other")
            (saved, sort files, missing)
                `shouldBe` ( Right ()
                           , ["olog.d2", "olog.svg"]
                           , Left (Missing (tmp </> "data/other/olog.d2"))
                           )

    it "never lists or reads through a symlink, nor a dir with no slug name" $
        inTemp $ \tmp -> do
            source <- olog tmp "src" "<svg/>"
            _ <- publish (store tmp) levels source
            createSymbolicLink (tmp </> "data/levels") (tmp </> "data/linked")
            createDirectoryIfMissing True (tmp </> "data/real")
            createSymbolicLink (source </> "olog.svg") (tmp </> "data/real/olog.svg")
            createDirectoryIfMissing True (tmp </> "data/.hidden")
            writeFile (tmp </> "data/.hidden/olog.svg") "<svg/>"
            listed <- published (store tmp)
            drawings <- mapM (readSvg (store tmp)) (slugs ["linked", "real"])
            (listed, drawings) `shouldBe` ([levels], [Nothing, Nothing])

    it "lists none before the first publish" $ inTemp $ \tmp ->
        published (store tmp) `shouldReturn` []

    it "lists every published slug once, sorted" $ hedgehog $ do
        names <- forAll (Gen.list (Range.linear 0 8) genSlug)
        listed <- evalIO $ inTemp $ \tmp -> do
            source <- olog tmp "src" "<svg/>"
            mapM_ (\name -> publish (store tmp) name source) names
            published (store tmp)
        listed === sort (nub names)
  where
    inTemp = withSystemTempDirectory "olog-store"
    store tmp = storeAt (tmp </> "data") :: Store
    levels = slug "levels"
    other = slug "other"
    slugs = mapMaybe parseSlug
    slug name = case slugs [name] of
        [parsed] -> parsed
        _ -> error "not a slug"

-- | A dir under @tmp@ holding an olog source and this drawing.
olog :: FilePath -> FilePath -> String -> IO FilePath
olog tmp name svg = do
    let dir = tmp </> name
    createDirectory dir
    writeFile (dir </> "olog.d2") "a -> b"
    writeFile (dir </> "olog.svg") svg
    pure dir
