module Olog.StoreSpec (spec) where

import Data.Bits ((.&.))
import Data.List (nub, sort)
import Hedgehog (cover, evalIO, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Olog.Gen (genSlug, slug)
import Olog.Store (
    Missing (..),
    Store,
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

    it "leaves only the olog's dir in the store after a republish" $
        inTemp $ \tmp -> do
            source <- olog tmp "src" "<svg/>"
            _ <- publish (store tmp) levels source
            _ <- publish (store tmp) levels source
            listDirectory (tmp </> "data") `shouldReturn` ["levels"]

    it "refuses a source dir with a file missing" $ inTemp $ \tmp -> do
        from <- svgOnly tmp
        publish (store tmp) levels from
            `shouldReturn` Left (Missing (from </> "olog.d2"))

    it "keeps the published olog when a republish has a file missing" $
        inTemp $ \tmp -> do
            source <- olog tmp "src" "<svg>1</svg>"
            _ <- publish (store tmp) levels source
            _ <- publish (store tmp) levels =<< svgOnly tmp
            readSvg (store tmp) levels `shouldReturn` Just "<svg>1</svg>"

    it "saves a published olog's two files" $ inTemp $ \tmp -> do
        source <- olog tmp "src" "<svg/>"
        _ <- publish (store tmp) levels source
        _ <- save (store tmp) levels (tmp </> "docs/levels")
        sort <$> listDirectory (tmp </> "docs/levels")
            `shouldReturn` ["olog.d2", "olog.svg"]

    it "refuses to save an unpublished slug" $ inTemp $ \tmp ->
        save (store tmp) other (tmp </> "docs/other")
            `shouldReturn` Left (Missing (tmp </> "data/other/olog.d2"))

    it "never lists or reads through a symlinked dir" $ inTemp $ \tmp -> do
        source <- olog tmp "src" "<svg/>"
        _ <- publish (store tmp) levels source
        createSymbolicLink (tmp </> "data/levels") (tmp </> "data/linked")
        listed <- published (store tmp)
        drawing <- readSvg (store tmp) (slug "linked")
        (listed, drawing) `shouldBe` ([levels], Nothing)

    it "never lists or reads through a symlinked drawing" $ inTemp $ \tmp -> do
        source <- olog tmp "src" "<svg/>"
        createDirectoryIfMissing True (tmp </> "data/real")
        createSymbolicLink (source </> "olog.svg") (tmp </> "data/real/olog.svg")
        listed <- published (store tmp)
        drawing <- readSvg (store tmp) (slug "real")
        (listed, drawing) `shouldBe` ([], Nothing)

    it "never lists a dir with no slug name" $ inTemp $ \tmp -> do
        createDirectoryIfMissing True (tmp </> "data/.hidden")
        writeFile (tmp </> "data/.hidden/olog.svg") "<svg/>"
        published (store tmp) `shouldReturn` []

    it "lists none before the first publish" $ inTemp $ \tmp ->
        published (store tmp) `shouldReturn` []

    it "lists every published slug once, sorted" $ hedgehog $ do
        -- A small pool, so a slug is often published twice.
        pool <- forAll (Gen.list (Range.linear 1 3) genSlug)
        names <- forAll (Gen.list (Range.linear 0 8) (Gen.element pool))
        cover 20 "a slug published twice" (length (nub names) < length names)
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

-- | A dir under @tmp@ holding a drawing and no source.
svgOnly :: FilePath -> IO FilePath
svgOnly tmp = do
    let dir = tmp </> "svg-only"
    createDirectory dir
    writeFile (dir </> "olog.svg") "<svg/>"
    pure dir

-- | A dir under @tmp@ holding an olog source and this drawing.
olog :: FilePath -> FilePath -> String -> IO FilePath
olog tmp name svg = do
    let dir = tmp </> name
    createDirectory dir
    writeFile (dir </> "olog.d2") "a -> b"
    writeFile (dir </> "olog.svg") svg
    pure dir
