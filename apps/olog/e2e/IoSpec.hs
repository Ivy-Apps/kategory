-- | The built @olog@'s @render@, in a temp dir.
module IoSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import System.Directory (
    copyFile,
    doesFileExist,
    getCurrentDirectory,
    listDirectory,
 )
import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (proc, readCreateProcessWithExitCode)
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldReturn)

spec :: Spec
spec = describe "olog's files" $ do
    bin <- runIO (getEnv "OLOG_BIN")
    root <- runIO getCurrentDirectory
    let fixture = root </> "test/fixtures/08b-levels.d2"
        render dir = readCreateProcessWithExitCode (proc bin ["render", dir]) ""
        -- A temp dir holding the fixture as olog.d2.
        withOlog act =
            withSystemTempDirectory "olog" $ \work -> do
                copyFile fixture (work </> "olog.d2")
                act work
        renderedSvg work = render work *> ByteString.readFile (work </> "olog.svg")

    it "renders the same SVG twice" $ withOlog $ \work -> do
        svg <- renderedSvg work
        renderedSvg work `shouldReturn` svg

    it "renders a PNG, silent, exit 0" $ withOlog $ \work -> do
        out <- render work
        png <- doesFileExist (work </> "olog.png")
        (out, png) `shouldBe` ((ExitSuccess, "", ""), True)

    for_ leaks $ \(name, tail') -> do
        it ("refuses to render an olog with " <> name <> ", drawing nothing") $
            withOlog $ \work -> do
                line <- appendLines work tail'
                (code, _, err) <- render work
                files <- listDirectory work
                (code, takeWhile (/= ' ') err, files)
                    `shouldBe` ( ExitFailure 1
                               , work </> "olog.d2:" <> show line <> ":"
                               , ["olog.d2"]
                               )

    it "refuses a dir with no olog.d2, exit 1" $
        withSystemTempDirectory "olog" $ \empty -> do
            (code, _, err) <- render empty
            (code, take 6 err) `shouldBe` (ExitFailure 1, "olog: ")

{- | Tails that would make d2 read a local file into the SVG: an icon, one
hidden from a line-by-line reader by a block string, and an import.
-}
leaks :: [(String, ByteString)]
leaks =
    [ ("an icon", "leak: \"a leak\" {class: type; icon: /etc/hostname}\n")
    ,
        ( "a block string hiding an icon"
        , "leak: \"a leak\" {class: type; near: |x top-center #}\n\
          \# |; icon: /etc/hostname}\n"
        )
    , ("an import", "leak: \"a leak\" {class: type; near: @leak}\n")
    ]

-- | The olog in @dir@ given these last lines. Returns the first one's number.
appendLines :: FilePath -> ByteString -> IO Int
appendLines dir tail' = do
    let file = dir </> "olog.d2"
    before <- Char8.count '\n' <$> ByteString.readFile file
    ByteString.appendFile file tail'
    pure (before + 1)
