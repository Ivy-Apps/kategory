-- | The built @olog@'s @render@, in a temp dir.
module IoSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Data.List (sort)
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
import Test.Hspec (
    Spec,
    describe,
    it,
    runIO,
    shouldBe,
    shouldContain,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "olog's files" $ do
    bin <- runIO (getEnv "OLOG_BIN")
    root <- runIO getCurrentDirectory
    let fixture = root </> "test/fixtures/08b-levels"
        render dir = readCreateProcessWithExitCode (proc bin ["render", dir]) ""
        -- A temp dir holding the fixture's two files.
        withOlog act =
            withSystemTempDirectory "olog" $ \work -> do
                for_ ["olog.d2", "equations.tex"] $ \file ->
                    copyFile (fixture </> file) (work </> file)
                act work
        -- It fails with this in its error, and writes nothing.
        refuses said work = do
            (code, _, err) <- render work
            err `shouldContain` said
            files <- listDirectory work
            (code, sort files)
                `shouldBe` (ExitFailure 1, ["equations.tex", "olog.d2"])
        renderedSvg work = render work *> ByteString.readFile (work </> "olog.svg")

    it "renders the same SVG twice" $ withOlog $ \work -> do
        svg <- renderedSvg work
        renderedSvg work `shouldReturn` svg

    it "renders a PNG, silent, exit 0" $ withOlog $ \work -> do
        out <- render work
        png <- doesFileExist (work </> "olog.png")
        (out, png) `shouldBe` ((ExitSuccess, "", ""), True)

    it "writes a page that holds the whole SVG and names the olog" $
        withOlog $ \work -> do
            svg <- renderedSvg work
            page <- ByteString.readFile (work </> "olog.html")
            page `shouldSatisfy` Char8.isInfixOf (snd (Char8.breakSubstring "<svg" svg))
            page
                `shouldSatisfy` Char8.isInfixOf
                    "<title>What are the levels, and how does each relate to the next?</title>"

    for_ badEquations $ \(name, equations, said) -> do
        it ("refuses equations with " <> name <> ", drawing nothing") $
            withOlog $ \work -> do
                ByteString.writeFile (work </> "equations.tex") equations
                refuses said work

    for_ leaks $ \(name, tail') -> do
        it ("refuses to render an olog with " <> name <> ", drawing nothing") $
            withOlog $ \work -> do
                line <- appendLines work tail'
                refuses (work </> "olog.d2:" <> show line <> ":") work

    it "refuses a dir with no olog.d2, exit 1" $
        withSystemTempDirectory "olog" $ \empty -> do
            (code, _, err) <- render empty
            (code, take 6 err) `shouldBe` (ExitFailure 1, "olog: ")

-- | Equations and what the error says of them.
badEquations :: [(String, ByteString, String)]
badEquations =
    [
        ( "a command LaTeX does not know"
        , "x = \\foo"
        , "Undefined control sequence \\foo"
        )
    , ("an open brace", "x_{i = y", "equations.tex: ")
    , ("nothing in them", "", "block string cannot be empty")
    ,
        ( "a line that ends the math block"
        , "x\n|||\nicon: /etc/hostname\n"
        , "equations.tex:2: "
        )
    , ("a backtick", "`x`", "equations.tex:1: ")
    , ("a $", "${x}", "equations.tex:1: ")
    , ("an @", "@x", "equations.tex:1: ")
    ,
        ( "a live link"
        , "x\n\\mmlToken{mi}[href=\"javascript:alert(1)\"]{x}"
        , "equations.tex:2: "
        )
    ]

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
