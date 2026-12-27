{- | An olog's folder read and drawn: @olog.svg@, @olog.png@ and @olog.html@
beside its @olog.d2@ and @equations.tex@, made by the d2 and rsvg-convert on
PATH.
-}
module Olog.Render (Failure (..), Source (..), readOlog, render) where

import Control.Exception (IOException, try)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Bifunctor (first)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Olog.D2 (Olog, Refusal, ologTitle, oneLine, parseOlog, tshow)
import Olog.Equations (Equations, equationsText, parseEquations)
import Olog.Picture (htmlPage, pad, picture, svgFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

-- | Why an olog was not read, or drew nothing or only part.
data Failure
    = -- | The file could not be read, such as a missing one.
      Unreadable IOException
    | NotUtf8 FilePath
    | -- | The file is not an olog's: its parser refused this line.
      Refused FilePath Refusal
    | -- | A tool failed: its name and what it said.
      ToolFailed Text Text
    deriving stock (Eq, Show)

-- | An olog's two files, parsed.
data Source = Source
    { olog :: Olog
    , statements :: Text
    -- ^ @olog.d2@ as written, which @olog@ was parsed from
    , equations :: Equations
    }
    deriving stock (Eq, Show)

-- | The olog in a folder.
readOlog :: FilePath -> IO (Either Failure Source)
readOlog dir = runExceptT $ do
    (statements, olog) <- parsed (dir </> "olog.d2") parseOlog
    (_, equations) <- parsed (dir </> "equations.tex") parseEquations
    pure Source {olog, statements, equations}

-- | A file's text, and what its parser makes of it.
parsed ::
    FilePath -> (Text -> Either Refusal a) -> ExceptT Failure IO (Text, a)
parsed file parse = ExceptT $ do
    contents <- try (ByteString.readFile file)
    pure $ do
        bytes <- first Unreadable contents
        text <- first (const (NotUtf8 file)) (decodeUtf8' bytes)
        (text,) <$> first (Refused file) (parse text)

{- | Only files their parsers accept reach d2: d2 inlines the file or URL an
@icon@ names into the SVG, which the user is shown and may commit.

ELK and no version comment: the same d2 draws the same bytes every time, so
a rerender changes the SVG only when the source changed.

A failure writes nothing.
-}
render :: FilePath -> IO (Either Failure ())
render dir = runExceptT $ do
    source <- ExceptT (readOlog dir)
    svg <-
        ExceptT
            (run "d2" ["--layout=elk", "--omit-version", "-", "-"] (d2Source source))
    let title = oneLine (ologTitle source.olog)
    drawn <- except (first (ToolFailed "d2") (picture title svg))
    _ <-
        ExceptT (run "rsvg-convert" ["--output", dir </> "olog.png"] (svgFile drawn))
    liftIO $ do
        write "olog.svg" (svgFile drawn)
        write "olog.html" (htmlPage drawn)
  where
    write name = ByteString.writeFile (dir </> name) . encodeUtf8

-- | A tool's output for this input, both through its pipes.
run :: FilePath -> [String] -> Text -> IO (Either Failure Text)
run tool args input = do
    (code, out, err) <- readProcessWithExitCode tool args (Text.unpack input)
    pure $ case code of
        ExitSuccess -> Right (Text.pack out)
        ExitFailure _ -> Left (ToolFailed (Text.pack tool) (Text.pack err))

{- | The whole D2 of an olog: the house style, its statements, its equations
below them. No box has the equations' key: a box key holds no @-@.
-}
d2Source :: Source -> Text
d2Source source =
    Text.unlines
        [ houseStyle
        , source.statements
        , "olog-equations: |||latex"
        , equationsText source.equations
        , "||| {near: bottom-center}"
        ]

-- | The approved look. A change here redraws every olog.
houseStyle :: Text
houseStyle =
    Text.unlines
        [ "vars: {"
        , "  d2-config: {"
        , "    theme-id: 0"
        , "    pad: " <> tshow pad
        , "    sketch: false"
        , "  }"
        , "}"
        , "direction: down"
        , "classes: {"
        , "  type: {"
        , "    shape: rectangle"
        , "    style: {"
        , "      fill: white"
        , "      stroke: black"
        , "      stroke-width: 1"
        , "      font-color: black"
        , "      font-size: 16"
        , "      border-radius: 0"
        , "      bold: false"
        , "    }"
        , "  }"
        , "  # a box defined as a pullback: compose as [type; pullback]"
        , "  pullback: {"
        , "    style.double-border: true"
        , "  }"
        , "  # \"an X or a Y\": compose as [type; union]"
        , "  union: {"
        , "    style.stroke-dash: 4"
        , "  }"
        , "  aspect: {"
        , "    style: {"
        , "      stroke: black"
        , "      stroke-width: 1"
        , "      font-color: black"
        , "      font-size: 14"
        , "      italic: true"
        , "    }"
        , "  }"
        , "  title: {"
        , "    shape: text"
        , "    style: {"
        , "      font-size: 20"
        , "      bold: false"
        , "    }"
        , "  }"
        , "}"
        ]
