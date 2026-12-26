{- | An olog file read and drawn: @olog.svg@ and @olog.png@ beside its
@olog.d2@, made by the d2 and rsvg-convert on PATH.
-}
module Olog.Render (Failure (..), readOlog, render) where

import Control.Exception (IOException, try)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Bifunctor (first)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import Olog.D2 (Olog, Refusal, parseOlog)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

-- | Why an olog was not read, or drew nothing or only part.
data Failure
    = -- | The file could not be read, such as a missing one.
      Unreadable IOException
    | NotUtf8 FilePath
    | -- | The file is not an olog: 'parseOlog' refused this line.
      Refused FilePath Refusal
    | -- | A tool exited non-zero: its name and its stderr.
      ToolFailed Text Text
    deriving stock (Eq, Show)

-- | The olog in a file, parsed.
readOlog :: FilePath -> IO (Either Failure Olog)
readOlog file = do
    contents <- try (ByteString.readFile file)
    pure $ do
        bytes <- first Unreadable contents
        source <- first (const (NotUtf8 file)) (decodeUtf8' bytes)
        first (Refused file) (parseOlog source)

{- | Only an olog 'parseOlog' accepts reaches d2: d2 inlines the file or URL
an @icon@ names into the SVG, which the user is shown and may commit.

ELK and no version comment: the same d2 draws the same bytes every time, so
a rerender changes the SVG only when the source changed.
-}
render :: FilePath -> IO (Either Failure ())
render dir = runExceptT $ do
    _ <- ExceptT (readOlog source)
    ExceptT (run "d2" ["--layout=elk", "--omit-version", source, svg])
    ExceptT (run "rsvg-convert" ["--output", png, svg])
  where
    source = dir </> "olog.d2"
    svg = dir </> "olog.svg"
    png = dir </> "olog.png"

-- | A tool run to its end, its output dropped unless it fails.
run :: FilePath -> [String] -> IO (Either Failure ())
run tool args = do
    (code, _, err) <- readProcessWithExitCode tool args ""
    pure $ case code of
        ExitSuccess -> Right ()
        ExitFailure _ -> Left (ToolFailed (Text.pack tool) (Text.pack err))
