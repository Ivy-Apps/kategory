{- | An olog's drawings: @olog.svg@ and @olog.png@ beside its @olog.d2@, made
by the d2 and rsvg-convert on PATH.
-}
module Olog.Render (Failure (..), render) where

import Data.Text (Text)
import Data.Text qualified as Text
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Files (fileExist)
import System.Process (readProcessWithExitCode)

-- | Why 'render' drew nothing, or only part.
data Failure
    = -- | The dir holds no @olog.d2@.
      NoSource FilePath
    | -- | A tool exited non-zero: its name and its stderr.
      ToolFailed Text Text
    deriving stock (Eq, Show)

{- | ELK and no version comment: the same d2 draws the same bytes every
time, so a republish changes the SVG only when the source changed.
-}
render :: FilePath -> IO (Either Failure ())
render dir =
    fileExist source >>= \case
        False -> pure (Left (NoSource source))
        True ->
            run "d2" ["--layout=elk", "--omit-version", source, svg] >>= \case
                Left failure -> pure (Left failure)
                Right () -> run "rsvg-convert" ["--output", dir </> "olog.png", svg]
  where
    source = dir </> "olog.d2"
    svg = dir </> "olog.svg"

-- | A tool run to its end, its output dropped unless it fails.
run :: FilePath -> [String] -> IO (Either Failure ())
run tool args = do
    (code, _, err) <- readProcessWithExitCode tool args ""
    pure $ case code of
        ExitSuccess -> Right ()
        ExitFailure _ -> Left (ToolFailed (Text.pack tool) (Text.pack err))
