{- | The @olog@ command. Exit codes: 0 done (a check's findings only
report), 1 a file it cannot read or an olog it cannot parse or draw, 2 a
usage error.
-}
module Main (main) where

import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import GHC.IO.Encoding (setLocaleEncoding)
import Olog.Check (report)
import Olog.D2 (Refusal (..), tshow)
import Olog.Render (Failure (..), Source (..), readOlog, render)
import Options.Applicative hiding (Failure)
import System.Exit (die, exitFailure)
import System.IO (hSetEncoding, stderr, stdout, utf8)

data Command
    = Check FilePath
    | Render FilePath

main :: IO ()
main = do
    -- Labels hold → and λ: UTF-8 whatever the caller's locale, on the pipes
    -- to d2 and rsvg-convert too.
    setLocaleEncoding utf8
    hSetEncoding stdout utf8
    hSetEncoding stderr utf8
    customExecParser (prefs showHelpOnEmpty) cli >>= \case
        Check dir -> check dir
        Render dir -> render dir >>= either failed pure

cli :: ParserInfo Command
cli =
    info
        (commands <**> helper)
        (progDesc "Check and draw ologs in the house style" <> failureCode 2)

commands :: Parser Command
commands =
    hsubparser
        ( subcommand
            "check"
            "List the arrow sentences, label checks, duplicate labels\
            \ and parallel paths of DIR/olog.d2, and check that\
            \ DIR/equations.tex is safe to draw"
            (Check <$> strArgument (metavar "DIR"))
            <> subcommand
                "render"
                "Draw DIR/olog.d2 with the LaTeX of DIR/equations.tex\
                \ below it, as olog.svg, olog.png and olog.html in DIR"
                (Render <$> strArgument (metavar "DIR"))
        )
  where
    subcommand name description parser =
        command name (info parser (progDesc description <> failureCode 2))

check :: FilePath -> IO ()
check dir = readOlog dir >>= either failed (Text.putStr . report . (.olog))

-- | Exit 1, the failure on stderr: a refused line as @file:line: why@.
failed :: Failure -> IO a
failed = \case
    Unreadable problem -> die ("olog: " <> show problem)
    NotUtf8 file -> die ("olog: " <> file <> ": not UTF-8")
    Refused file refusal -> do
        Text.hPutStrLn
            stderr
            ( Text.pack file
                <> ":"
                <> tshow refusal.line
                <> ": "
                <> refusal.message
            )
        exitFailure
    ToolFailed tool err ->
        die ("olog: " <> Text.unpack (tool <> " failed:\n" <> err))
