{- | The @olog@ command. Exit codes: 0 done (a check's findings only
report), 1 a file it cannot read or an olog it cannot parse or draw, 2 a
usage error.
-}
module Main (main) where

import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Olog.Check (report)
import Olog.D2 (Refusal (..), header)
import Olog.Render (Failure (..), readOlog, render)
import Options.Applicative hiding (Failure, header)
import System.Exit (die, exitFailure)
import System.IO (hSetEncoding, stderr, stdout, utf8)

data Command
    = Header
    | Check FilePath
    | Render FilePath

main :: IO ()
main = do
    -- Labels hold ✓ and →: UTF-8 whatever the caller's locale.
    hSetEncoding stdout utf8
    hSetEncoding stderr utf8
    customExecParser (prefs showHelpOnEmpty) cli >>= \case
        Header -> Text.putStr header
        Check file -> check file
        Render dir -> render dir >>= either failed pure

cli :: ParserInfo Command
cli =
    info
        (commands <**> helper)
        (progDesc "Check and draw ologs in the house style" <> failureCode 2)

commands :: Parser Command
commands =
    hsubparser
        ( subcommand "header" "Print the house-style D2 header" (pure Header)
            <> subcommand
                "check"
                "List an olog's arrow sentences, label checks,\
                \ duplicate labels and parallel paths"
                (Check <$> strArgument (metavar "OLOG.D2"))
            <> subcommand
                "render"
                "Draw DIR/olog.d2 as DIR/olog.svg and DIR/olog.png"
                (Render <$> strArgument (metavar "DIR"))
        )
  where
    subcommand name description parser =
        command name (info parser (progDesc description <> failureCode 2))

check :: FilePath -> IO ()
check file = readOlog file >>= either failed (Text.putStr . report)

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
                <> Text.pack (show refusal.line)
                <> ": "
                <> refusal.message
            )
        exitFailure
    ToolFailed tool err ->
        die ("olog: " <> Text.unpack (tool <> " failed:\n" <> err))
