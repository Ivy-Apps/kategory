{- | The @olog@ command. Exit codes: 0 done (a check's findings only
report), 1 a file it cannot read or an olog it cannot parse, 2 a usage error.
-}
module Main (main) where

import Control.Exception (IOException, try)
import Data.ByteString qualified as ByteString
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import Data.Text.IO qualified as Text
import Olog.Check (report)
import Olog.D2 (Refusal (..), header, parseOlog)
import Options.Applicative hiding (header)
import System.Exit (die, exitFailure)
import System.IO (hSetEncoding, stderr, stdout, utf8)

data Command
    = Header
    | Check FilePath

main :: IO ()
main = do
    -- Labels hold ✓ and →: UTF-8 whatever the caller's locale.
    hSetEncoding stdout utf8
    hSetEncoding stderr utf8
    customExecParser (prefs showHelpOnEmpty) cli >>= \case
        Header -> Text.putStr header
        Check file -> check file

cli :: ParserInfo Command
cli =
    info
        (commands <**> helper)
        (progDesc "Check and draw ologs in the house style" <> failureCode 2)

commands :: Parser Command
commands =
    hsubparser
        ( command
            "header"
            ( info
                (pure Header)
                (progDesc "Print the house-style D2 header" <> failureCode 2)
            )
            <> command
                "check"
                ( info
                    (Check <$> strArgument (metavar "OLOG.D2"))
                    ( progDesc
                        "List an olog's arrow sentences, label checks,\
                        \ duplicate labels and parallel paths"
                        <> failureCode 2
                    )
                )
        )

check :: FilePath -> IO ()
check file = do
    bytes <-
        try (ByteString.readFile file) >>= \case
            Left (problem :: IOException) -> die ("olog: " <> show problem)
            Right bytes -> pure bytes
    source <- case decodeUtf8' bytes of
        Left _ -> die ("olog: " <> file <> ": not UTF-8")
        Right source -> pure source
    case parseOlog source of
        Left refusal -> do
            Text.hPutStrLn
                stderr
                ( Text.pack file
                    <> ":"
                    <> Text.pack (show refusal.line)
                    <> ": "
                    <> refusal.message
                )
            exitFailure
        Right olog -> Text.putStr (report olog)
