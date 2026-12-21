{- | The @olog@ command. Exit codes: 0 done (a check's findings only
report), 1 a file it cannot read, an olog it cannot parse or draw, or an
unpublished slug, 2 a usage error.
-}
module Main (main) where

import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Olog.Check (report)
import Olog.D2 (Refusal (..), header)
import Olog.Render (Failure (..), readOlog, render)
import Olog.Serve (
    Host,
    Port,
    defaultHost,
    defaultPort,
    hostText,
    parseHost,
    parsePort,
    serve,
 )
import Olog.Slug (Slug, parseSlug, slugText)
import Olog.Store (Missing (..), openStore, publish, save)
import Options.Applicative hiding (Failure, header)
import System.Exit (die, exitFailure)
import System.IO (
    BufferMode (LineBuffering),
    hSetBuffering,
    hSetEncoding,
    stderr,
    stdout,
    utf8,
 )

data Command
    = Header
    | Check FilePath
    | Render FilePath
    | Publish Slug FilePath
    | Serve Host Port
    | Save Slug FilePath

main :: IO ()
main = do
    -- Labels hold ✓ and →: UTF-8 whatever the caller's locale.
    hSetEncoding stdout utf8
    hSetEncoding stderr utf8
    customExecParser (prefs showHelpOnEmpty) cli >>= \case
        Header -> Text.putStr header
        Check file -> check file
        Render dir -> drawn dir
        Publish slug dir -> do
            drawn dir
            store <- openStore
            publish store slug dir >>= \case
                Left (Missing file) -> die ("olog: " <> file <> ": missing")
                Right () -> Text.putStrLn ("/olog/" <> slugText slug <> ".svg")
        Serve host port -> do
            store <- openStore
            -- A supervisor or a test reads the URL line as it comes.
            hSetBuffering stdout LineBuffering
            serve store host port $ \bound ->
                putStrLn
                    ("olog: serving http://" <> hostText host <> ":" <> show bound <> "/olog/")
        Save slug dir -> do
            store <- openStore
            save store slug dir >>= \case
                Left (Missing _) ->
                    die
                        ( "olog: "
                            <> Text.unpack (slugText slug)
                            <> " is not published: run olog publish first"
                        )
                Right () -> pure ()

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
                (Render <$> dirArgument)
            <> subcommand
                "publish"
                "Render DIR, then publish its olog.d2 and olog.svg as SLUG;\
                \ print the URL path"
                (Publish <$> slugArgument <*> dirArgument)
            <> subcommand
                "serve"
                "Serve the published ologs at /olog/"
                ( Serve
                    <$> option
                        (maybeReader parseHost)
                        ( long "host"
                            <> metavar "ADDR"
                            <> value defaultHost
                            <> showDefaultWith hostText
                            <> help "The IPv4 address to listen on"
                        )
                    <*> option
                        (maybeReader parsePort)
                        ( long "port"
                            <> metavar "PORT"
                            <> value defaultPort
                            <> help "The port, 0 for any free one; for tests"
                        )
                )
            <> subcommand
                "save"
                "Copy the olog published as SLUG into DIR, to commit it"
                (Save <$> slugArgument <*> dirArgument)
        )
  where
    subcommand name description parser =
        command name (info parser (progDesc description <> failureCode 2))
    dirArgument = strArgument (metavar "DIR")
    -- The rule is Slug's: a bad one is a usage error, exit 2.
    slugArgument =
        argument
            (maybeReader (parseSlug . Text.pack))
            ( metavar "SLUG"
                <> help "1-63 ASCII letters, digits, - _ ., alphanumeric ends"
            )

check :: FilePath -> IO ()
check file = readOlog file >>= either failed (Text.putStr . report)

-- | The olog in @dir@ drawn, or the command ends with exit 1.
drawn :: FilePath -> IO ()
drawn dir = render dir >>= either failed pure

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
