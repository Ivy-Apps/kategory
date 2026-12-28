-- | The @agent-context@ command. Exit code 2 is a usage error.
module Main (main) where

import Control.Monad (join)
import Options.Applicative

main :: IO ()
main = join (customExecParser (prefs showHelpOnEmpty) cli)

cli :: ParserInfo (IO ())
cli =
    info
        (commands <**> helper)
        ( progDesc "Fingerprint and compare the texts each agent receives"
            <> failureCode 2
        )

commands :: Parser (IO ())
commands = hsubparser mempty
