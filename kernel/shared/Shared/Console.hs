{-# LANGUAGE PatternSynonyms #-}

{- | What every command line of the kernel shares: how its argv is parsed, and
the failure and the exit code it ends with.
-}
module Shared.Console (
    Failure (.., Failure),
    Exit (..),
    refused,
    choose,
    Usage (..),
    runCli,
    cliPrefs,
    optparseText,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Options.Applicative (ParserInfo)
import Options.Applicative qualified as Optparse

{- | Why a command did nothing, as @state <sub>: what - why@ and a @fix:@
line naming the command to run instead.
-}

{- | A failure, and the commands that fix it: each one shell line that runs
as written, the likeliest first, a choice between them in its @# when@
comment.
-}
data Failure = Showing
    { exit :: Exit
    , what :: Text
    , why :: Text
    , shown :: Text
    -- ^ What the agent reads before it runs a fix, printed between the why and the fixes: none on most.
    , fixes :: NonEmpty Text
    }
    deriving stock (Eq, Show)

{- | A failure that shows nothing before its fixes, as nearly all do. No
COMPLETE pragma: a match on it drops what a 'Showing' shows, so match
'Showing'.
-}
pattern Failure :: Exit -> Text -> Text -> NonEmpty Text -> Failure
pattern Failure exit what why fixes <- Showing exit what why _ fixes
    where
        Failure exit what why fixes = Showing exit what why "" fixes

-- | A 'BadInput' with one fix: what, why, then the fix.
refused :: Text -> Text -> Text -> Failure
refused what why fix = Failure BadInput what why (pure fix)

-- | A 'BadInput' whose fixes the reader picks from.
choose :: Text -> Text -> NonEmpty Text -> Failure
choose = Failure BadInput

{- | Exit 2 for bad usage, a bad log line or a refused event; exit 1 for git
or disk; for @state show <run:seq>@, exit 3 for a file whose bytes were not
stored and exit 4 when there is no such line (#552's Appendix B E). Chief's
brief check exits 4 for a line that is no artifact too.
-}
data Exit = BadInput | Outage | NotStored | NotAnArtifact
    deriving stock (Eq, Show)

{- | Help asked for, or argv the grammar rejects: optparse's verdict. Its
exit code tells the two apart, so the shell, which owns exit codes, renders it.
-}
newtype Usage = Usage (Optparse.ParserFailure Optparse.ParserHelp)

{- | optparse's own parse: a misuse prints its error, then the help of the
command it reached, so @state record nope@ lists every event. The completion
it answers is refused: this CLI offers none, and only a shell asks for it.
-}
runCli :: ParserInfo a -> [Text] -> Either Usage a
runCli pinfo argv = case Optparse.execParserPure cliPrefs pinfo (map Text.unpack argv) of
    Optparse.Success parsed -> Right parsed
    Optparse.Failure failure -> Left (Usage failure)
    Optparse.CompletionInvoked _ ->
        Left
            ( Usage
                ( Optparse.parserFailure
                    cliPrefs
                    pinfo
                    (Optparse.ErrorMsg "shell completion is not offered")
                    []
                )
            )

{- | No backtracking: a surplus argument fails in the subcommand it follows,
so its help, not the top-level one, follows the error.
-}
cliPrefs :: Optparse.ParserPrefs
cliPrefs = Optparse.prefs (Optparse.showHelpOnError <> Optparse.noBacktrack)

-- | optparse's text, less the trailing spaces it leaves where it wraps a usage line.
optparseText :: String -> Text
optparseText = Text.unlines . map Text.stripEnd . Text.lines . Text.pack
