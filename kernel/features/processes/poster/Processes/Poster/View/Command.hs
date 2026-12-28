{- | The @poster@ command line: @post@ a review's post plan on a pull
request, or say whether one is @posted@. Pure: the grammar, and the text a
stop is told with.
-}
module Processes.Poster.View.Command (
    PosterCommand (..),
    PostArgs (..),
    parsePoster,
    stoppedText,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Options.Applicative ((<**>))
import Options.Applicative qualified as Optparse
import Processes.Poster.Logic.Ledger (PrNumber, parsePrNumber)
import Processes.Poster.Logic.Wait (
    Deadline (..),
    Reason (..),
    maxServerWait,
    maxTries,
 )
import Processes.Poster.Workflows.Step (Stopped (..))
import Shared.Console (Usage, runCli)
import Shared.Github.Rest (RestResponse (..))
import Shared.Stored.HttpStatus (HttpStatus (statusCode))
import Shared.Stored.StepArtifact (Sha, parseSha)
import Shared.Stored.Words (tshow)

data PosterCommand
    = Post PostArgs
    | -- | Whether one round's complete review of the head is on the pull request.
      AskPosted PrNumber Sha
    deriving stock (Eq, Show)

data PostArgs = PostArgs
    { pr :: PrNumber
    , report :: FilePath
    -- ^ The post plan, JSON. Its head is the commit every part posts on.
    , deadline :: Deadline
    }
    deriving stock (Eq, Show)

parsePoster :: [Text] -> Either Usage PosterCommand
parsePoster = runCli posterInfo

posterInfo :: Optparse.ParserInfo PosterCommand
posterInfo =
    Optparse.info
        (Optparse.hsubparser (postCommand <> postedCommand) <**> Optparse.helper)
        ( Optparse.progDesc
            "Post a review on the pull request GH_REPO (OWNER/REPO) and --pr name.\
            \ Exit 0 done, 1 gave up or GitHub failed (a rerun resumes), 2 bad usage or plan."
        )
  where
    postCommand =
        Optparse.command
            "post"
            ( Optparse.info
                (Post <$> postArgs)
                ( Optparse.progDesc
                    "Post the plan's parts that are not on the pull request yet, each once,\
                    \ on the head the plan reviewed."
                )
            )
    postedCommand =
        Optparse.command
            "posted"
            ( Optparse.info
                (AskPosted <$> prOption <*> shaOption)
                ( Optparse.progDesc
                    "Print true when one round's complete review of the head is posted, else false."
                )
            )

postArgs :: Optparse.Parser PostArgs
postArgs =
    PostArgs
        <$> prOption
        <*> Optparse.strOption
            ( Optparse.long "report"
                <> Optparse.metavar "FILE"
                <> Optparse.help "The post plan (v3 JSON)."
            )
        <*> Optparse.option
            (Optparse.maybeReader (fmap Deadline . iso8601ParseM))
            ( Optparse.long "deadline"
                <> Optparse.metavar "TIME"
                <> Optparse.help
                    "When the job ends, an RFC 3339 UTC instant in its Z form only,\
                    \ as 2026-12-15T10:40:00Z. No wait ends later than a minute before it."
            )

prOption :: Optparse.Parser PrNumber
prOption =
    Optparse.option
        (Optparse.maybeReader (parsePrNumber . Text.pack))
        ( Optparse.long "pr"
            <> Optparse.metavar "N"
            <> Optparse.help "The pull request's number."
        )

shaOption :: Optparse.Parser Sha
shaOption =
    Optparse.option
        (Optparse.maybeReader (parseSha . Text.pack))
        ( Optparse.long "sha"
            <> Optparse.metavar "SHA"
            <> Optparse.help "The reviewed head commit, full and lowercase."
        )

-- | Why the poster stopped short, a line.
stoppedText :: Stopped -> Text
stoppedText = \case
    WaitedOut reason -> waitedText "a write" reason
    Unlisted why reason -> why <> "; " <> waitedText "a list" reason
    Refused response ->
        "GitHub refused a write: HTTP "
            <> tshow response.status.statusCode
            <> ": "
            <> decodeUtf8Lenient response.body

-- | Why the poster stopped waiting to try this request again.
waitedText :: Text -> Reason -> Text
waitedText request = \case
    OutOfTries -> request <> " failed " <> tshow maxTries <> " times in a row"
    ServerWaitTooLong wait ->
        "GitHub asked to wait "
            <> tshow wait
            <> ", over the "
            <> tshow maxServerWait
            <> " the poster waits"
    PastDeadline wait -> "a wait of " <> tshow wait <> " would end past the deadline"
