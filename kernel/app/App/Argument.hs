-- | Arguments as typed, parsed or refused as a usage failure.
module App.Argument (
    usage,
    parsedOr,
    named,
    runId,
) where

import Data.Text (Text)
import Shared.Console (Exit (BadInput), Failure (..))
import Shared.Stored.Id (RunId, parseRunId)

runId :: Text -> Either Failure RunId
runId = named "run id" parseRunId

named :: Text -> (Text -> Maybe a) -> Text -> Either Failure a
named what parse raw =
    parsedOr
        ("no " <> what <> " " <> raw)
        ("see the " <> what <> "s state help lists")
        (parse raw)

-- | A parse's value, else the usage failure: what is wrong, and why.
parsedOr :: Text -> Text -> Maybe a -> Either Failure a
parsedOr what why = maybe (Left (usage what why)) Right

-- | The usage failure, with @state help@ as the fix.
usage :: Text -> Text -> Failure
usage what why = Failure BadInput what why (pure "state help")
