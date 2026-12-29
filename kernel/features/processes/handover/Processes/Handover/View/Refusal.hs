-- | Why a handover is refused, with its fix.
module Processes.Handover.View.Refusal (
    stillAtWork,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Shared.Console (Exit (..), Failure (..))
import Shared.FixLine (commented)

-- | A context handover refused while agents are at work, why so, the @state next@ its fix runs first, then these.
stillAtWork :: Text -> Text -> [Text] -> Failure
stillAtWork why prose more =
    Showing
        { exit = BadInput
        , what = "agents are at work"
        , why = why
        , shown = ""
        , fixes = ("state next" `commented` prose) :| more
        }
