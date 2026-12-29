-- | Why a handover is refused, with its fix.
module Processes.Handover.View.Refusal (
    unreviewed,
    stillAtWork,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Shared.Console (Exit (..), Failure (..))
import Shared.FixLine (commented)

{- | A context handover refused until its caller saw the index its successor
loads, shown above the fix: exit 2. The fix is its own command line, with
@--reviewed@. The first line says the run is not handed over yet: the index
holds a @handover <ref>@ line, which a lead that read no further took for
the handover itself.
-}
unreviewed :: Text -> Text -> Failure
unreviewed index fix =
    Showing
        { exit = BadInput
        , what =
            "not handed over yet: review the index below, which your successor loads, then run the fix line, with --reviewed"
        , why =
            "promote what it must read and demote what went stale, with state retier <seq> --tier <tier>, then hand over"
        , shown = index
        , fixes = pure fix
        }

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
