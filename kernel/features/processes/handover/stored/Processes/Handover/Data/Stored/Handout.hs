{- | What a takeover logs of the handover pages it hands a new session:
@state init@, @state next@ and @state await@ write these. The fold takes each as a
no-op ("Run.Fold"), in any run state: the pages out are counted from the log's
kept lines.
-}
module Processes.Handover.Data.Stored.Handout (
    Handout (..),
    handoutType,
) where

import Data.Text (Text)

data Handout
    = -- | A new session took the run over.
      TakenOver
    | -- | A page went out to the session.
      PageOut
    | -- | A page the session asked for was refused.
      PageRefused
    | -- | The last page went out: nothing more is due for its session.
      LastPageOut
    deriving stock (Bounded, Enum, Eq, Show)

-- | The event type of each, as the log and SQL spell it.
handoutType :: Handout -> Text
handoutType = \case
    TakenOver -> "taken_over"
    PageOut -> "page_out"
    PageRefused -> "page_refused"
    LastPageOut -> "last_page_out"
