-- | What the kernel changed to read a hand-back.
module Facts.Review.Data.Stored.Repair (
    Repair (..),
    RepairCase (..),
    repairCase,
    repairCaseText,
) where

import Data.Text (Text)

{- | What the kernel changed to read a finding, which the finding keeps:
unlike a 'BlockError', nothing is left unread. The run logs each
("Processes.Hooks.Data.Stored.Observation"'s @HandbackRepaired@).
-}
data Repair
    = -- | A finding's place that read only past its slips, the diff file's line numbers among them, as written.
      PlaceReread Text
    | -- | A finding's place whose lines did not read, as written: the finding takes the whole file.
      PlaceUnread Text
    | {- | An @Exposure:@ key whose word names no 'Exposure', as written: the
      finding reads as 'Unstated'.
      -}
      ExposureUnread Text
    | -- | A verifier's verdict line that read only once its syntax slips were repaired, as written.
      VerdictReread Text
    deriving stock (Eq, Show)

-- | A repair's case, its fields dropped.
data RepairCase
    = PlaceRereadCase
    | PlaceUnreadCase
    | ExposureUnreadCase
    | VerdictRereadCase
    deriving stock (Eq, Show, Enum, Bounded)

repairCase :: Repair -> RepairCase
repairCase = \case
    PlaceReread _ -> PlaceRereadCase
    PlaceUnread _ -> PlaceUnreadCase
    ExposureUnread _ -> ExposureUnreadCase
    VerdictReread _ -> VerdictRereadCase

-- | As the log spells it: a stable, low-cardinality code.
repairCaseText :: RepairCase -> Text
repairCaseText = \case
    PlaceRereadCase -> "place_reread"
    PlaceUnreadCase -> "place_unread"
    ExposureUnreadCase -> "exposure_unread"
    VerdictRereadCase -> "verdict_reread"
