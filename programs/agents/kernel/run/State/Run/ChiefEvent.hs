{- | What chief's own run logs of its inbox: which items a wake printed, and
how chief acted on them. An item is its key and the words that key hashes, so
what an item is may change with no change to the log. When and by which session a line was
written is its envelope's.

The fold takes each as a no-op ("State.Run.Fold"): what is open is derived
from the log. Its names are short, so import it qualified.
-}
module State.Run.ChiefEvent (
    ChiefEvent (..),
    chiefEventType,
    Shown (..),
    ItemKey (..),
    Handle (..),
    Act (..),
    ActCase (..),
    actCase,
    actCaseText,
    Settling (..),
    settles,
    claimFor,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time (NominalDiffTime)
import State.Run.Id (Digest, RunId)
import State.Step.Artifact (NonBlank, Url)

data ChiefEvent
    = -- | A wake printed these items: it settles none of them.
      ItemsShown (NonEmpty Shown)
    | -- | Chief acted on these items.
      Acted Act (NonEmpty ItemKey)
    deriving stock (Eq, Show)

{- | An event's type, as the log and @state sql@'s @events.type@ spell it:
@acted@ alone is a review's reply ('State.Run.Event.ActedOn').
-}
chiefEventType :: ChiefEvent -> Text
chiefEventType = \case
    ItemsShown _ -> "items_shown"
    Acted _ _ -> "chief_acted"

{- | A printed item, the words its key hashes, which tell what it was, and the root
run and the PR it is about, if any: a red main branch is about neither. The key is
stored too, as an act names its items by it and SQL cannot hash.
-}
data Shown = Shown
    { item :: ItemKey
    , about :: [Text]
    , run :: Maybe RunId
    , pr :: Maybe Url
    }
    deriving stock (Eq, Show)

-- | An inbox item's identity: the digest of what makes it the same item.
newtype ItemKey = ItemKey Digest
    deriving stock (Eq, Ord, Show)

-- | What chief types to name an item: the start of its key is enough.
newtype Handle = Handle NonBlank
    deriving stock (Eq, Show)

-- | What chief did about an item.
data Act
    = -- | It passed on the answer to a question.
      Answered
    | -- | It merged the PR.
      Merged
    | -- | It archived the agent.
      Archived
    | -- | It showed the item to the user, who needs no reminder.
      Seen
    | -- | It sent the agent a message, which may not have arrived.
      Told
    | -- | It started a new session for a dead agent, which may never bind.
      Revived
    | -- | It started a round on the PR, whose run may never start.
      RoundStarted
    | -- | It works on the item now.
      Taken
    deriving stock (Eq, Show)

-- | An act without its data: the log's @act@.
data ActCase
    = AnsweredCase
    | MergedCase
    | ArchivedCase
    | SeenCase
    | ToldCase
    | RevivedCase
    | RoundStartedCase
    | TakenCase
    deriving stock (Bounded, Enum, Eq, Show)

actCase :: Act -> ActCase
actCase = \case
    Answered -> AnsweredCase
    Merged -> MergedCase
    Archived -> ArchivedCase
    Seen -> SeenCase
    Told -> ToldCase
    Revived -> RevivedCase
    RoundStarted -> RoundStartedCase
    Taken -> TakenCase

actCaseText :: ActCase -> Text
actCaseText = \case
    AnsweredCase -> "answered"
    MergedCase -> "merged"
    ArchivedCase -> "archived"
    SeenCase -> "seen"
    ToldCase -> "told"
    RevivedCase -> "revived"
    RoundStartedCase -> "round_started"
    TakenCase -> "taken"

-- | How long an act hides its item, from the time it was logged.
data Settling
    = ForGood
    | -- | From every session: the item shows again if its cause still holds then.
      HidesFor NominalDiffTime
    | -- | A claim, held by the session that logged it: no other session's items are hidden.
      ClaimsFor NominalDiffTime
    deriving stock (Eq, Show)

settles :: Act -> Settling
settles = \case
    Answered -> ForGood
    Merged -> ForGood
    Archived -> ForGood
    Seen -> ForGood
    Told -> HidesFor (minutes 15)
    Revived -> HidesFor (minutes 15)
    RoundStarted -> HidesFor (minutes 15)
    Taken -> ClaimsFor claimFor
  where
    minutes = (* 60)

-- | How long a session holds an item it took.
claimFor :: NominalDiffTime
claimFor = 30 * 60
