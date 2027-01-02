{- | What chief's own run logs of its inbox and of what it did: which items a
wake printed, how chief marked them, and each deed it did for the user. An item
is its key and the words that key hashes, so what an item is may change with no
change to the log. When and by which session a line was written is its
envelope's.

The fold takes each as a no-op ("Run.Fold"): what is open is derived
from the log. A deed describes what was done, and no code decides by it but to
hide an item or to skip a repeat: an answer's authority is the run that asked.
Its names are short, so import it qualified.
-}
module Processes.Chief.Data.Stored.Event (
    ChiefEvent (..),
    chiefEventType,
    Shown (..),
    ItemKey (..),
    Handle (..),
    Act (..),
    actItems,
    Mark (..),
    Deed (..),
    MergeFacts (..),
    MergeRecord (..),
    MergeAuthority (..),
    MergedAs (..),
    MergeMode (..),
    AnswerGiven (..),
    AnswerBy (..),
    Receiver (..),
    Recipient (..),
    Address (..),
    ActCase (..),
    actCase,
    actCaseText,
    markText,
    Settling (..),
    settles,
    claimFor,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time (NominalDiffTime)
import Numeric.Natural (Natural)
import Shared.Stored.Id (Digest, EventRef, RunId, SessionId)
import Shared.Stored.ItemId (ItemId)
import Shared.Stored.PlanFile (PlanFile (..))
import Shared.Stored.QId (QId)
import Shared.Stored.Reply (Reply)
import Shared.Stored.StepArtifact (NonBlank, Sha, Url)
import Shared.Stored.Text (OneLine, Verbatim)

data ChiefEvent
    = -- | A wake printed these items: it settles none of them.
      ItemsShown (NonEmpty Shown)
    | Acted Act
    deriving stock (Eq, Show)

{- | An event's type, as the log and @state sql@'s @events.type@ spell it:
@acted@ alone is a review's reply
('Facts.Workgraph.Data.Stored.Event.ActedOn').
-}
chiefEventType :: ChiefEvent -> Text
chiefEventType = \case
    ItemsShown _ -> "items_shown"
    Acted _ -> "chief_acted"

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

data Act
    = -- | Chief's own note on these items.
      Marked Mark (NonEmpty ItemKey)
    | -- | What chief did for the user, and the items it settles, if any.
      Did Deed [ItemKey]
    deriving stock (Eq, Show)

actItems :: Act -> [ItemKey]
actItems = \case
    Marked _ items -> toList items
    Did _ items -> items

data Mark
    = -- | It showed the item to the user, who needs no reminder.
      Seen
    | -- | It works on the item now.
      Taken
    | -- | It started a round on the PR, whose run may never start. The round itself is a @launched@ line.
      RoundStarted
    deriving stock (Bounded, Enum, Eq, Show)

data Deed
    = -- | It passed on or gave the answer to a question.
      Answered AnswerGiven
    | -- | It sent a message, which may not have arrived.
      Told Receiver Verbatim
    | {- | It merged the PR, whose head this was: never the commit the merge made
      on main, GitHub's @merge_commit_sha@.
      -}
      Merged Url Sha MergeFacts
    | -- | It archived the agent: the run, and the session it ended.
      Archived RunId SessionId
    | -- | It started this new session for a dead agent's run, which may never bind.
      Revived RunId SessionId
    | IssueClosed Url
    deriving stock (Eq, Show)

-- | What the log holds of why a merge was right.
data MergeFacts
    = -- | A line from before merges told more.
      NotRecorded
    | Recorded MergeRecord
    deriving stock (Eq, Show)

data MergeRecord = MergeRecord
    { authority :: MergeAuthority
    , mergedAs :: MergedAs
    , mode :: MergeMode
    }
    deriving stock (Eq, Show)

-- | What allowed the merge.
data MergeAuthority
    = -- | The approver approved this head. Main may have been taken in since.
      ApprovedAt Sha
    | -- | No approver is set up, so nobody approved it: GitHub's own rules let it in.
      GitHubDecided
    deriving stock (Eq, Show)

data MergedAs = OutsideRoadmap | AsItem ItemId
    deriving stock (Eq, Show)

-- | Who decided the merge.
data MergeMode
    = WithUser
    | -- | Chief, by the autonomous line in force: its number in chief's run.
      Autonomous Natural
    deriving stock (Eq, Show)

-- | An answer as chief gave it, to read later: the one that counts is at its line.
data AnswerGiven = AnswerGiven
    { qid :: QId
    , question :: OneLine
    , reply :: Reply
    , line :: EventRef
    -- ^ In the root run that took the answer: not the asker's when a child asked.
    , by :: AnswerBy
    }
    deriving stock (Eq, Show)

data AnswerBy
    = UsersWords
    | ChiefsProof
    | -- | A permission of the user's that covers this plan.
      PlanPermission PlanFile
    deriving stock (Eq, Show)

-- | Whom a message went to.
data Receiver
    = -- | The session that leads this run, where it took messages then.
      LeadOf RunId Address
    | -- | The @to@ of a send no command made.
      SentTo Recipient
    deriving stock (Eq, Show)

-- | What a send names in its @to@: an address, or a name.
newtype Recipient = Recipient {recipientText :: Text}
    deriving stock (Eq, Show)

-- | Where a session takes messages.
newtype Address = Address {addressText :: Text}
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
    | IssueClosedCase
    deriving stock (Bounded, Enum, Eq, Show)

actCase :: Act -> ActCase
actCase = \case
    Marked mark _ -> markCase mark
    Did deed _ -> case deed of
        Answered _ -> AnsweredCase
        Told _ _ -> ToldCase
        Merged {} -> MergedCase
        Archived _ _ -> ArchivedCase
        Revived _ _ -> RevivedCase
        IssueClosed _ -> IssueClosedCase

markCase :: Mark -> ActCase
markCase = \case
    Seen -> SeenCase
    Taken -> TakenCase
    RoundStarted -> RoundStartedCase

markText :: Mark -> Text
markText = actCaseText . markCase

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
    IssueClosedCase -> "issue_closed"

-- | How long an act hides its items, from the time it was logged.
data Settling
    = ForGood
    | -- | From every session: the item shows again if its cause still holds then.
      HidesFor NominalDiffTime
    | -- | A claim, held by the session that logged it: no other session's items are hidden.
      ClaimsFor NominalDiffTime
    deriving stock (Eq, Show)

settles :: Act -> Settling
settles act = case actCase act of
    AnsweredCase -> ForGood
    MergedCase -> ForGood
    ArchivedCase -> ForGood
    SeenCase -> ForGood
    IssueClosedCase -> ForGood
    ToldCase -> HidesFor (minutes 15)
    RevivedCase -> HidesFor (minutes 15)
    RoundStartedCase -> HidesFor (minutes 15)
    TakenCase -> ClaimsFor claimFor
  where
    minutes = (* 60)

-- | How long a session holds an item it took.
claimFor :: NominalDiffTime
claimFor = 30 * 60
