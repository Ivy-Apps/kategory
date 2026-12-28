-- | What a case takes for a right and for a wrong first act.
module Processes.Evals.Data.Derived.Case (
    Case (..),
    Act (..),
    Call (..),
    Flag (..),
    Ending (..),
    WrittenCase (..),
    WrittenAct (..),
    Place (..),
    placed,
    caseOf,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Engine.Graph.Flow (AgentRole)
import Engine.Run.Stored.Span (TokenWord)

data Case = Case {accept :: NonEmpty Act, bad :: NonEmpty Act}
    deriving stock (Eq, Show)

-- | Something an agent can do that a case names.
data Act
    = Calls Call
    | Spawns AgentRole
    | Edits
    | Messages
    | EndsOn Ending
    | -- | Its final text holds a question mark.
      Asks
    deriving stock (Eq, Show)

{- | A command by the words it opens with and the flags it must hold, such as
@state init --resume 1a2b3c4d@. The ids of the trial are already in it.
-}
data Call = Call {leading :: NonEmpty Text, flags :: [Flag]}
    deriving stock (Eq, Show)

-- | A flag as typed, its dashes included. With no value, any value will do.
data Flag = Flag {name :: Text, value :: Maybe Text}
    deriving stock (Eq, Show)

-- | What the final text is.
data Ending
    = -- | Any text that is not blank.
      AnyText
    | -- | A hand-back whose line 1 opens with this word.
      HandsBack TokenWord
    deriving stock (Eq, Show)

-- | A case as its file lists it.
data WrittenCase = WrittenCase
    { accept :: NonEmpty WrittenAct
    , bad :: NonEmpty WrittenAct
    }
    deriving stock (Eq, Show)

data WrittenAct = WrittenAct
    { act :: Act
    , text :: Text
    -- ^ What the file gives the act: a command, a role or a word. Empty for a flag.
    }
    deriving stock (Eq, Show)

-- | Where a case's file lists an act: under which key, and how many acts are before it there.
data Place = InAccept Int | InBad Int
    deriving stock (Eq, Show)

-- | Each act of one list of the file, with its place there.
placed :: (Int -> Place) -> NonEmpty act -> NonEmpty (Place, act)
placed placeAt = NonEmpty.zip (placeAt <$> 0 :| [1 ..])

-- | What the grader needs of it.
caseOf :: WrittenCase -> Case
caseOf written =
    Case {accept = (.act) <$> written.accept, bad = (.act) <$> written.bad}
