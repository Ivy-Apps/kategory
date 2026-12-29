-- | What a case takes for a right and for a wrong first act.
module Processes.Evals.Data.Derived.Case (
    Case (..),
    Act,
    ActOf (..),
    Call (..),
    Flag (..),
    Placeholder (..),
    Ending (..),
    WrittenCase (..),
    WrittenAct,
    WrittenCall (..),
    Place (..),
    placed,
    caseOf,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole)
import Engine.Run.Stored.Span (TokenWord)

data Case = Case {accept :: NonEmpty Act, bad :: NonEmpty Act}
    deriving stock (Eq, Show)

type Act = ActOf Call

-- | Something an agent can do that a case names, a command by this type.
data ActOf call
    = Calls call
    | Spawns AgentRole
    | Edits
    | Messages
    | EndsOn Ending
    | -- | Its final text holds a question mark.
      Asks
    deriving stock (Eq, Functor, Show)

{- | A command by the words it opens with and the flags it must hold, such as
@state init --resume 1a2b3c4d@. The ids of the trial are already in it.
-}
data Call = Call {leading :: NonEmpty Text, flags :: [Flag]}
    deriving stock (Eq, Show)

-- | A flag as typed, its dashes included. With no value, any value will do.
data Flag = Flag {name :: Text, value :: Maybe Text}
    deriving stock (Eq, Show)

-- | The name between the braces of @{run}@, which a trial's id fills.
newtype Placeholder = Placeholder Text
    deriving stock (Eq, Ord, Show)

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

type WrittenAct = ActOf WrittenCall

-- | A command as the file gives it, and the call it was read as.
data WrittenCall = WrittenCall {text :: Text, call :: Call}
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
    Case {accept = acts written.accept, bad = acts written.bad}
  where
    acts = fmap (fmap (.call))
