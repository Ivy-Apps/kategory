-- | What a case takes for a right and for a wrong first act.
module Processes.Evals.Data.Derived.Case (
    Case (..),
    Act (..),
    Call (..),
    Flag (..),
    Ending (..),
) where

import Data.List.NonEmpty (NonEmpty)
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
