-- | What @state relay successor@ answers.
module Processes.Relay.Data.Derived.Successor (Successor (..), Asked (..)) where

import Data.List.NonEmpty (NonEmpty)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.StepArtifact (NonBlank)

data Successor = Successor {sessionName :: NonBlank, folder :: AbsPath}
    deriving stock (Eq, Show)

data Asked
    = -- | The launch is logged.
      Goes Successor
    | -- | In @state@'s own words, line by line, with the fix.
      Refuses (NonEmpty NonBlank)
    | -- | It took too long, its go cannot be read, or it refused without a word.
      NoAnswer
    deriving stock (Eq, Show)
