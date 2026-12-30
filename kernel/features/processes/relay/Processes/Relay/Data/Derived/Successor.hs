-- | What @state relay successor@ answers.
module Processes.Relay.Data.Derived.Successor (Successor (..), Asked (..)) where

import Data.Text (Text)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.StepArtifact (NonBlank)

data Successor = Successor {sessionName :: NonBlank, folder :: AbsPath}
    deriving stock (Eq, Show)

data Asked
    = -- | The launch is logged.
      Goes Successor
    | -- | In @state@'s own words, with the fix.
      Refuses Text
    | -- | It took too long, or its go cannot be read.
      NoAnswer
    deriving stock (Eq, Show)
