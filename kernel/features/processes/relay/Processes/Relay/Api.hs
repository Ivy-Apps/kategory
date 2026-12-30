{- | The relay of the product: it opens the next agent where the user sees it,
then ends the old one.
-}
module Processes.Relay.Api (
    module Processes.Relay.Data.Derived.Backend,
    module Processes.Relay.Data.Derived.Environment,
    module Processes.Relay.Logic.Carried,
    module Processes.Relay.Logic.Flags,
    module Processes.Relay.View.Backend,
) where

import Processes.Relay.Data.Derived.Backend
import Processes.Relay.Data.Derived.Environment
import Processes.Relay.Logic.Carried
import Processes.Relay.Logic.Flags
import Processes.Relay.View.Backend
