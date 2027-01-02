{- | The relay of the product: it opens the next agent where the user sees it,
then ends the old one.
-}
module Processes.Relay.Api (
    module Processes.Relay.Data.Derived.Answer,
    module Processes.Relay.Data.Derived.Backend,
    module Processes.Relay.Data.Derived.Environment,
    module Processes.Relay.Data.Derived.Host,
    module Processes.Relay.Data.Derived.Limits,
    module Processes.Relay.Data.Derived.Process,
    module Processes.Relay.Data.Derived.Successor,
    module Processes.Relay.Data.Derived.Ticket,
    module Processes.Relay.Logic.Carried,
    module Processes.Relay.Logic.Flags,
    module Processes.Relay.Logic.Inside,
    module Processes.Relay.Logic.Launch,
    module Processes.Relay.Logic.Process,
    module Processes.Relay.Logic.Tab,
    module Processes.Relay.View.Backend,
    module Processes.Relay.View.Desktop,
    module Processes.Relay.View.Herdr,
    module Processes.Relay.View.Host,
    module Processes.Relay.View.Messages,
    module Processes.Relay.View.ProcessFacts,
    module Processes.Relay.View.Successor,
    module Processes.Relay.View.Ticket,
) where

import Processes.Relay.Data.Derived.Answer
import Processes.Relay.Data.Derived.Backend
import Processes.Relay.Data.Derived.Environment
import Processes.Relay.Data.Derived.Host
import Processes.Relay.Data.Derived.Limits
import Processes.Relay.Data.Derived.Process
import Processes.Relay.Data.Derived.Successor
import Processes.Relay.Data.Derived.Ticket
import Processes.Relay.Logic.Carried
import Processes.Relay.Logic.Flags
import Processes.Relay.Logic.Inside
import Processes.Relay.Logic.Launch
import Processes.Relay.Logic.Process
import Processes.Relay.Logic.Tab
import Processes.Relay.View.Backend (closed, commandOf, readBackend)
import Processes.Relay.View.Desktop
import Processes.Relay.View.Herdr
import Processes.Relay.View.Host
import Processes.Relay.View.Messages
import Processes.Relay.View.ProcessFacts
import Processes.Relay.View.Successor
import Processes.Relay.View.Ticket
