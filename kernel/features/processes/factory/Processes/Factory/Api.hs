{- | The factory of the product: a tab of the terminal app per served folder,
each with a server the user reaches from the phone.
-}
module Processes.Factory.Api (
    module Processes.Factory.Data.Derived.Found,
    module Processes.Factory.Data.Derived.Request,
    module Processes.Factory.Data.Derived.Served,
    module Processes.Factory.Data.Derived.Setup,
    module Processes.Factory.Logic.End,
    module Processes.Factory.Logic.Find,
    module Processes.Factory.Logic.Saved,
    module Processes.Factory.View.Command,
    module Processes.Factory.View.Herdr,
    module Processes.Factory.View.Machine,
    module Processes.Factory.View.NixProfile,
    module Processes.Factory.View.Report,
    module Processes.Factory.View.Setup,
) where

import Processes.Factory.Data.Derived.Found
import Processes.Factory.Data.Derived.Request
import Processes.Factory.Data.Derived.Served
import Processes.Factory.Data.Derived.Setup
import Processes.Factory.Logic.End
import Processes.Factory.Logic.Find
import Processes.Factory.Logic.Saved
import Processes.Factory.View.Command
import Processes.Factory.View.Herdr
import Processes.Factory.View.Machine
import Processes.Factory.View.NixProfile
import Processes.Factory.View.Report
import Processes.Factory.View.Setup
