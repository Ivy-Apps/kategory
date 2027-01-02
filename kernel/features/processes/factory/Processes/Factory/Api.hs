{- | The factory of the product: a tab of the terminal app per served folder,
each with a server the user reaches from the phone.
-}
module Processes.Factory.Api (
    module Processes.Factory.Data.Derived.Found,
    module Processes.Factory.Data.Derived.Request,
    module Processes.Factory.Data.Derived.Served,
    module Processes.Factory.Logic.End,
    module Processes.Factory.Logic.Find,
    module Processes.Factory.Logic.Saved,
) where

import Processes.Factory.Data.Derived.Found
import Processes.Factory.Data.Derived.Request
import Processes.Factory.Data.Derived.Served
import Processes.Factory.Logic.End
import Processes.Factory.Logic.Find
import Processes.Factory.Logic.Saved
