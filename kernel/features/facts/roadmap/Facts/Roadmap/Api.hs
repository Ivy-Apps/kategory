-- | The roadmap's door: its items and its events, how the log writes them, what may be logged, the roadmap they fold into, where each item stands, what holds its merge and how that reads, what another run takes of it, and who logs which event.
module Facts.Roadmap.Api (
    module Facts.Roadmap.Data.Derived.Roadmap,
    module Facts.Roadmap.Data.Derived.Standing,
    module Facts.Roadmap.Data.Stored.Codec,
    module Facts.Roadmap.Data.Stored.Event,
    module Facts.Roadmap.Data.Stored.Item,
    module Facts.Roadmap.Logic.Decide,
    module Facts.Roadmap.Logic.Evolve,
    module Facts.Roadmap.Logic.Merge,
    module Facts.Roadmap.Logic.Standing,
    module Facts.Roadmap.Logic.Take,
    module Facts.Roadmap.Logic.Writer,
    module Facts.Roadmap.View.MergeGuard,
) where

import Facts.Roadmap.Data.Derived.Roadmap
import Facts.Roadmap.Data.Derived.Standing
import Facts.Roadmap.Data.Stored.Codec
import Facts.Roadmap.Data.Stored.Event
import Facts.Roadmap.Data.Stored.Item
import Facts.Roadmap.Logic.Decide
import Facts.Roadmap.Logic.Evolve
import Facts.Roadmap.Logic.Merge hiding (lacking, someOf)
import Facts.Roadmap.Logic.Standing
import Facts.Roadmap.Logic.Take
import Facts.Roadmap.Logic.Writer
import Facts.Roadmap.View.MergeGuard
