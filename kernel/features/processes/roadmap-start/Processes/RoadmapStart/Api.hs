-- | The door of starting a roadmap item: the heads that a start merges into the item's branch, whether it may start, and what its agent is told.
module Processes.RoadmapStart.Api (
    module Processes.RoadmapStart.Logic.Base,
    module Processes.RoadmapStart.Logic.Gate,
    module Processes.RoadmapStart.View.Words,
) where

import Processes.RoadmapStart.Logic.Base hiding (openNeeds)
import Processes.RoadmapStart.Logic.Gate
import Processes.RoadmapStart.View.Words
