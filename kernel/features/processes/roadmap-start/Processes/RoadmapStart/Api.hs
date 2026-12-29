{- | The door of starting a roadmap item: the steps that open its draft, whether
it may start, the merge of a start's heads into its branch, and what its agent
is told.
-}
module Processes.RoadmapStart.Api (
    module Processes.RoadmapStart.Logic.Base,
    module Processes.RoadmapStart.Logic.Draft,
    module Processes.RoadmapStart.Logic.Gate,
    module Processes.RoadmapStart.View.Github,
    module Processes.RoadmapStart.View.Words,
    module Processes.RoadmapStart.Workflows.Merging,
) where

import Processes.RoadmapStart.Logic.Base hiding (openNeeds)
import Processes.RoadmapStart.Logic.Draft
import Processes.RoadmapStart.Logic.Gate
import Processes.RoadmapStart.View.Github
import Processes.RoadmapStart.View.Words
import Processes.RoadmapStart.Workflows.Merging
