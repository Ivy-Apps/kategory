-- | The lead skills by name, what the words typed after one ask, and the prompt that resumes a run with one.
module Processes.Hooks.Logic.LeadSkill (
    typedOf,
    leadSkill,
    leadSkillName,
    flowSkill,
    resumePrompt,
) where

import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Hooks.Data.Derived.Job (LeadSkill (..), Typed (..))
import Shared.Stored.FlowName (LedFlow (..))
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.Text (parseVerbatim)

{- | What these typed words ask; 'Nothing' for blank ones. Any words led by
@resume@ are a take-over: the skill reads its run id, not the kernel.
-}
typedOf :: Text -> Maybe Typed
typedOf args = case Text.words args of
    "resume" : _ -> Just Resume
    _ -> Goal <$> parseVerbatim args

-- | The lead skill a name names; 'Nothing' for any other skill.
leadSkill :: Text -> Maybe LeadSkill
leadSkill name = find ((== name) . leadSkillName) [minBound ..]

leadSkillName :: LeadSkill -> Text
leadSkillName = \case
    EngineerSkill -> "engineer"
    TenXSkill -> "10x-engineer"
    ArchitectSkill -> "architect"
    UpgraderSkill -> "upgrader"
    ChiefSkill -> "chief"

-- | The lead skill a led flow's run begins under: a fresh session resumes the run with it.
flowSkill :: LedFlow -> LeadSkill
flowSkill = \case
    Engineer -> EngineerSkill
    TenX -> TenXSkill
    Architect -> ArchitectSkill
    Upgrader -> UpgraderSkill
    Fleet -> ChiefSkill

-- | The prompt a fresh session takes the run on with, @/engineer resume <run>@: 'typedOf' reads its words as 'Resume'.
resumePrompt :: LedFlow -> RunId -> Text
resumePrompt flow run = "/" <> leadSkillName (flowSkill flow) <> " resume " <> runIdText run
