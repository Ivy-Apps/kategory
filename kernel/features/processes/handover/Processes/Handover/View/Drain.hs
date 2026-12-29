-- | What a lead in handover mode is told: its drain, the spawns held back and its handover.
module Processes.Handover.View.Drain (
    spawnHeldText,
    unadmittedText,
    drainRule,
    drainFact,
    drainFix,
    handoverCommand,
    crossingText,
) where

import Data.Text (Text)
import Facts.Workgraph.Api (goneCommand)
import Processes.Handover.Data.Derived.Drain (
    DrainPace (..),
    Handing (..),
    Mode (..),
 )
import Processes.Handover.Data.Derived.Relay (Ending)
import Processes.Handover.Data.Stored.SelfResume (SpawnRefusal (..))
import Processes.Handover.Logic.Context (Crossing (..))
import Processes.Handover.Logic.Spawn (maxChildLeads)
import Processes.Handover.View.Relay (endingCommand)
import Run.Commands (failedCommand, failedHandback)
import Run.Strictness (Strictness)
import Shared.Stored.Tier (tierChoice)
import Shared.Stored.Words (tshow)

{- | Why a spawn is denied, and the fix, as the route hook tells the lead
in this mode, its session ending so: before its handover, drain and record
it; after it, the line that ends the session, as @state next@ names it. The
spawn hook tells a spawn its spawner run does not admit the same way.
-}
spawnHeldText :: Strictness -> Mode -> Ending -> SpawnRefusal -> Text
spawnHeldText strictness mode ending = \case
    Draining -> case mode of
        HandsOver HandedOn ->
            let (command, why) = endingCommand ending
             in "state: the lead handed its run over, its context past its handover limit: it starts no new work\nfix: run `"
                    <> command
                    <> "` in Bash, as written: "
                    <> why
        HandsOver Drains -> drainingText
        -- 'Processes.Handover.Logic.Spawn.spawnRefusal' holds no spawn as draining while the session leads.
        Leads -> drainingText
    AtCap ->
        "state: "
            <> tshow maxChildLeads
            <> " child leads are at work, the most at once\nfix: wait for one to hand back, then spawn"
    SpawnerOnly -> spawnerOnlyText
    NotReady -> notReadyText
  where
    drainingText =
        "state: the lead hands its run over, its context past its handover limit: "
            -- A lead that paces its drain has no spawn held while it drains ('Processes.Handover.Logic.Drain.spawnMode').
            <> drainRule HoldsNewWork
            <> "\nfix: "
            <> drainFix strictness

{- | Why the spawn hook denies a spawn its spawner run does not admit
("App.Ready"'s @admit@), and the fix: none for a relay's
refusal, which the route hook tells.
-}
unadmittedText :: SpawnRefusal -> Maybe Text
unadmittedText = \case
    Draining -> Nothing
    AtCap -> Nothing
    SpawnerOnly -> Just spawnerOnlyText
    NotReady -> Just notReadyText

spawnerOnlyText :: Text
spawnerOnlyText =
    "state: this run's spawns are started by its spawner tool alone: a spawn call of your own is denied\nfix: run `state next`: each SPAWN line names the tool that starts it"

notReadyText :: Text
notReadyText =
    "state: the run's ready list holds no such spawn now: not its role, not what its brief assigns, or one past how many may start\nfix: run `state next --json` and start only the spawns it lists"

{- | What a lead that drains may spawn, as every drain text says it. A drain
that holds new work: the spawns it owes ('Processes.Handover.Logic.Spawn.owing'), then a researcher alone. A
text that only forbade new work read as forbidding the owed spawn too, so a
lead never made it and the drain waited on it forever (#669). A drain its lead
paces: no new helper but the short one its own answers need, told and never
refused. Once handed over, any lead spawns a researcher alone, so its texts
keep their own words.
-}
drainRule :: DrainPace -> Text
drainRule = \case
    HoldsNewWork ->
        "spawn what is already recorded as owed (each task recorded spawning), then nothing new but a researcher"
    LeadPaces -> "work on as usual, start no new subagent but a second-opinion"

{- | The fact @state next@ tells a lead that drains. One that paces its own
drain keeps its whole advice, so the fact also says how to hand over.
-}
drainFact :: DrainPace -> Text
drainFact pace =
    "handover mode, context past its handover limit: "
        <> drainRule pace
        <> case pace of
            HoldsNewWork -> ""
            LeadPaces -> "; let those at work hand back, then run " <> quotedHandover

{- | How a lead in handover mode ends its drain: its successor session takes
on the work it holds back. An agent that ended with no hand-back no hook
saw is released as the run's strictness says ('failedHandback'), or the
drain never ends.
-}
drainFix :: Strictness -> Text
drainFix strictness =
    "let the agents at work hand back, run "
        <> quotedHandover
        <> " unless it is recorded, then run what `state next` prints: it ends this session. Release an agent that ended with no hand-back: a worker with `"
        <> failedHandback strictness (failedCommand "state handback <role>")
        <> "`, a child lead with `"
        <> goneCommand "<child run>"
        <> "`"

-- | The command a lead in handover mode records its handover with.
handoverCommand :: Text
handoverCommand =
    "state handover --reason context --summary \"<where the work stands>\" --next \"<the next step>\""

quotedHandover :: Text
quotedHandover = "`" <> handoverCommand <> "`"

-- | What a crossing tells the lead of a run whose drain has this pace.
crossingText :: DrainPace -> Crossing -> Text
crossingText pace = \case
    WarnCrossed ->
        "state: context past its handover limit: handover mode, the run drains for its handover: "
            <> drainRule pace
            <> "; let the agents at work hand back and record them, `state note "
            <> tierChoice
            <> "` what a fresh session needs, then run "
            <> quotedHandover
            <> " and the line `state next` names: a successor session takes the run on\n"
    StopCrossed ->
        "state: context past its hard stop: hand over now, never stop dead. Once no agent is at work run "
            <> quotedHandover
            <> " unless it is recorded, then the line `state next` names: it starts the successor session and ends this one\n"
