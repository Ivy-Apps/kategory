{- | How a run's lead hands its run on to a fresh session when its context
fills (#649), decided from the run's log alone:

@
context warn limit   drain_started       handover mode: owed spawns, then researchers alone ('spawnRefusal'); chief's holds none ('paceOf')
no agent at work     handover            drain_finished, then the handover (@state handover@)
state relay          successor_launched, or relay_refused ('relay')
successor started    session_started, then predecessor_ended
context stop limit   hard_stop_crossed   past its hard stop: the lead hands over and relays now
@

Handover mode starts at the warn limit and may run past it: the hard stop
lies far beyond (@hooks/context.json@), and is no dead stop either. A lead
that reaches it is told again to hand over and run the launcher.

A drain lasts from a @drain_started@ to the next handover. Handover mode
('Mode') belongs to the session that drained and lasts until it ends or a
successor binds the run in that same session, as a subagent does: its
successor, or a session resumed by hand after a drain with no handover, leads
until its own warn limit. While it drains, it still
spawns the agent of each task it recorded @spawning@ before ('owing'): the
drain waits on that task. Chief's drain holds no work back: it is told how
to drain, and only its handover waits for the agents at work ('DrainPace').
A relay lets one successor
start per handover, and none once the run stopped (@state stop@, the kill
switch), finished, or started 'maxRestarts' successors: the user then
resumes by hand. The successor's session is titled by the run's slug, chief's
by its role and day ('sessionTitle'). The 10x runs at most 'maxChildLeads'
child leads at once.
-}
module Processes.Handover.Logic.Relay (
    Relay (..),
    relay,
    Ending (..),
    launchLine,
    endingCommand,
    relayLogged,
    Title,
    parseTitle,
    titleRule,
    titleText,
    sessionTitle,
    engineerDir,
    predecessorEnded,
    EndWait (..),
    endWaitName,
    endWaitHolds,
    origin,
    restarts,
    maxRestarts,
    Drain (..),
    AtWork (..),
    draining,
    Mode (..),
    Handing (..),
    modeOf,
    DrainPace (..),
    paceOf,
    spawnMode,
    Owing (..),
    owing,
    spawnRefusal,
    spawnsInHandover,
    spawnHeldText,
    unadmittedText,
    drainRule,
    drainFact,
    drainFix,
    handoverCommand,
    maxChildLeads,
    childLeadsAtWork,
    childLeadTasks,
    childLeadRoom,
    Limits (..),
    ContextLimits (..),
    limitsFor,
    flowLimits,
    Crossing (..),
    crossings,
    reached,
    crossedStep,
    crossingText,
    contextLine,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Aeson (FromJSON (..), withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser)
import Data.List (find, genericLength)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day, defaultTimeLocale, formatTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Engine.Graph.Flow (AgentRole (..))
import Engine.Plan.Work (Work (..))
import Engine.Run.Stored.Event (
    EngineEvent (Restarted, SessionStarted, SpanStarted),
    Session (..),
 )
import Engine.Run.Stored.Span (SpanStart (..), isSpawn)
import Facts.Workgraph.Api (WorkgraphEvent (Spawning))
import Numeric.Natural (Natural, minusNaturalMaybe)
import Processes.Handover.Data.Stored.SelfResume (
    Launch (..),
    RelayRefusal (..),
    SelfResume (..),
    SpawnRefusal (..),
    Successor,
    Tokens (..),
 )
import Processes.Hooks.Data.Stored.Observation (Observation (WakeArmed))
import Run.Claim (Claim (..), claims, linesAfter)
import Run.Commands (failedCommand, failedHandback, goneCommand)
import Run.Event (
    Envelope (..),
    Event (HandedOver, Observed, OfEngine, OfWorkgraph, SelfResumed),
 )
import Run.Lifecycle (Standing (..))
import Run.Role (leads)
import Run.State (RunState (..), Worker)
import Run.Strictness (Strictness)
import Shared.List (lastMaybe)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.FlowName (FlowName (..), flowText)
import Shared.Stored.Id (RunId, SessionId, TaskRef (..), runIdText)
import Shared.Stored.StepArtifact (
    Branch,
    NonBlank,
    Repo (..),
    TaskId,
    branchSlug,
    knownNonBlank,
    parseNonBlank,
 )
import Shared.Stored.Tier (tierChoice)
import Shared.Stored.Trigger (Trigger (..))
import Shared.Stored.Words (tshow)
import System.FilePath (takeFileName)

-- | What @state relay@ decides: a successor of this restart may start, it may not and why, or nothing waits to be relayed.
data Relay = Relay Natural | Refuse RelayRefusal | NothingToRelay
    deriving stock (Eq, Show)

{- | Whether an agent of the run is at work, and which: the 10x's child
leads, or a step's workers. A successor would lose them, so the lead waits
for them.
-}
data Drain = Drained | Busy (NonEmpty AtWork)
    deriving stock (Eq, Show)

-- | An agent of the run at work: a step's worker, or a child lead on its task.
data AtWork = WorkerAtWork Worker | ChildLeadAtWork TaskId
    deriving stock (Eq, Show)

{- | How a session that handed its run over ends: a launcher (@AGENT_RELAY@)
starts its successor session and ends this one, the user resumes a run they
started with its resume prompt (@/engineer resume <run>@), or the session
just ends and its caller resumes it (a spawned lead).
-}
data Ending = Launches Text | UserResumes Text | EndsByHand
    deriving stock (Eq, Show)

{- | The line that runs the launcher: @<launcher> <run> <restart> '<prompt>'@,
the prompt the successor starts with (@/engineer resume <run>@). The
launcher asks @state relay successor@ before it starts one, which names its
session ('sessionTitle'). The prompt holds no quote.
-}
launchLine :: Text -> Text -> Natural -> Text -> Text
launchLine launcher run restart prompt =
    launcher <> " " <> run <> " " <> tshow restart <> " '" <> prompt <> "'"

-- | The successors a run may start, one per handover: the next handover asks the user.
maxRestarts :: Natural
maxRestarts = 50

-- | The child leads (engineers) a 10x runs at once.
maxChildLeads :: Natural
maxChildLeads = 10

-- | The child leads (the 10x's engineers) at work across the run's fan-outs.
childLeadsAtWork :: RunState -> Natural
childLeadsAtWork = genericLength . childLeadTasks

-- | The tasks of the child leads at work across the run's fan-outs.
childLeadTasks :: RunState -> [TaskId]
childLeadTasks state = [task | fan <- Map.elems state.fans, task <- Set.toList fan.atWork]

-- | How many more child leads may start now, under 'maxChildLeads'.
childLeadRoom :: RunState -> Natural
childLeadRoom state = maxChildLeads - min maxChildLeads (childLeadsAtWork state)

{- | The relay of a run that stands so, with its agents so, from its log: a
successor per handover not yet relayed, while the run goes on, no agent is
at work, and its restart, this handover's number, is at most 'maxRestarts'. The kill switch is
checked first, so a stopped run never relays.
-}
relay :: Standing -> Drain -> [Event] -> Relay
relay standing drain events = case (standing, unrelayed, drain) of
    (RunStopped _, _, _) -> Refuse StoppedRun
    (RunFinished, _, _) -> Refuse FinishedRun
    (RunActive, False, _) -> NothingToRelay
    (RunActive, True, _) | count > maxRestarts -> Refuse RestartCap
    (RunActive, True, Busy _) -> Refuse AgentsAtWork
    (RunActive, True, Drained) -> Relay count
  where
    count = restarts events
    unrelayed = Handed `elem` newest && Launched `notElem` sinceHandover newest
    newest = marksOf events

{- | What a relay logs: the launch it allows, or its refusal, once per
handover, so a launcher asked again and again logs it once.
-}
relayLogged :: (Natural -> Successor) -> Relay -> [Event] -> [SelfResume]
relayLogged successorAt decided events = case decided of
    Relay n -> [SuccessorLaunched (Launch (successorAt n) n)]
    NothingToRelay -> []
    Refuse why
        | Just why == lastRefusal -> []
        | otherwise -> [RelayRefused why]
  where
    lastRefusal =
        listToMaybe [refused | RefusedRelay refused <- sinceHandover (marksOf events)]

{- | A session's title: one line a launcher can pass on. A leading @-@ would
read as an option, and tmux drops a last @;@. Built by 'parseTitle' and
'sessionTitle' alone.
-}
newtype Title = Title NonBlank
    deriving stock (Eq, Show)

parseTitle :: Text -> Maybe Title
parseTitle raw = do
    guard (not ("-" `Text.isPrefixOf` raw || ";" `Text.isSuffixOf` raw))
    Title <$> parseNonBlank raw

-- | What 'parseTitle' accepts, as a refusal names it.
titleRule :: Text
titleRule = "a title is one line, not blank, with no - at its start and no ; at its end"

titleText :: Title -> NonBlank
titleText (Title text) = text

{- | The title of the session that takes a run on: @<slug> · restart N@, and
a 10x's date last. The slug is read from the notes dir's name, as the skills
name it: @<slug>-<yyyy-mm-dd>@ for a 10x (once @<yyyy-mm-dd>-<slug>@),
@<flow>-<owner>-<repo>-<slug>@ for every other flow. The owner there is often
not the repo's, so it is never matched, and a part that is absent is not
dropped. With no slug left, the run's id stands in. A slug's leading @-@
goes, and the restart or the date ends it, so it is a 'Title'.

Chief's (a fleet run) is @👑 Chief · restart N · Dec 24@, whatever its notes
dir and repo, so the user spots it at once. The date is the given day, the one
the successor starts on, which every other flow's title ignores.
-}
sessionTitle ::
    FlowName -> FilePath -> Maybe Text -> RunId -> Day -> Natural -> Title
sessionTitle flow notes repo run day restart =
    Title . knownNonBlank $
        Text.intercalate
            " · "
            ([named, "restart " <> tshow restart] <> maybeToList date)
  where
    (slug, date) = case flow of
        TenXFlow -> fmap tshow <$> datedSlug folder
        EngineerFlow -> (undated, Nothing)
        ArchitectFlow -> (undated, Nothing)
        UpgraderFlow -> (undated, Nothing)
        FleetFlow -> ("👑 Chief", Just monthDay)
        ReviewFlow -> (undated, Nothing)
        PrReviewFlow -> (undated, Nothing)
    -- As Jan 5, with no zero before the day.
    monthDay = Text.pack (formatTime defaultTimeLocale "%b %-d" day)
    folder = Text.pack (takeFileName notes)
    undated = case repo of
        Nothing -> afterFlow
        Just name -> afterRepo name afterFlow
    afterFlow = fromMaybe folder (Text.stripPrefix (flowText flow <> "-") folder)
    named = case Text.dropWhile (== '-') slug of
        "" -> runIdText run
        kept -> kept

{- | The notes dir of an engineer's run on this branch,
@/tmp/engineer-<owner>-<repo>-<slug><suffix>/@: the shape 'sessionTitle' reads
the slug back from. The suffix, such as @-r2@, tells one branch's runs apart.
-}
engineerDir :: Text -> Branch -> Repo -> Text
engineerDir suffix branch repo =
    "/tmp/"
        <> Text.intercalate
            "-"
            [flowText EngineerFlow, repo.owner, repo.name, branchSlug branch]
        <> suffix
        <> "/"

-- | The text after the first @-<repo>-@, or all of it where there is none.
afterRepo :: Text -> Text -> Text
afterRepo repo name = fromMaybe name (Text.stripPrefix part (snd (Text.breakOn part name)))
  where
    part = "-" <> repo <> "-"

-- | A 10x folder's slug and the date at its end, else at its start, if any.
datedSlug :: Text -> (Text, Maybe Day)
datedSlug name = fromMaybe (name, Nothing) (atEnd <|> atStart)
  where
    atEnd =
        dated
            (Text.stripSuffix "-" (Text.dropEnd dateLength name))
            (Text.takeEnd dateLength name)
    atStart =
        dated
            (Text.stripPrefix "-" (Text.drop dateLength name))
            (Text.take dateLength name)
    dated slug raw = (,) <$> slug <*> (Just <$> iso8601ParseM (Text.unpack raw))
    -- RFC 3339's full-date, yyyy-mm-dd.
    dateLength = 10

-- | What @state relay ended@ logs: the predecessor's end, once per successor launched.
predecessorEnded :: [Event] -> [SelfResume]
predecessorEnded events =
    [ PredecessorEnded
    | find (`elem` [Launched, Ended]) (marksOf events)
        == Just Launched
    ]

{- | What the relay's end step waits for before it ends the predecessor
(@state relay await@): its successor bound the run, then the predecessor's
turn ended, so the end interrupts no turn.
-}
data EndWait = Bound | Idle
    deriving stock (Bounded, Enum, Eq, Show)

-- | An 'EndWait' as @state relay await@ takes it.
endWaitName :: EndWait -> Text
endWaitName = \case
    Bound -> "bound"
    Idle -> "idle"

{- | Whether what the end step waits for holds, from the run's lines
(oldest first), since the newest @successor_launched@: an earlier launch's
answer is no answer for this one.

* 'Bound': a @session_started@ by @state init@. Only another session logs
one, or another agent of the same session after a handover
("Processes.Hooks.Logic.Hook"), never the predecessor itself. A session
revived by hand logs its harness's start instead.
* 'Idle': a @wake_armed@ by the session that launched the successor. Its
lead's every turn end logs one, while the run is live.
-}
endWaitHolds :: EndWait -> [Envelope] -> Bool
endWaitHolds wait envelopes = case break launched (reverse envelopes) of
    (_, []) -> False
    (since, launch : _) -> any (holds launch.session) since
  where
    launched envelope = not (null [() | SelfResumed (SuccessorLaunched _) <- [envelope.event]])
    holds predecessor envelope = case wait of
        Bound ->
            or
                [byInit session.trigger | OfEngine (SessionStarted session) <- [envelope.event]]
        Idle ->
            or
                [ Just armer == predecessor
                | Observed (WakeArmed _) <- [envelope.event]
                , Just armer <- [envelope.session]
                ]
    byInit = \case
        ByInit _ -> True
        ByHarness _ -> False

{- | Where the run's lead was launched, its successor's directory: the
launch dir of the run's first @session_started@ that names one. Every
session's row names its own launch dir, and only the first counts, so a
resumed run keeps it: @origin (a <> b) = origin a <|> origin b@. That first
row is the bind at @state init@, a best-effort hook: when it is missed, a
later session's launch dir is the origin. A run whose harness names none has
no origin.
-}
origin :: [Event] -> Maybe AbsPath
origin events =
    listToMaybe
        [ dir
        | OfEngine (SessionStarted session) <- events
        , Just dir <- [session.launchDir]
        ]

-- | The run's restarts: its handovers, one successor each.
restarts :: [Event] -> Natural
restarts = fromIntegral . length . filter (== Handed) . marksOf

{- | Whether the run's lead drains: a @drain_started@ with no handover
after it. The successor's own drain starts at its own limit.
-}
draining :: [Event] -> Bool
draining events = find (`elem` [Handed, Drain]) (marksOf events) == Just Drain

-- | A line of the log a relay reads.
data Mark = Handed | Drain | Launched | RefusedRelay RelayRefusal | Ended
    deriving stock (Eq)

-- | The log's marks, newest first.
marksOf :: [Event] -> [Mark]
marksOf = reverse . foldMap marks
  where
    marks event =
        [Handed | HandedOver _ <- [event]]
            <> [mark | SelfResumed step <- [event], Just mark <- [markOf step]]
    markOf = \case
        HardStopCrossed _ -> Nothing
        DrainStarted _ -> Just Drain
        SpawnRefused _ _ -> Nothing
        DrainFinished -> Nothing
        SuccessorLaunched _ -> Just Launched
        RelayRefused why -> Just (RefusedRelay why)
        PredecessorEnded -> Just Ended
        Revived -> Nothing

-- | The marks since the newest handover, newest first.
sinceHandover :: [Mark] -> [Mark]
sinceHandover = takeWhile (/= Handed)

{- | Where the caller's session stands in a self-resume: it leads, it drains
for its handover, or it handed the run over and has yet to end. The last two
are handover mode: the session that crossed its warn limit stays in it
until it ends, so it starts no big work after its handover either. A
successor that binds the run in that same session leads, as does any other
session.
-}
data Mode = Leads | HandsOver Handing
    deriving stock (Eq, Show)

-- | Where a session in handover mode stands: before its handover, or after it.
data Handing = Drains | HandedOn
    deriving stock (Eq, Show)

{- | The caller session's 'Mode', from the run's log (oldest first): once
it logged a @drain_started@ itself since its latest bind ('sinceOwnClaim'),
draining until a handover follows its
newest one, then handed over. A caller with no session cannot be told from the one that
drained, so it knows only the run's drain.
-}
modeOf :: Maybe SessionId -> [Envelope] -> Mode
modeOf session logged = case session of
    Nothing
        | draining (map (.event) logged) -> HandsOver Drains
        | otherwise -> Leads
    Just own -> case break (drainedBy (Just own)) (reverse (sinceOwnClaim session logged)) of
        (_, []) -> Leads
        (since, _ : _)
            | any (handedOver . (.event)) since -> HandsOver HandedOn
            | otherwise -> HandsOver Drains
  where
    handedOver event = not (null [() | HandedOver _ <- [event]])

{- | The lines since the session's own newest bind: an earlier lead of the
same session drained and crossed its limits for itself. All lines with no
session, or none it bound.
-}
sinceOwnClaim :: Maybe SessionId -> [Envelope] -> [Envelope]
sinceOwnClaim session logged =
    case lastMaybe [claim | claim <- claims logged, Just claim.session == session] of
        Just claim -> linesAfter claim logged
        Nothing -> logged

-- | The envelope is a @drain_started@ of this session; with none, of any.
drainedBy :: Maybe SessionId -> Envelope -> Bool
drainedBy session envelope =
    all ((== envelope.session) . Just) session
        && not (null [() | SelfResumed (DrainStarted _) <- [envelope.event]])

-- | What a drain does to its lead: holds new work back, or leaves the pace to it.
data DrainPace = HoldsNewWork | LeadPaces
    deriving stock (Eq, Show)

-- | Chief serves the user and its agents all through its drain, so nothing holds it.
paceOf :: FlowName -> DrainPace
paceOf = \case
    EngineerFlow -> HoldsNewWork
    TenXFlow -> HoldsNewWork
    ArchitectFlow -> HoldsNewWork
    UpgraderFlow -> HoldsNewWork
    FleetFlow -> LeadPaces
    ReviewFlow -> HoldsNewWork
    PrReviewFlow -> HoldsNewWork

{- | The mode a spawn is judged in ('spawnRefusal'): a lead that paces its own
drain spawns as one that leads, until it handed over.
-}
spawnMode :: DrainPace -> Mode -> Mode
spawnMode pace mode = case (pace, mode) of
    (LeadPaces, HandsOver Drains) -> Leads
    (LeadPaces, HandsOver HandedOn) -> mode
    (LeadPaces, Leads) -> mode
    (HoldsNewWork, _) -> mode

{- | Whether the session's drain still owes a spawn, and to which tasks,
oldest first: a task recorded @spawning@ before the drain started waits on
the agent the lead sends it, and the drain waits on that task, so its spawn
is no new work.
-}
data Owing = Owes (NonEmpty TaskId) | OwesNone
    deriving stock (Eq, Show)

{- | The session's 'Owing', from the run's log (oldest first): each task
recorded @spawning@ before its newest @drain_started@ owes one spawn, and
each spawn of the lead that is no researcher's pays the oldest debt. The
hook asking about a spawn leaves out that spawn's own span. A @spawning@
since the drain is new work, so it owes none; a restart frees every task's
worker, so it clears them all. The spawn hook sees only a role, never the
task, so a spawn matches a record by count, not by task.
-}
owing :: Maybe SessionId -> [Envelope] -> Owing
owing session logged = maybe OwesNone Owes (nonEmpty (foldl' owe [] tallies))
  where
    drainAt = maybe 0 fst . lastMaybe . filter (drainedBy session . snd) $ indexed
    indexed = zip [0 :: Int ..] logged
    tallies =
        [ tally
        | (at, envelope) <- indexed
        , tally <- tallyOf (at < drainAt) envelope.event
        ]
    owe :: [TaskId] -> Tally -> [TaskId]
    owe owed = \case
        Records task -> owed <> [task]
        Pays -> drop 1 owed
        Clears -> []

-- | What an event does to a drain's debt of spawns ('owing').
data Tally = Records TaskId | Pays | Clears

{- | The event's 'Tally', before the drain or since it: a @spawning@ owes
only before it; a spawn the lead made itself (its span under no other)
pays, a researcher's apart.
-}
tallyOf :: Bool -> Event -> [Tally]
tallyOf beforeDrain event =
    [Records ref.task | beforeDrain, OfWorkgraph (Spawning ref) <- [event]]
        <> [ Pays
           | OfEngine (SpanStarted start@SpanStart {role, parent = Nothing}) <- [event]
           , isSpawn start
           , not (spawnsInHandover (Just role))
           ]
        <> [Clears | OfEngine Restarted <- [event]]

{- | Why the lead may not spawn this role, in this mode, its drain owing so,
and with these child leads at work: in handover mode, any but a researcher,
unless the drain owes the spawn; no child lead past the cap.
-}
spawnRefusal ::
    Mode -> Owing -> Natural -> Maybe AgentRole -> Maybe SpawnRefusal
spawnRefusal mode owed leadsAtWork role = case mode of
    Leads -> capped
    HandsOver Drains -> case owed of
        Owes _ -> capped
        OwesNone -> held
    HandsOver HandedOn -> held
  where
    held = if spawnsInHandover role then capped else Just Draining
    capped
        | isJust (leads =<< role) && leadsAtWork >= maxChildLeads = Just AtCap
        | otherwise = Nothing

{- | Whether a lead in handover mode may spawn this role: a researcher may
find what the handover needs; every other role is new work a fresh session
would lose.
-}
spawnsInHandover :: Maybe AgentRole -> Bool
spawnsInHandover = (== Just (AgentRole "researcher"))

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
        -- 'spawnRefusal' holds no spawn as draining while the session leads.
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
            -- A lead that paces its drain has no spawn held while it drains ('spawnMode').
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
that holds new work: the spawns it owes ('owing'), then a researcher alone. A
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

{- | The command that ends a session that handed its run over, and what
running it means: the launch line, else @state show@ and who resumes.
-}
endingCommand :: Ending -> (Text, Text)
endingCommand = \case
    Launches line ->
        ( line
        , "the handover is recorded: this starts the successor session, which takes the run on, then ends this one"
        )
    UserResumes prompt ->
        ( "state show"
        , "the handover is recorded: end this session and tell the user to resume the run in a fresh one with `"
            <> prompt
            <> "`"
        )
    EndsByHand ->
        ( "state show"
        , "the handover is recorded: end this session, a fresh one takes the run on"
        )

-- | The command a lead in handover mode records its handover with.
handoverCommand :: Text
handoverCommand =
    "state handover --reason context --summary \"<where the work stands>\" --next \"<the next step>\""

quotedHandover :: Text
quotedHandover = "`" <> handoverCommand <> "`"

-- | A caller's context limits: hand over from the warn limit, a hard stop past it.
data Limits = Limits {warn :: Tokens, stop :: Tokens}
    deriving stock (Eq, Show)

{- | @hooks/context.json@: the main session's limits, a role's own, those of a
flow's top-level session, and any other role's. A table need name no flow. The
context guard reads the same file but not its flows: it sees no run.
-}
data ContextLimits = ContextLimits
    { main :: Limits
    , roles :: Map Text Limits
    , flows :: Map Text Limits
    , other :: Limits
    }
    deriving stock (Eq, Show)

instance FromJSON ContextLimits where
    parseJSON = withObject "context limits" $ \o ->
        ContextLimits
            <$> (o .: "main" >>= limitsOf)
            <*> (o .: "roles" >>= traverse limitsOf)
            <*> (o .:? "flows" .!= mempty >>= traverse limitsOf)
            <*> (o .: "other" >>= limitsOf)
      where
        limitsOf = withObject "limits" $ \l -> Limits <$> tokensAt l "warn" <*> tokensAt l "stop"
        tokensAt l key = Tokens <$> (l .: key :: Parser Natural)

-- | The limits of a caller by its role alone: main for none, else its role's, else other.
limitsFor :: ContextLimits -> Maybe AgentRole -> Limits
limitsFor limits = \case
    Nothing -> limits.main
    Just (AgentRole role) -> fromMaybe limits.other (Map.lookup role limits.roles)

-- | The limits of a top-level session: its run's flow's own, else main.
flowLimits :: ContextLimits -> FlowName -> Limits
flowLimits limits flow = fromMaybe limits.main (Map.lookup (flowText flow) limits.flows)

-- | A limit a lead's context crossed: the warn limit, or the hard stop.
data Crossing = WarnCrossed | StopCrossed
    deriving stock (Eq, Show, Enum, Bounded)

{- | The limits a context is at or past, in order: none below the warn
limit. A hook reads no log below it.
-}
reached :: Limits -> Tokens -> [Crossing]
reached limits tokens =
    [WarnCrossed | tokens >= limits.warn] <> [StopCrossed | tokens >= limits.stop]

{- | The limits a session's context is at or past whose crossing it has not
logged yet, from the run's log: each logged once per session and bind of it
('sinceOwnClaim'). Level, not edge, triggered: a call the hook read stale or never saw (a failed tool
runs no after-tool hook) leaves the crossing to the next call past it.
A successor logs its own.
-}
crossings :: Limits -> Tokens -> Maybe SessionId -> [Envelope] -> [Crossing]
crossings limits tokens session logged =
    filter (`notElem` loggedBefore) (reached limits tokens)
  where
    loggedBefore =
        [ crossing
        | envelope <- sinceOwnClaim session logged
        , envelope.session == session
        , SelfResumed step <- [envelope.event]
        , Just crossing <- [crossingOf step]
        ]

-- | The crossing a self-resume step logs, if it logs one ('crossedStep').
crossingOf :: SelfResume -> Maybe Crossing
crossingOf = \case
    DrainStarted _ -> Just WarnCrossed
    HardStopCrossed _ -> Just StopCrossed
    SpawnRefused _ _ -> Nothing
    DrainFinished -> Nothing
    SuccessorLaunched _ -> Nothing
    RelayRefused _ -> Nothing
    PredecessorEnded -> Nothing
    Revived -> Nothing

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

{- | A lead's context against its limits, as it sees it under a @state@ call.
Below the handover (warn) limit, the room left to it:
@context 77k · handover 300k · room 223k@. From the limit on, where 'reached'
starts the drain, the drain and the hard stop instead:
@context 312k · draining · hard stop 600k@.

Each in whole k (1000 tokens), floored as the context guard shows it, so
context and room add up to the handover. The limits are whole k, as
@hooks/context.json@ sets them, so room below the limit is at least 1k.
-}
contextLine :: Limits -> Tokens -> Text
contextLine limits context
    | WarnCrossed `notElem` reached limits context
    , -- Below the limit the context's k is at most the limit's: always Just.
      Just room <- kilo limits.warn `minusNaturalMaybe` kilo context =
        "context "
            <> k context
            <> " · handover "
            <> k limits.warn
            <> " · room "
            <> tshow room
            <> "k\n"
    | otherwise =
        "context " <> k context <> " · draining · hard stop " <> k limits.stop <> "\n"
  where
    k tokens = tshow (kilo tokens) <> "k"
    kilo (Tokens count) = count `div` 1000

-- | The step a crossing at this size logs: the warn limit starts the drain.
crossedStep :: Tokens -> Crossing -> SelfResume
crossedStep tokens = \case
    WarnCrossed -> DrainStarted tokens
    StopCrossed -> HardStopCrossed tokens
