-- | Chief's inbox: what is open, watched and answered, and messages sent down to a run.
module App.Shell.ChiefInbox (
    chiefWatch,
    chiefOpen,
    chiefDid,
    relayAnswers,
    chiefAnswer,
    chiefTell,
    chiefSent,
) where

import App.Command (failureText)
import App.Resume (keptOf)
import App.Shell.ChiefLog (
    chiefHere,
    chiefRunHere,
    chiefRunOf,
    fileOnMain,
    foldedRuns,
    itemOfRun,
    noteActed,
    onChiefInbox,
    onChiefLogOf,
 )
import App.Shell.ChiefStart (reviveFixOf)
import App.Shell.Commit (
    Loaded (..),
    Stamp (..),
    Written (..),
    commit,
    explainIn,
    keptLines,
    loggedAs,
 )
import App.Shell.OnRun (onLog)
import App.Shell.Program (Shell, Told (..), outageAware, refusalAware)
import App.Shell.Replay (firstEventsOf, lineageOf, memberOf, wholeLog)
import App.Shell.RoadmapWatch (
    GitHubKnown,
    gitHubAsked,
    itemsJudged,
    roadmapNow,
 )
import App.Store.Log (Log)
import App.Store.Log qualified as Log
import Control.Monad ((<=<))
import Control.Monad qualified as Monad
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Bifunctor (bimap)
import Data.Bifunctor qualified as Bifunctor
import Data.Containers.ListUtils (nubOrd)
import Data.Either (isRight, partitionEithers)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, maybeToList)
import Data.Semigroup (sconcat)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Effectful (Eff, (:>))
import Effectful.Error.Static (Error, runErrorNoCallStack, throwError)
import Engine.Run.Stored.Event (AgentLaunch (..))
import Engine.Store.Open (OpenRefusal (..))
import Facts.Questions.Api (Decider (..), Question (..))
import Facts.Questions.Api qualified as Event (Proof (..))
import Processes.Chief.Api (
    Decided (..),
    Evidence (..),
    Relayed (..),
    actsDone,
    askerBelow,
    launchesIn,
    logWith,
    messageText,
    newestDecided,
    settledBy,
    toLog,
 )
import Processes.Chief.Api qualified as Acts
import Processes.Chief.Api qualified as Inbox
import Processes.Chief.Api qualified as InboxText (
    answerMessage,
    handleText,
    wake,
 )
import Processes.Chief.Api qualified as LiveSessions (
    Listing (..),
 )
import Processes.Chief.Api qualified as Reads
import Processes.Chief.Api qualified as Waiting
import Processes.Chief.Data.Stored.Event (
    Act (..),
    Address (..),
    ChiefEvent (Acted, ItemsShown),
    Handle (..),
 )
import Processes.Chief.Data.Stored.Event qualified as ChiefEvent
import Processes.Chief.Effects.Sessions (Sessions, liveSessions)
import Processes.Chief.Effects.Sessions qualified as Reach (Reach (..))
import Processes.Chief.Logic.Lineage (HeldPr (..), Lineage (..), Member (..))
import Processes.Chief.Logic.Lineage qualified as Lineage
import Processes.Chief.Logic.Open qualified as Open
import Processes.Chief.Logic.ProvenAnswer qualified as ProvenAnswer
import Processes.Chief.View.Open qualified as OpenText (fixes, row)
import Processes.Chief.View.RenderActs qualified as ActsText (row)
import Processes.Chief.Workflows.AtWork (leadReach, ownersAtWork)
import Processes.Chief.Workflows.Failing (orStop)
import Processes.Chief.Workflows.GitHub (openPulls)
import Processes.Chief.Workflows.ProvenAnswer qualified as Proven
import Processes.Chief.Workflows.ReadNow (approverNamed, planNow)
import Processes.Chief.Workflows.RelayedAnswer qualified as RelayedAnswer
import Processes.Chief.Workflows.Runs (Runs (..), membersOf, unreadRootsOf)
import Processes.Hooks.Api qualified as Hook
import Processes.RoadmapWatch.Api qualified as RoadmapWatch
import Run.Caller qualified as Caller
import Run.Commands qualified as Commands
import Run.Event (Envelope (..), Source (..))
import Run.Event qualified as Event
import Run.State (RunState (..))
import Run.State qualified as State
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.Clock (Clock)
import Shared.Effects.Clock qualified as Clock
import Shared.Effects.Console (Console)
import Shared.Effects.Environment (Environment)
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.Git (Git)
import Shared.Effects.Github (Gh)
import Shared.Show (onOneLine)
import Shared.Stored.Artifact (pathText)
import Shared.Stored.Id (RunId, SessionId (..), runIdText)
import Shared.Stored.PlanFile qualified as ChiefEvent (PlanFile (..))
import Shared.Stored.Reply qualified as Ask (Reply (..))
import Shared.Stored.StepArtifact (Repo)
import Shared.Stored.Text (Verbatim, verbatimText)
import Shared.Stored.Text qualified as Ask (knownVerbatim)

{- | @state chief watch@: wait until something is open for chief to act on
('Inbox.openAt'), and print it. Each tick reads the store and the sessions, and
makes at most one call to GitHub after it, so a slow GitHub delays no question
by more than one call. What that call told of an item's PR is logged at once, so
the next tick wakes chief for it. Only a store that fails, or a session that is
chief no more, ends it with nothing to print.
-}
chiefWatch ::
    ( Clock :> es
    , Console :> es
    , Environment :> es
    , Error OpenRefusal :> es
    , Gh :> es
    , Git :> es
    , Log :> es
    , RoFileSystem :> es
    , Sessions :> es
    ) =>
    Eff es Told
chiefWatch = ticking Nothing Nothing Reads.freshPaces
  where
    ticking before blind known =
        outageAware (refusalAware (Right <$> tick before blind known)) >>= \case
            -- Exit 2 says that this session is not chief, so a store or a disk that fails exits 1.
            Left failure ->
                pure (Unwatched (failureText "chief" failure <> "watch: error\n"))
            Right (Left ended) -> pure ended
            Right (Right (runs, blind', known')) ->
                Clock.sleep 10 *> ticking (Just runs) blind' known'
    notChiefNow failure = Woken (failureText "chief" failure <> "watch: not chief\n")
    -- What ends the watch, or what the next tick starts from.
    tick before blind known =
        foldedRuns before >>= \case
            Left failure -> pure (Left (notChiefNow failure))
            Right runs -> do
                listing <- liveSessions
                at <- Clock.now
                judged <- itemsJudged runs known
                let sessions = sessionsTold at blind listing
                    prs = Waiting.readyPrs (membersOf runs)
                    sighted = judged runs.roadmap
                found <- openNow at runs sessions prs sighted known
                case nonEmpty found of
                    Nothing ->
                        Bifunctor.bimap notChiefNow (runs,blindSince sessions,)
                            <$> gitHubAsked at runs prs (Map.toList sighted.toRead) known
                    -- Logged first: it settles no item, so one killed before the print shows it again.
                    Just showings ->
                        Left
                            <$> ( logShown showings
                                    >>= either (pure . notChiefNow) (const (wakeFor (toList showings)))
                                )
    wakeFor showings = do
        plans <- traverse planNow (Inbox.plansIn showings)
        pure (Said (InboxText.wake (catMaybes plans) showings))
    sessionsTold at blind = \case
        LiveSessions.Whole live -> Inbox.AllTold live
        LiveSessions.Partial why told -> Inbox.NotAllTold (fromMaybe at blind) why told
    blindSince = \case
        Inbox.AllTold _ -> Nothing
        Inbox.NotAllTold since _ _ -> Just since
    logShown showings =
        onChiefInbox . ItemsShown $
            sconcat (fmap (fmap (Inbox.shownAs . snd) . (.items)) showings)

{- | What is open for chief now, by the runs, the sessions, GitHub's last good
replies and what those come to on the roadmap.
-}
openNow ::
    (Environment :> es, Log :> es, RoFileSystem :> es, Sessions :> es) =>
    UTCTime ->
    Runs ->
    Inbox.Sessions ->
    [(Lineage, HeldPr)] ->
    RoadmapWatch.Sightings ->
    GitHubKnown ->
    Eff es [Inbox.Showing]
openNow at runs listing prs sighted known = do
    named <- approverNamed
    let (latest, before) = Reads.nowAndBefore named prs (Reads.ofRuns known)
    atWork <- ownersAtWork runs latest.pulls
    roadmap <- roadmapNow at named runs sighted.settled known
    let gitHub told =
            Inbox.GitHub
                { approver = told.approver
                , redMains = told.redMains
                , pulls = map (settledBy atWork) told.pulls
                , failing =
                    Reads.failingSince
                        prs
                        (RoadmapWatch.openPrs runs.roadmap)
                        (Map.keys sighted.toRead)
                        known
                }
        facts =
            Inbox.Facts
                { chief = runs.chief
                , chiefRun = (NonEmpty.head runs.chiefLog).run
                , launched = startedBy (map (.launch) runs.launched)
                , launchedHere = startedBy (launchesIn (toList runs.chiefLog))
                , members = membersOf runs
                , unreadRoots = unreadRootsOf runs
                , listing
                , github = gitHub latest
                , roadmap
                }
    pure . Inbox.openAt at runs.chief (keptOf runs.chiefLog) $
        Inbox.itemsToldTwice at facts (gitHub before)
  where
    -- By the rule that lets chief answer on proof, and revive unasked.
    startedBy launches' =
        Set.fromList
            [ root.state.run
            | Read root <- membersOf runs
            , isRight (ProvenAnswer.launchedBy launches' ownOf root)
            ]
    ownOf session = Map.findWithDefault Caller.NoOwnRun session owns
    owns = Map.fromList [(agent.launch.session, agent.own) | agent <- runs.launched]

{- | @state chief open@: what is open now ('Open.openRows'), the PRs those of
these repositories and of each run that handed one over. Read only. A part that
could not be read is a row, and the exit is then 1.
-}
chiefOpen :: (Shell es) => [Repo] -> Eff es (Either Failure Told)
chiefOpen named = runErrorNoCallStack $ do
    (session, _) <- orStop =<< chiefHere
    runs <- orStop =<< foldedRuns Nothing
    listing <- liveSessions
    pulls <-
        maybe
            (pure Open.NoRepo)
            openPulls
            (nonEmpty (Open.reposAsked named (membersOf runs)))
    at <- Clock.now
    pure . told $
        Open.openRows
            at
            session
            named
            (membersOf runs)
            (unreadRootsOf runs)
            listing
            pulls
  where
    told rows
        | null [() | Open.ErrorRow _ <- rows] = Said (shown rows)
        | otherwise = Partly Outage (shown rows) ""
    shown rows =
        Log.terminalLines (map OpenText.row rows)
            <> Text.unlines (map ("fix: " <>) (OpenText.fixes rows))

-- | @state chief acts@: what chief did ('actsDone'). Read only, and of its own log alone.
chiefDid :: (Environment :> es, Log :> es) => Eff es (Either Failure Text)
chiefDid = runErrorNoCallStack $ do
    run <- orStop =<< chiefRunHere
    logged <- orStop =<< wholeLog run
    pure . Log.terminalLines . map ActsText.row . actsDone $ keptOf logged

{- | @state answer@ by chief: the user's words, or chief's own answer on proof,
written into the root run that asked, then down to the child that asked it there. Every
question is resolved before the first write, and judged again under its run's
lock. No transaction spans runs, so a refusal or an outage of one stops no
other, and the same command again adds only what is missing. Nothing is logged
of a refusal: the run's agent did not make it.
-}
relayAnswers ::
    ( Clock :> es
    , Environment :> es
    , Error OpenRefusal :> es
    , Git :> es
    , Log :> es
    , RoFileSystem :> es
    ) =>
    Relayed -> Eff es (Either Failure Told)
relayAnswers = fmap (fmap (answersTold "" . map snd)) . answersRelayed

-- | Each answer, and what was recorded of it or why it was not.
answersRelayed ::
    ( Clock :> es
    , Environment :> es
    , Error OpenRefusal :> es
    , Git :> es
    , Log :> es
    , RoFileSystem :> es
    ) =>
    Relayed -> Eff es (Either Failure [(RelayedAnswer.Relay, Either Failure Text)])
answersRelayed relayed = runExceptT $ do
    chief <- ExceptT chiefRunHere
    members <- lift (traverse memberOf =<< Log.roots)
    let resolved reach = except . RelayedAnswer.resolve reach members
    case relayed of
        InTheirWords said answers -> do
            relays <- resolved RelayedAnswer.SentUp answers
            lift (toList <$> traverse (written (UserSaid said) "") relays)
        OnProof claim to picked -> do
            relay :| _ <-
                resolved
                    RelayedAnswer.InTriageToo
                    (pure (to, Ask.Chose (ProvenAnswer.pickedText picked)))
            (proof, line) <- ExceptT (outageAware (provenFor chief claim picked relay))
            lift (pure <$> written (ByProof proof) (Proven.evidenceLine proof line) relay)
  where
    written decider note relay = (relay,) <$> answerWritten decider note relay

{- | One answer, written into the root run that asked, then on down: its line
there with this note, then what a run below did not take.
-}
answerWritten ::
    (Clock :> es, Environment :> es, Error OpenRefusal :> es, Git :> es, Log :> es) =>
    Decider -> Text -> RelayedAnswer.Relay -> Eff es (Either Failure Text)
answerWritten decider note relay =
    outageAware (refusalAware (onLog (writtenAtRoot decider relay) relay.root)) >>= \case
        Left failure -> pure (Left (RelayedAnswer.notRecorded relay Nothing failure))
        Right (Left failure) -> pure (Left failure)
        Right (Right (line, asker)) ->
            Right . ((line <> note) <>)
                <$> maybe (pure "") (relayedDown decider relay) asker

{- | The answer as the locked root run logs it, its line and the child that
asked it there; or, inside, why the run did not take it, told already with the
run's state. A proof was judged before this lock. The fold refuses a question
closed since; only one parked since still takes the answer.
-}
writtenAtRoot ::
    Decider ->
    RelayedAnswer.Relay ->
    Stamp ->
    Loaded ->
    ([Envelope], Either Failure (Either Failure (Text, Maybe RunId)))
writtenAtRoot decider relay stamp run = case landed of
    Left failure ->
        ([], Right (Left (RelayedAnswer.notRecorded relay (Just run.state) failure)))
    Right (new, after) ->
        ( new
        , Right . Right $
            ( RelayedAnswer.recordedLine relay after (map (.event) new)
            , askerBelow run.state.run run.logged qid
            )
        )
  where
    qid = relay.question.qid
    landed =
        RelayedAnswer.takesUsers
            (RelayedAnswer.reachOf decider)
            run.state
            run.logged
            qid
            *> relayedInto decider relay stamp run

-- | What was recorded, then this, and why each other answer was not.
answersTold :: Text -> [Either Failure Text] -> Told
answersTold after results = case partitionEithers results of
    ([], landed) -> Said (Text.concat landed <> after)
    (failures, landed) ->
        Partly
            (if all ((== BadInput) . (.exit)) failures then BadInput else Outage)
            (Text.concat landed <> after)
            (foldMap (failureText "answer") failures)

{- | @state chief answer@: 'relayAnswers', then for each answer recorded where
its agent takes messages and what to send it. The answer is stored whatever the
session does, so one that is gone fails nothing.
-}
chiefAnswer :: (Shell es) => Relayed -> Eff es (Either Failure Told)
chiefAnswer relayed = runErrorNoCallStack $ do
    each <- orStop =<< answersRelayed relayed
    after <- traverse toSend [relay | (relay, Right _) <- each]
    pure (answersTold (Text.concat after) (map snd each))
  where
    toSend relay = do
        root <- orStop =<< lineageOf relay.root
        reach <- leadReach root
        let qid = relay.question.qid
            (asked, untold) = Inbox.answerKeys qid root
            given = Acts.answerGiven root qid
            message = InboxText.answerMessage qid
        for_ given $ \answer -> noteActed (ChiefEvent.Answered answer) asked
        (foldMap (planLine . (.by)) given <>) <$> case reach of
            Reach.ReachedAt address -> do
                noteActed
                    ( ChiefEvent.Told
                        (ChiefEvent.LeadOf relay.root address)
                        (Ask.knownVerbatim message)
                    )
                    untold
                pure (messageText address message)
            Reach.Gone -> goneText relay.root <$> reviveFixOf root Nothing
            Reach.Unreached why -> pure (unreachedText relay.root message why)
    goneText run fix' =
        "the session of run "
            <> runIdText run
            <> " is gone: the answer waits in its run\nfix: "
            <> fix'
            <> "\n"
    unreachedText run message why =
        "the answer is stored, but where run "
            <> runIdText run
            <> " takes messages is not known: "
            <> onOneLine why
            <> "\nfix: "
            <> Commands.tellLine (runIdText run) Nothing message
            <> "\n"
    planLine = \case
        ChiefEvent.PlanPermission plan -> "plan: " <> pathText plan.path <> "\n"
        ChiefEvent.ChiefsProof -> ""
        ChiefEvent.UsersWords -> ""

{- | @state chief tell@: the address and the message for the session that leads
the run, read just now, logged as told first, with its item if there is one. A
session that is gone is told nothing: the revive named is for the item.
-}
chiefTell ::
    (Shell es) => RunId -> Maybe Handle -> Verbatim -> Eff es (Either Failure Text)
chiefTell run handle text = runErrorNoCallStack $ do
    _ <- orStop =<< chiefHere
    root <- orStop =<< lineageOf run
    Monad.when (null (Waiting.usersRoots [Lineage.Read root])) $
        throwError notUsers
    item <- traverse (orStop <=< itemOfRun Commands.tellForm root.state.run) handle
    leadReach root >>= \case
        Reach.ReachedAt address -> do
            let told = ChiefEvent.Told (ChiefEvent.LeadOf root.state.run address) text
            orStop =<< onChiefInbox (Acted (Did told (maybeToList item)))
            pure (messageText address (verbatimText text))
        Reach.Gone -> throwError . gone =<< reviveFixOf root (InboxText.handleText <$> item)
        Reach.Unreached why -> throwError (unreached why)
  where
    what = "run " <> runIdText run
    notUsers = Failure BadInput what "no session of the user's leads it" (pure "chief open")
    gone =
        Failure BadInput what "its session is gone, so there is nobody to tell" . pure
    unreached why =
        Failure
            Outage
            what
            ("where it takes messages is not known: " <> why)
            (pure "run the same command again")

{- | A message this session sent, logged in the run it leads as chief unless a
command logged it. Where the leads take messages is asked before the lock. A
lead whose place is not known is not there: a message logged twice is better
than one lost.
-}
chiefSent ::
    (Shell es) => Maybe SessionId -> Hook.Send -> Eff es (Either Failure ())
chiefSent session sent = runErrorNoCallStack $ do
    run <- orStop =<< chiefRunOf session
    logged <- orStop =<< wholeLog run
    at <- Clock.now
    let told = Acts.toldByCommand at (keptOf logged) sent.message
    ledThere <-
        if Acts.isSendOf sent.to [] told
            then pure []
            else Monad.filterM takesItNow (nubOrd [to | ChiefEvent.LeadOf to _ <- told])
    orStop =<< onChiefLogOf session (unlessTold ledThere)
  where
    takesItNow run =
        lineageOf run >>= either (const (pure False)) (fmap isThere . leadReach)
    isThere = \case
        Reach.ReachedAt address -> ChiefEvent.Recipient address.addressText == sent.to
        Reach.Gone -> False
        Reach.Unreached _ -> False
    unlessTold ledThere stamp run chief
        | byCommand = ([], Right ())
        | otherwise =
            loggedAs
                (Hook.chiefSentSource chief sent.toolCall)
                stamp
                run
                (Event.Chief (Acted (Did deed [])))
      where
        byCommand =
            Acts.isSendOf sent.to ledThere $
                Acts.toldByCommand stamp.ts (keptLines run) sent.message
    deed = ChiefEvent.Told (ChiefEvent.SentTo sent.to) sent.message

{- | The relayed answer, written into the child that asked the question of the
run above, then on down to the run that asked it first. What goes down is the
reply given here, not the answer the run above holds: it may only have logged the
words beside that. A child that has the words logs nothing and is still walked
through, so a relay run again reaches what a crash left out. The answer landed
at the root, so a child that did not take it fails nothing: it is told.
-}
relayedDown ::
    (Clock :> es, Environment :> es, Error OpenRefusal :> es, Git :> es, Log :> es) =>
    Decider -> RelayedAnswer.Relay -> RunId -> Eff es Text
relayedDown decider relay child =
    outageAware (refusalAware (onLog write child)) >>= \case
        Left failure -> pure (RelayedAnswer.unwrittenBelow child failure)
        Right (untold, asker) -> (untold <>) <$> maybe (pure "") (relayedDown decider relay) asker
  where
    qid = relay.question.qid
    write stamp run =
        let (new, untold) = case logged stamp run of
                Left why -> ([], RelayedAnswer.refusedBelow qid run.state why)
                Right (events, _) -> (events, "")
         in (new, Right (untold, askerBelow child run.logged qid))
    logged stamp run = do
        RelayedAnswer.heldBelow run.logged qid
        Bifunctor.first
            (\failure -> failure.what <> " - " <> failure.why)
            (relayedInto decider relay stamp run)

{- | The proof that chief's pick answers the question, and the line its quote
stands on. An answer the root holds by proof already keeps its own: the same
command again only finishes the walk down.
-}
provenFor ::
    (Git :> es, Log :> es, RoFileSystem :> es) =>
    RunId ->
    ProvenAnswer.Claim ->
    ProvenAnswer.Picked ->
    RelayedAnswer.Relay ->
    Eff es (Either Failure (Event.Proof, Maybe Text))
provenFor chief claim picked relay = runExceptT $ do
    -- Both are read, even when the first does not.
    (own, root) <-
        ExceptT $
            (\own root -> (,) <$> own <*> root) <$> lineageOf chief <*> lineageOf relay.root
    case heldProof root of
        Just proof -> pure (proof, Nothing)
        Nothing -> do
            startedThere <-
                lift (maybe (pure []) firstEventsOf (NonEmpty.head root.logged).session)
            plan <- lift (maybe (pure Nothing) planNow (ProvenAnswer.planPath root))
            let judged searched =
                    ProvenAnswer.prove
                        Evidence {chief = own, root, startedThere, searched, plan}
                        qid
                        picked
                        claim.quote
            searched <- case claim.from of
                ProvenAnswer.UsersOwnLine -> pure ProvenAnswer.InstructedLines
                -- Any refusal but the quote's stands whatever the file holds: it needs no fetch.
                ProvenAnswer.FileOnMain path
                    | judged ProvenAnswer.FileUnread == Left ProvenAnswer.QuoteNotFound ->
                        ExceptT (fileOnMain qid root path)
                    | otherwise -> pure ProvenAnswer.FileUnread
            except
                . bimap
                    (Proven.refused qid (State.heldAnswer root.state qid) claim)
                    (\proven -> (proven.proof, Just proven.line))
                . judged
                $ searched
  where
    qid = relay.question.qid
    heldProof root =
        listToMaybe
            [ proof
            | Just Decided {reply, decider = ByProof proof} <-
                [Map.lookup qid (newestDecided root.state root.logged)]
            , reply == relay.reply
            ]

-- | The reply, as this run logs it by who decided it, and the state it reaches.
relayedInto ::
    Decider ->
    RelayedAnswer.Relay ->
    Stamp ->
    Loaded ->
    Either Failure ([Envelope], RunState)
relayedInto decider relay stamp run =
    bimap (explainIn run.g run.state) (bimap (map (.envelope)) (.state)) $
        logWith
            (commit stamp run . map (Cli,))
            (toLog run.state run.logged relay.question.qid relay.reply decider)
