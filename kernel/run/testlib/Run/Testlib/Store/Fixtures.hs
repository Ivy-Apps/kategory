{- | A store in a temp dir and the logs the store specs write to it: the
same open, appends and runs for the projection, report and SQL specs.
-}
module Run.Testlib.Store.Fixtures (
    opened,
    raw,
    atStore,
    atStoreWith,
    writeLogs,
    record,
    appended,
    appendedAll,
    shippedProjections,
    contextRun,
    balancedRun,
    refusedRun,
    deniedRun,
    fileRef,
    asking,
    stopgapPool,
    cellsOf,
    column,
    rowsUnder,
    listItems,
) where

import App.Store.Log (Log, locked, projected, runLogWith)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite.Simple (Connection)
import Database.SQLite.Simple qualified as SQLite
import Effectful (Eff, runEff, (:>))
import Effectful.Error.Static (runErrorNoCallStack)
import Engine.Graph.Flow (AgentRole (..))
import Engine.Graph.Step (StateName (..))
import Engine.Run.Stored.Child (Stop (..), StopCause (..), StopReason (..))
import Engine.Run.Stored.Event (
    EngineEvent (
        Overridden,
        SessionStarted,
        SpanBound,
        SpanEnded,
        SpanStarted,
        Stopped
    ),
    Session (..),
 )
import Engine.Run.Stored.Event qualified as Event (EngineEvent (..), Start (..))
import Engine.Run.Stored.Span (
    Checkout (..),
    HandoverReason (Context),
    Harness (..),
    Model (..),
    Provider (..),
    SpanEnding (..),
    SpanOrigin (..),
    SpanStart (..),
    TokenWord (ReadyWord),
    Told (..),
    unreported,
 )
import Engine.Store.Batch (Batch (..), Write (..))
import Engine.Store.Effects.Impl.Connection (
    Durability (Full, Unsynced),
    OnStale (Refresh),
    Store,
    patience,
    withStore,
 )
import Engine.Store.Effects.Impl.Events qualified as Store
import Engine.Store.Open (OpenRefusal)
import Engine.Store.Projection (Projections)
import Engine.Store.Upcast (Upcasts, shipped)
import Engine.Testlib.SpanGen (
    genCheckout,
    genModel,
    genResponse,
    genSpanEnding,
 )
import Facts.Feedback.Api (FeedbackEvent (FedBack))
import Facts.Gaps.Api (GapEvent (GapMoved, GapSame, GapSourced, Gapped))
import Facts.Gaps.Testlib.GapGen (genGap, genGapMove)
import Facts.Notes.Api (
    NoteEvent (ArtifactLogged, Noted, Retiered, StopgapSet, StopgapUnset),
    StopgapAt (..),
 )
import Facts.Notes.Testlib.StopgapGen (stopgapKey)
import Facts.Questions.Api (
    Above (..),
    Asker (..),
    Asking (..),
    Pending (..),
    Question (..),
    QuestionEvent (
        Answered,
        Asked,
        Forwarded,
        QuestionParked,
        RetaggedSecurity,
        RuledOn
    ),
 )
import Facts.Questions.Testlib.QuestionGen (genProposal, genReply)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Handbacks.Data.Stored.Refusal (Refusal (Why))
import Processes.Handover.Data.Stored.Handover (Handover (..))
import Processes.Handover.Data.Stored.SelfResume (
    SelfResume (SpawnRefused),
    SpawnRefusal (Draining),
 )
import Processes.Hooks.Data.Stored.Denial (
    Denial (..),
    DeniedCall (..),
    Denier (..),
    GuardName (..),
    RuleName (..),
    Verdict (..),
 )
import Processes.Hooks.Data.Stored.Observation (
    ErrorKind (RateLimited),
    Observation (AgentErrored, CallDenied, HandbackRefused),
 )
import Run.Codec (eventRow, runRow)
import Run.Event (
    Envelope (..),
    Event (
        HandedOver,
        Observed,
        OfEngine,
        OfFeedback,
        OfGap,
        OfNote,
        OfQuestion,
        SelfResumed
    ),
 )
import Run.Fold qualified as Fold
import Run.State (RunState (..), Worker (..))
import Run.State qualified as State
import Run.Testlib.EventGen (genDecider)
import Run.Testlib.LogLines (fuelSet, line, lineOf, start, started)
import Run.Testlib.ObservationGen (genObservation)
import Run.Testlib.RunGen (g)
import Run.Testlib.SessionGen (genRunLabels)
import Shared.Stored.Artifact (
    Artifact (File),
    FileArtifact (..),
    FileRef (..),
    Size (..),
    sha256Of,
 )
import Shared.Stored.Artifact qualified as Artifact
import Shared.Stored.Fuel (Fuel (Balanced))
import Shared.Stored.Id (
    AgentId (..),
    EventRef (..),
    Key (Main),
    RunId,
    SessionId (..),
    SpanId (..),
    TaskRef (..),
    runIdText,
 )
import Shared.Stored.QId (QId (..))
import Shared.Stored.StepArtifact (TaskId (..))
import Shared.Stored.Tier (Tier (..))
import Shared.Stored.Trigger (StartSource (Startup), Trigger (..))
import Shared.Testlib.ArtifactGen (genSha)
import Shared.Testlib.Doubles.Environment (runEnvironmentGiven)
import Shared.Testlib.JsonGen (genIJson)
import Shared.Testlib.PathGen (genArtifact)
import Shared.Testlib.Spelled (
    absolutePath,
    ijson,
    run,
    runId,
    titled,
    uri,
    verbatim,
 )
import Shared.Testlib.TextGen (genNonBlank, genOneLine, genText, genVerbatim)
import System.FilePath ((</>))

{- | The log of these events with questions and context put between them.
A question asked, retagged, ruled on, forwarded, answered or parked; a
note, an artifact (from an earlier one, by an earlier span), a hand-over, a
span started or ended, a gap logged, moved or linked, a stopgap set or unset: each
where the fold takes it, and at times a stop at its end. An event the fold
refuses after one put between ends the log there.
-}
asking :: [Event] -> Gen (NonEmpty Envelope)
asking events = do
    let first = line 1 started
    rest <- go (replayed (first :| [])) [first] 2 events
    -- A run that left its flow takes no stop: only a live one ends on one.
    stop <-
        if State.over (replayed (first :| rest))
            then pure []
            else
                Gen.element [[], [OfEngine (Stopped (Stop (Gave Blocked) "stuck"))]]
    pure
        (first :| rest <> [line (seqAfter rest) event | not (null rest), event <- stop])
  where
    replayed = either (error . show) id . Fold.replay g
    seqAfter rest = fromIntegral (length rest) + 2
    -- @before@: the lines so far, newest first.
    go state before n pending' = do
        between <-
            Gen.frequency
                [ (2, pure Nothing)
                , (1, Just <$> questionOn state n)
                , (1, Just <$> contextOn state before)
                ]
        let taken event = case Fold.append g state (line n event) of
                Right (Fold.Appended next) -> Just (line n event, next)
                Right Fold.AlreadyLogged -> Nothing
                Left _ -> Nothing
            put (logged, next) left = (logged :) <$> go next (logged : before) (n + 1) left
        case (taken =<< between, pending') of
            (Just new, _) -> put new pending'
            (Nothing, event : left) | Just new <- taken event -> put new left
            (Nothing, _) -> pure []

-- | A question asked at this seq, or a step of the oldest one still open.
questionOn :: RunState -> Natural -> Gen Event
questionOn state n =
    Gen.choice $
        asked
            : [ Gen.choice (stepsOf open.asking.question.qid)
              | open <- take 1 (reverse state.pending)
              ]
  where
    asked =
        ask
            <$> Gen.enumBounded
            <*> genOneLine
            <*> Gen.element [Itself, Subagent (AgentRole "researcher")]
            <*> genRunLabels
    ask kind text from labels =
        OfQuestion
            ( Asked
                (Asking (Question (QId run n) kind text) (State.nodeName state.at) from)
                labels
            )
    stepsOf qid =
        [ pure (OfQuestion (RetaggedSecurity qid))
        , OfQuestion . RuledOn qid <$> genProposal
        , pure (OfQuestion (Forwarded qid TheUser))
        , (\reply -> OfQuestion . Answered qid reply TheUser) <$> genReply <*> genDecider
        , OfQuestion . QuestionParked qid <$> genOneLine
        ]

{- | A line of the run's context: one any run takes, or one on a span, gap,
stopgap or artifact this run holds. @before@: the lines so far, newest first.
-}
contextOn :: RunState -> [Envelope] -> Gen Event
contextOn state before =
    Gen.choice . concat $
        [ anyTime
        , [ OfEngine
                <$> ( SpanEnded (SpanId open)
                        <$> genSpanEnding
                        <*> genResponse
                        <*> Gen.maybe genSha
                    )
          | open <- take 1 [w.spawnedAt | w <- state.workers]
          ]
        , [ OfGap . GapMoved gap <$> genGapMove | (gap, _) <- take 1 (reverse state.gaps)
          ]
        , [OfGap . GapSourced gap <$> Gen.enumBounded | (gap, _) <- take 1 state.gaps]
        , [ OfGap . GapSame gap <$> Gen.element (linksOf gap)
          | (gap, _) <- take 1 (reverse state.gaps)
          ]
        , [ OfNote . StopgapUnset place <$> genNonBlank
          | place <- take 1 (Map.keys state.stopgaps)
          ]
        , [ OfNote <$> (Retiered <$> Gen.element items <*> Gen.enumBounded)
          | Just items <- [nonEmpty (Map.keys state.tiers)]
          ]
        ]
  where
    anyTime =
        [ OfNote
            <$> ( Noted
                    <$> genText
                    <*> genText
                    <*> genRunLabels
                    <*> Gen.enumBounded
                )
        , OfFeedback <$> (FedBack <$> Gen.enumBounded <*> genNonBlank)
        , Observed <$> genObservation
        , OfNote
            <$> ( ArtifactLogged
                    <$> genArtifact
                    <*> Gen.maybe (Gen.element (dangling : artifacts))
                    <*> earlierSpan
                    <*> genRunLabels
                    <*> Gen.enumBounded
                )
        , HandedOver <$> handover
        , OfEngine . SpanStarted <$> spanStart
        , OfGap . Gapped <$> genGap
        , OfNote
            <$> ( StopgapSet
                    <$> Gen.element stopgapPool
                    <*> genIJson
                    <*> genNonBlank
                )
        ]
    handover =
        Handover
            <$> Gen.enumBounded
            <*> genVerbatim
            <*> Gen.nonEmpty (Range.linear 1 3) genVerbatim
    spanStart =
        SpanStart
            (AgentRole "researcher")
            (AgentRole "researcher")
            (Harness "claude-code")
            <$> genText
            <*> earlierSpan
            <*> Gen.maybe genModel
            <*> Gen.maybe (StateName <$> genText)
            <*> genCheckout
            <*> pure Fresh
    earlierSpan = Gen.maybe (SpanId <$> Gen.element (dangling : spans'))
    -- A link names a gap of this run or of another, which the store need not hold.
    linksOf gap =
        EventRef (runId "f0re") 3
            : [EventRef run other | (other, _) <- state.gaps, other /= gap]
    -- No line of a generated log has this seq: a reference the trace does not hold.
    dangling = 100000
    artifacts = [e.seq | e <- before, OfNote ArtifactLogged {} <- [e.event]]
    spans' = [e.seq | e <- before, OfEngine (SpanStarted _) <- [e.event]]

-- | Where the generated stopgaps live: few, so a set often replaces one.
stopgapPool :: [StopgapAt]
stopgapPool =
    [ StopgapAt Nothing (stopgapKey "deploy.window")
    , StopgapAt (Just (TaskRef (TaskId "t1") 1)) (stopgapKey "deploy.window")
    , StopgapAt Nothing (stopgapKey "a.b")
    ]

shippedProjections :: Projections
shippedProjections = projected shipped

-- | A store under this directory, open with these projections for one action.
opened :: FilePath -> Projections -> (Store -> IO a) -> IO a
opened dir ps act =
    withStore patience Refresh Unsynced (dir </> "kernel-v2.db") ps act
        >>= either (fail . show) pure

-- | A connection to the store's file past the kernel, as an admin opens one.
raw :: FilePath -> (Connection -> IO a) -> IO a
raw dir = SQLite.withConnection (dir </> "kernel-v2.db")

-- | One line appended, as the kernel's write appends it.
appended :: Store -> Envelope -> IO ()
appended store = appendedAll store . (:| [])

-- | Every line appended in one write.
appendedAll :: Store -> NonEmpty Envelope -> IO ()
appendedAll store logged@(first :| _) =
    Store.locked
        store
        (runIdText first.run)
        (const (Just (Batch (writeOf logged) []), ()))

writeOf :: NonEmpty Envelope -> Write
writeOf logged@(first :| _) = case runRow first of
    Just started' -> Start started' (fmap eventRow logged)
    Nothing -> Append (fmap eventRow logged)

{- | An engineer run, by the seq of each line: two spans, one under the
other, each making an artifact, the second from the first; a note, a
hand-over, a gap moved on, stopgaps set, replaced and unset, a visit left,
a stop, the plan artifact retiered to archive after it, and the first span
bound to one agent, then to another. Session s1 writes three lines, the
hand-over among them.
-}
contextRun :: NonEmpty Envelope
contextRun =
    NonEmpty.zipWith
        (\n (session, event) -> (line n event) {session})
        (1 :| [2 ..])
        ( (Nothing, started)
            :| [ (Nothing, fuelSet Balanced)
               ,
                   ( Nothing
                   , OfEngine (SpanStarted (spanStart Nothing (Just (Provider "deepseek"))))
                   )
               , (Nothing, OfEngine (SpanStarted (spanStart (Just (SpanId 3)) Nothing)))
               ,
                   ( Nothing
                   , OfNote
                        ( ArtifactLogged
                            (File (FileArtifact Artifact.Plan fileRef))
                            Nothing
                            (Just (SpanId 3))
                            mempty
                            Core
                        )
                   )
               ,
                   ( Nothing
                   , OfNote
                        ( ArtifactLogged
                            (Artifact.Url Artifact.Doc (uri "https://example.com/d"))
                            (Just 5)
                            (Just (SpanId 4))
                            mempty
                            Useful
                        )
                   )
               ,
                   ( Nothing
                   , OfEngine
                        (SpanEnded (SpanId 3) (WithHandback (Told ReadyWord) "READY") unreported Nothing)
                   )
               ,
                   ( Nothing
                   , OfEngine (SpanEnded (SpanId 4) (NoHandback Nothing) unreported Nothing)
                   )
               ,
                   ( s1
                   , OfEngine
                        ( SessionStarted
                            ( Session
                                (Harness "claude-code")
                                Nothing
                                Nothing
                                (ByHarness Startup)
                                (Just (Model "claude-opus-5-5" (Just (Provider "anthropic"))))
                            )
                        )
                   )
               , (s1, OfNote (Noted "traps" "cold cache" mempty Useful))
               ,
                   ( Nothing
                   , OfNote
                        ( StopgapSet
                            (StopgapAt Nothing (stopgapKey "a.b"))
                            (ijson "\"x\"")
                            (titled "older")
                        )
                   )
               ,
                   ( Nothing
                   , OfNote
                        ( StopgapSet
                            (StopgapAt Nothing (stopgapKey "deploy.window"))
                            (ijson "1")
                            (titled "r")
                        )
                   )
               ,
                   ( Nothing
                   , OfNote
                        ( StopgapSet
                            (StopgapAt Nothing (stopgapKey "a.b"))
                            (ijson "\"y\"")
                            (titled "newer")
                        )
                   )
               ,
                   ( Nothing
                   , OfNote
                        (StopgapUnset (StopgapAt Nothing (stopgapKey "deploy.window")) (titled "done"))
                   )
               ,
                   ( s1
                   , HandedOver
                        ( Handover
                            Context
                            (verbatim "half done")
                            (verbatim "state next" :| [verbatim "state resume"])
                        )
                   )
               , (Nothing, OfEngine (Overridden (StateName "plan") "the research is in"))
               , (Nothing, OfEngine (Stopped (Stop (Gave Blocked) "out of options")))
               , (Nothing, OfNote (Retiered 5 Archive))
               , (Nothing, OfEngine (SpanBound (SpanId 3) (AgentId "a-rebound")))
               , (Nothing, OfEngine (SpanBound (SpanId 3) (AgentId "a0123456789abcdef")))
               ]
        )
  where
    s1 = Just (SessionId "s1")
    spanStart parent provider =
        SpanStart
            (AgentRole "researcher")
            (AgentRole "researcher")
            (Harness "claude-code")
            "a brief"
            parent
            (Just (Model "deepseek-v4" provider))
            (Just (StateName "research"))
            NoRepo
            Fresh

-- | A run's log: its start, its Fuel Balanced, then these events from seq 3 on.
balancedRun :: RunId -> Event.Start -> [Event] -> NonEmpty Envelope
balancedRun ofRun how events =
    NonEmpty.zipWith
        (lineOf ofRun)
        (1 :| [2 ..])
        (OfEngine (Event.Started how) :| fuelSet Balanced : events)

{- | A run whose log shows the agents' own friction: a hand-back refused at
seq 3, a spawn refused at seq 4 and an agent's error at seq 5, its text of two
lines.
-}
refusedRun :: RunId -> NonEmpty Envelope
refusedRun ofRun =
    balancedRun
        ofRun
        start
        [ Observed
            ( HandbackRefused
                Main
                (AgentRole "implementer")
                Nothing
                (Why "the run stopped")
                "READY the hand-back as sent"
            )
        , SelfResumed (SpawnRefused Nothing Draining)
        , Observed (AgentErrored Main RateLimited "You've hit\nyour limit")
        ]

{- | A run whose lead had one shell call blocked by each kind of blocker: a
guard at seq 3, then the reviewer by a rule, by none, with no verdict and
while it was out.
-}
deniedRun :: RunId -> NonEmpty Envelope
deniedRun ofRun =
    balancedRun ofRun start . map (Observed . CallDenied . blockedBy) $
        [ Guard (GuardName "wait-guard")
        , Reviewer (Denied (Just (RuleName "Push To Main")))
        , Reviewer (Denied Nothing)
        , Reviewer NoVerdict
        , Reviewer Unavailable
        ]
  where
    blockedBy denier =
        Denial
            { caller = Main
            , toolCall = Nothing
            , denied = ShellCall "sleep 60"
            , denier
            , reason = "no waiting"
            }

-- | The file the fixtures' plan artifact registers.
fileRef :: FileRef
fileRef = FileRef (absolutePath "/w/plan.md") (sha256Of "plan") (Size 4)

-- | A program on the run store under this @XDG_STATE_HOME@, which it must open.
atStore :: FilePath -> (forall es. (Log :> es) => Eff es a) -> IO a
atStore = atStoreWith shipped

atStoreWith ::
    Upcasts -> FilePath -> (forall es. (Log :> es) => Eff es a) -> IO a
atStoreWith upcasts dir program =
    runEff
        ( runErrorNoCallStack @OpenRefusal
            . runEnvironmentGiven (Map.fromList [("XDG_STATE_HOME", dir)])
            . runLogWith upcasts Refresh Full
            $ program
        )
        >>= either (fail . show) pure

-- | Appends each run's whole log to the store, under that run's lock.
writeLogs :: (Log :> es) => [NonEmpty Envelope] -> Eff es ()
writeLogs logs =
    for_ logs $ \logged -> record (NonEmpty.head logged).run (toList logged)

-- | Appends these lines to the run's log, whatever it holds.
record :: (Log :> es) => RunId -> [Envelope] -> Eff es ()
record ofRun events = locked ofRun (const (events, ()))

-- | A report's lines, each split into its cells: no cell holds a raw tab.
cellsOf :: Text -> [[Text]]
cellsOf = map (Text.splitOn "\t") . Text.lines

-- | A column's cells, under its header.
column :: Text -> Text -> [Text]
column name table = case cellsOf table of
    header : rows -> [cell | row <- rows, (h, cell) <- zip header row, h == name]
    [] -> []

{- | The rows, split into cells, of the table whose header line starts so, in
a text of several tables. A blank line ends a table.
-}
rowsUnder :: Text -> Text -> [[Text]]
rowsUnder header =
    map (Text.splitOn "\t")
        . drop 1
        . takeWhile (not . Text.null)
        . dropWhile (not . (header `Text.isPrefixOf`))
        . Text.lines

-- | The lines of a Markdown text that open an item of a list.
listItems :: Text -> [Text]
listItems = filter ("- " `Text.isPrefixOf`) . Text.lines
