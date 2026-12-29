-- | The work graph as a run's log leaves it: its slices, and its children beside their own logs.
module Run.WorkgraphSpec (spec) where

import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text qualified as Text
import Engine.Plan.Work (
    Attempt (..),
    ChildRefusal (..),
    ChildRun (..),
    Life (..),
    Revision (..),
    Stamp (..),
    running,
    triaged,
 )
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Child (
    Child (..),
    Said (..),
    Stop (..),
    StopCause (..),
    StopReason (..),
 )
import Engine.Run.Stored.Event (EngineEvent (SpanEnded, SpanStarted, Started))
import Engine.Run.Stored.Span (
    Checkout (..),
    Harness (..),
    SpanEnding (..),
    SpanOrigin (..),
    SpanStart (..),
    unreported,
 )
import Facts.Workgraph.Api (
    Refusal (..),
    SliceMove (..),
    TaskWork,
    WorkgraphEvent (SliceAdded, SliceMoved),
    briefHead,
    handedBack,
    implementer,
    resumed,
    spawned,
 )
import Facts.Workgraph.Testlib.SliceGen (sliceOf)
import Facts.Workgraph.Testlib.TaskWorks (childFor, oneTask, t1)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Run.Event (Envelope (..), Event (OfEngine, OfWorkgraph), Source (..))
import Run.Fold (replay)
import Run.Lifecycle (Barred, Effect (..), Standing (..), transition)
import Run.Revisions (revisionsIn)
import Run.State (RunState (..))
import Run.Testlib.LogLines (fuelSet, line, logOf, start)
import Run.Testlib.RunGen (g)
import Shared.Stored.Fuel (Fuel (..))
import Shared.Stored.Id (Digest (..), RunId, SpanId (..))
import Shared.Stored.StepArtifact (Sha (..))
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled (absolutePath, runId, sliceId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Run.Workgraph" $ do
    describe "a slice's checkouts" $ do
        let revision c = Sha (Text.replicate 40 c)
            spanStarted slice version base =
                OfEngine
                    ( SpanStarted
                        ( SpanStart
                            implementer
                            implementer
                            (Harness "claude-code")
                            (Text.unlines (briefHead (sliceId slice) version))
                            Nothing
                            Nothing
                            Nothing
                            (InRepo (absolutePath "/work/slice") base)
                            Fresh
                        )
                    )
            endedAt seq' = OfEngine . SpanEnded (SpanId seq') (NoHandback Nothing) unreported
        it "runs from its first worker's base to the head its last ended worker left" $
            let logged =
                    logOf
                        ( spanStarted "s1" 1 (revision "a")
                            :| [ endedAt 0 (Just (revision "b"))
                               , spanStarted "s2" 1 (revision "c")
                               , spanStarted "s1" 2 (revision "b")
                               , endedAt 3 (Just (revision "d"))
                               , endedAt 2 Nothing
                               ]
                        )
             in map ((`revisionsIn` logged) . sliceId) ["s1", "s2", "s3"]
                    `shouldBe` [Just (revision "a", revision "d"), Nothing, Nothing]

    it "takes a spawn the hook and the lead both record as one worker" $
        let sent = OfWorkgraph (SliceMoved (sliceId "s1") (WorkerSent 1))
         in (`Work.attemptsOf` sliceId "s1") . (.slices)
                <$> replay
                    g
                    ( logOf
                        ( OfEngine (Started start)
                            :| [fuelSet Low, OfWorkgraph (SliceAdded (sliceOf "s1" [])), sent]
                        )
                        <> pure ((line 4 sent) {source = Hook (Digest "00000000deadbeef")})
                    )
                `shouldBe` Right [Attempt (Revision 1) Runs Work.Recorded]

    it
        "agrees: the lead sees each child live exactly while the child's own log stands active"
        . hedgehog
        $ do
            steps <- forAll (Gen.list (Range.linear 1 24) genPaired)
            let trail =
                    scanl
                        (\(now, _) (n, step) -> taken now (paired n now step))
                        (pairedStart, Nothing)
                        (zip [2 ..] steps)
                reopens = [verdicts | (_, Just verdicts@(LeadReopens _, _, _)) <- trail]
            cover 10 "a child reopened" (any (\(_, lead, child) -> lead && child) reopens)
            cover 5 "a reopen the lead refused" (any (\(_, lead, _) -> not lead) reopens)
            foldMap (disagreeing . fst) trail === []

-- | A step that writes both a lead's log and its child's, by the child's index among the lead's.
data Paired = LeadSpawns | ChildStops Int | LeadTriages Int | LeadReopens Int
    deriving stock (Show)

genPaired :: Gen Paired
genPaired =
    Gen.frequency
        [ (1, pure LeadSpawns)
        , (3, ChildStops <$> child)
        , (2, LeadTriages <$> child)
        , (3, LeadReopens <$> child)
        ]
  where
    child = Gen.int (Range.linear 0 3)

-- | The lead's fan-out of one task, and each child's standing in its own log.
type Pair = (TaskWork, [(RunId, Standing)])

pairedStart :: Pair
pairedStart = (oneTask, [])

{- | The step's verdicts, the lead's then the child's, and the pair after it:
a step either side refuses is taken by neither, as a command folds both
before it writes either.
-}
paired ::
    Natural ->
    Pair ->
    Paired ->
    (Paired, Either Refusal TaskWork, Either Barred Pair)
paired n (fan, kids) step = case step of
    LeadSpawns ->
        let run = runId ("c" <> tshow n)
         in ( step
            , spawned (Stamp n) [] (childFor ("c" <> tshow n) t1) fan
            , Right (fan, kids <> [(run, RunActive)])
            )
    ChildStops i ->
        on
            i
            (\run -> handedBack run (Ended stop) fan)
            (transition (Stops (Gave <$> stop)))
    LeadTriages i -> on i (\run -> Right (triaged run fan)) Right
    LeadReopens i -> on i (\run -> resumed Max (Stamp n) run fan) (transition Reopens)
  where
    stop = Stop Replan "the lead died"
    on i lead child = case drop (i `mod` max 1 (length kids)) kids of
        (run, standing) : _ ->
            ( step
            , lead run
            , (\after -> (fan, [(r, if r == run then after else s) | (r, s) <- kids]))
                <$> child standing
            )
        [] ->
            (step, Left (WorkRefused (UnknownChild (runId "none") [])), Right (fan, kids))

-- | The pair after a step both sides take, and whether each took it.
taken ::
    Pair ->
    (Paired, Either Refusal TaskWork, Either Barred Pair) ->
    (Pair, Maybe (Paired, Bool, Bool))
taken now (step, lead, child) = case (lead, child) of
    (Right fan, Right (_, kids)) -> ((fan, kids), Just (step, True, True))
    _ -> (now, Just (step, isRight lead, isRight child))

-- | Each child the lead sees live while its log stands stopped, or the other way.
disagreeing :: Pair -> [RunId]
disagreeing (fan, kids) =
    [ run
    | (run, standing) <- kids
    , (run `elem` map (.child.run) (running fan)) /= (standing == RunActive)
    ]
