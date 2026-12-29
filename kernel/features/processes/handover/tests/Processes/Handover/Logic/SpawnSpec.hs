module Processes.Handover.Logic.SpawnSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Event (EngineEvent (..))
import Engine.Run.Stored.Span (SpanOrigin (..))
import Facts.Workgraph.Api (WorkgraphEvent (..))
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handover.Data.Derived.Drain
import Processes.Handover.Data.Stored.SelfResume (SpawnRefusal (..))
import Processes.Handover.Logic.Spawn
import Processes.Handover.Testlib.RelayGen (drainStarted, genLog, numbered)
import Run.Event (Event (..))
import Run.Testlib.SpanLines (leadSpan, leadSpawn)
import Shared.Stored.Id (SpanId (..), TaskRef (..))
import Shared.Testlib.IdGen (genTaskId, genTaskRef)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Handover.Logic.Spawn" $ do
    describe "handover mode" $ do
        it "allows a researcher and refuses every other role in handover mode"
            . hedgehog
            $ do
                handing <- forAll (Gen.element [Drains, HandedOn])
                leadsAtWork <- forAll (Gen.integral (Range.linear 0 20))
                role <- forAll (Gen.maybe genRole)
                cover 10 "a researcher" (role == Just researcher)
                (heldRefusal <$> spawnRefusal (HandsOver handing) OwesNone leadsAtWork role)
                    === if role == Just researcher then Nothing else Just Draining

        it "lets a drain that owes a spawn spawn any role, below the cap" . hedgehog $ do
            leadsAtWork <- forAll (Gen.integral (Range.linear 0 9))
            role <- forAll (Gen.maybe genRole)
            owed <- forAll genOwes
            spawnRefusal (HandsOver Drains) owed leadsAtWork role === Nothing
            (heldRefusal <$> spawnRefusal (HandsOver HandedOn) owed leadsAtWork role)
                === if role == Just researcher then Nothing else Just Draining

    describe "owing" $ do
        it
            "owes a spawn per task recorded spawning before the drain, oldest first, less the lead's spawns, never one recorded since"
            . hedgehog
            $ do
                events <- forAll genLog
                recorded <- forAll (Gen.list (Range.linear 0 4) genTaskRef)
                spawnedBefore <- forAll (Gen.int (Range.linear 0 4))
                recordedSince <- forAll (Gen.int (Range.linear 0 4))
                spawnedSince <- forAll (Gen.int (Range.linear 0 4))
                task <- forAll genTaskRef
                role <- forAll genOtherRole
                let records = map (OfWorkgraph . Spawning)
                    spawns n = replicate n (leadSpawn role)
                    logged =
                        events
                            <> records recorded
                            <> spawns spawnedBefore
                            <> [drainStarted]
                            <> records (replicate recordedSince task)
                            <> spawns spawnedSince
                    unpaid = drop (spawnedBefore + spawnedSince) (map (.task) recorded)
                cover 10 "owes" (not (null unpaid))
                owedIn logged === maybe OwesNone Owes (NonEmpty.nonEmpty unpaid)

        it "still owes a spawn after a researcher's spawn: it pays no debt" . hedgehog $ do
            events <- forAll genLog
            task <- forAll genTaskRef
            owedIn
                (events <> [OfWorkgraph (Spawning task), drainStarted, leadSpawn researcher])
                === Owes (task.task :| [])

        it "still owes a spawn after a continuation of the lead's span: it is no spawn"
            . hedgehog
            $ do
                events <- forAll genLog
                task <- forAll genTaskRef
                role <- forAll genOtherRole
                let continuation = leadSpan (Continues (SpanId 1)) role
                owedIn (events <> [OfWorkgraph (Spawning task), drainStarted, continuation])
                    === Owes (task.task :| [])

        it "owes nothing once a restart freed the tasks" . hedgehog $ do
            events <- forAll genLog
            task <- forAll genTaskRef
            owedIn
                (events <> [OfWorkgraph (Spawning task), OfEngine Restarted, drainStarted])
                === OwesNone

    describe "the 10x cap" $ do
        it "refuses a child lead past 10 at work, and no other role" . hedgehog $ do
            leadsAtWork <- forAll (Gen.integral (Range.linear 0 20))
            role <- forAll genRole
            owed <- forAll (Gen.choice [genOwes, pure OwesNone])
            cover 10 "at the cap" (leadsAtWork >= maxChildLeads)
            (heldRefusal <$> spawnRefusal Leads owed leadsAtWork (Just role))
                === if role == AgentRole "engineer" && leadsAtWork >= maxChildLeads
                    then Just AtCap
                    else Nothing
  where
    owedIn = owing Nothing . numbered

-- | A drain that owes one to three spawns.
genOwes :: Gen Owing
genOwes = Owes <$> Gen.nonEmpty (Range.linear 1 3) genTaskId

-- | Any role but a researcher, whose spawn pays no debt.
genOtherRole :: Gen AgentRole
genOtherRole = Gen.filter (/= researcher) genRole

genRole :: Gen AgentRole
genRole =
    AgentRole
        <$> Gen.element
            [ "engineer"
            , "implementer"
            , "fixer"
            , "reviewer"
            , "review-lead"
            , "refactorer"
            , "checker"
            , "qa-runner"
            , "researcher"
            ]

researcher :: AgentRole
researcher = AgentRole "researcher"
