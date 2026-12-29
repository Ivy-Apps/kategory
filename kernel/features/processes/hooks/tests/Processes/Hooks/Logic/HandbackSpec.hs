module Processes.Hooks.Logic.HandbackSpec (spec) where

import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Span (unreported)
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handbacks.Api (Refusal (NoToken), RefusalCase (..), tokenWords)
import Processes.Hooks.Data.Derived.Call (Earlier (..), Origin (..))
import Processes.Hooks.Data.Derived.Job
import Processes.Hooks.Data.Stored.Observation (Observation (HandbackRefused))
import Processes.Hooks.Logic.Binding (SpanLink (..), slotOf)
import Processes.Hooks.Logic.Handback
import Processes.Hooks.Testlib.Fixtures (claudeOpened, explored, handedBack)
import Run.Event (Event (Observed))
import Shared.Stored.Id (AgentId (..), Key (..), SessionId (..), SpanId (..))
import Shared.Stored.Trigger (StartSource (..))
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the hooks" $ do
    describe "where a want goes" $ do
        let worker = AgentKey (AgentId "a2")
            slot = slotOf "/bindings" (SessionId "s") worker
            binding = runId "0a1b2c3d"
            spanHandback = SpanHandback "READY" unreported
        it "stashes an unbound worker's hand-back in its slot" $
            case slot of
                Just at -> delivery handedBack worker slot Nothing Nothing `shouldBe` Stash at
                Nothing -> expectationFailure "no slot for the worker"

        it "sends a bound worker's hand-back, and the session's own agent's, to the run" $
            [ delivery handedBack worker slot (Just binding) Nothing
            , delivery handedBack Main slot Nothing Nothing
            ]
                `shouldBe` [ToRun, ToRun]

        it
            "stashes another subagent's hand-back until its span is linked, not its binding"
            $ case slot of
                Just at ->
                    [ delivery spanHandback worker slot (Just binding) Nothing
                    , delivery spanHandback worker slot Nothing (Just spanLink)
                    ]
                        `shouldBe` [Stash at, ToRun]
                Nothing -> expectationFailure "no slot for the worker"

        it
            "sends an unbound worker's hand-back with no store to the run, which has none for it"
            $ delivery handedBack worker Nothing Nothing Nothing `shouldBe` ToRun

        it "never stashes a want that is no hand-back" $
            [ delivery want worker slot Nothing Nothing
            | want <-
                [ ResumeRun (claudeOpened Startup)
                , SpawnRole Nothing Nothing ByAgentCall EarlierAllowed
                , StartsSpan explored
                ]
            ]
                `shouldBe` [ToRun, ToRun, ToRun]

    describe "which run a want answers to" $ do
        let child = runId "1a2b3c4d"
            spawn = SpawnRole Nothing Nothing ByAgentCall EarlierAllowed
        it "sends a lead's hand-back to its span's run, not the run it leads" $
            wantRun handedBack (Just child) (Just child) (Just spanLink)
                `shouldBe` Just spanLink.run

        it "holds a lead's hand-back with no span linked yet in no run" $
            wantRun handedBack (Just child) (Just child) Nothing `shouldBe` Nothing

        it "sends a worker's hand-back, and a lead's other wants, to the bound run" $
            [ wantRun handedBack Nothing (Just child) (Just spanLink)
            , wantRun handedBack (Just (runId "2a3b4c5d")) (Just child) (Just spanLink)
            , wantRun spawn (Just child) (Just child) (Just spanLink)
            ]
                `shouldBe` [Just child, Just child, Just child]

    describe "a refused hand-back's verdict" $ do
        let refusedBy key =
                Observed (HandbackRefused key (AgentRole "implementer") Nothing NoToken "done")
            keys = [Main, AgentKey (AgentId "a1"), AgentKey (AgentId "a2")]
        it "denies iff line 1 has no token and the log holds no refusal of this agent" $
            hedgehog $ do
                key <- forAll (Gen.element keys)
                earlier <- forAll (Gen.list (Range.linear 0 4) (Gen.element keys))
                refusal <- forAll Gen.enumBounded
                (handbackVerdict key (map refusedBy earlier) refusal /= LetThrough)
                    === (refusal == NoTokenCase && key `notElem` earlier)

        it "tells the worker to hand back again with a token" $
            case handbackVerdict Main [] NoTokenCase of
                DenyOnce why ->
                    filter (not . (`Text.isInfixOf` why)) ("Hand back again" : tokenWords)
                        `shouldBe` []
                LetThrough -> expectationFailure "a first hand-back with no token is let through"

-- | The span a hand-back closes, in the run that spawned its agent.
spanLink :: SpanLink
spanLink = SpanLink (runId "0a1b2c3d") (SpanId 3)
