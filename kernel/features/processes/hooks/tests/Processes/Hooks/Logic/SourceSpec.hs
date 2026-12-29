module Processes.Hooks.Logic.SourceSpec (spec) where

import Data.Foldable (for_)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Facts.Review.Api (Outcome (FixDone))
import Processes.Handbacks.Api (Refusal (NoToken))
import Processes.Handover.Api (SelfResume (DrainFinished))
import Processes.Hooks.Data.Derived.Call
import Processes.Hooks.Data.Stored.Observation (Observation (HandbackRefused))
import Processes.Hooks.Logic.Binding (SpanLink (..))
import Processes.Hooks.Logic.Source
import Processes.Hooks.Testlib.Fixtures (fixerAgent)
import Run.Event (Envelope (..), Source (..), stepTook)
import Run.Testlib.LogLines (line, started)
import Shared.Stored.Id (
    AgentId (..),
    Digest (..),
    Key (..),
    SessionId (..),
    SpanId (..),
 )
import Shared.Stored.QId (QId (..))
import Shared.Testlib.Spelled (oneLine, run, runId)
import Shared.Testlib.TaskFixtures (commit)
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe)

spec :: Spec
spec = describe "the hooks" $ do
    describe "hook record ids" $ do
        let ids =
                take 2 . hookSources run fixerAgent (AgentRole "fixer")
        it "differ between hand-backs" $
            ids "READY" `shouldNotBe` ids "READY abc"

        it "differ between one call's records" $
            nub (ids "READY") `shouldBe` ids "READY"

        describe "never change, for a stored one would no longer match" $
            for_ hookIds $ \(record, sources, digests) ->
                it record $ sources `shouldBe` map (Hook . Digest) digests

        it "keys an archived session's end on the session and the time to its fraction" $
            archivedInput
                (SessionId "s1")
                (UTCTime (fromGregorian 2026 1 2) 11045.5)
                `shouldBe` "chief archive s1 2026-01-02 03:04:05.5 UTC"

    describe "a hand-back logged already" $ do
        let sources = hookSources run fixerAgent (AgentRole "fixer") "READY"
            -- The fixer's done, as the hook records it under its record's id.
            hooked n = case line 1 (stepTook (FixDone commit)) of
                Envelope _ seq' ts ofRun at session done -> Envelope (sources !! n) seq' ts ofRun at session done
            logWith = loggedAlready . (line 0 started :|)
        it "is the one whose first record the log holds" $
            logWith [hooked 0] sources `shouldBe` True

        it "is not one whose records the log lacks, or holds only past the first" $
            map (`logWith` sources) [[], [hooked 1]] `shouldBe` [False, False]

{- | Each hook record's ids for fixed inputs, taken from main at 92817757. The
logs hold ids made this way, so a red row is a bug in the code, never a digest
to update.
-}
hookIds :: [(String, [Source], [Text])]
hookIds =
    [
        ( "hand-back"
        , take
            2
            ( hookSources
                lead
                (Agent (Just worker) (Just fixerRole) Nothing)
                fixerRole
                "READY"
            )
        , ["cc586486ce70b46f", "cc586386ce70b2bc"]
        )
    ,
        ( "hand-back of no named agent"
        , take
            1
            (hookSources lead (Agent Nothing (Just fixerRole) Nothing) fixerRole "READY")
        , ["c245d3e39b80ebdd"]
        )
    ,
        ( "hand-back refused"
        , [handbackRefusedSource lead (Just worker) fixerRole "done"]
        , ["0db0488c847945d9"]
        )
    ,
        ( "hand-back refused of no named agent"
        , [handbackRefusedSource lead Nothing fixerRole "done"]
        , ["7358504b29649693"]
        )
    , ("span started", [spanStartedSource lead call], ["f2fb7f7ccd54d1cc"])
    , ("span ended", [spanEndedSource lead spanned], ["ab924edaa9439cc1"])
    , ("span replaced", [spanReplacedSource lead spanned], ["0be829876e9092eb"])
    ,
        ( "span continued"
        , [spanContinuedSource lead worker spanned]
        , ["a110519741b0042c"]
        )
    ,
        ( "self-resume step"
        , [selfResumeSource lead (Just call) DrainFinished]
        , ["e116319326e314f3"]
        )
    ,
        ( "observation of a call"
        ,
            [ observedSource
                lead
                (Just call)
                (HandbackRefused Main fixerRole Nothing NoToken "done")
            ]
        , ["5d5150896922ef8c"]
        )
    , ("chief's message sent", [chiefSentSource lead call], ["f189d01659506059"])
    , ("slice sent", [sliceSentSource lead call], ["5862fe5cc7e4fc01"])
    , ("slice stopped", [sliceStoppedSource lead spanned], ["81bd13a2bac792a2"])
    ,
        ( "observations of a hook's input"
        , take 2 (observedInputSources "{}")
        , ["b7c8825f9eb36b9f", "bddf51f760778c12"]
        )
    , ("agent ended", [agentEndedSource lead worker], ["db8ffa997585e2ae"])
    , ("agent returned", [agentReturnedSource lead worker], ["aef9f92eb2c08d1d"])
    ,
        ( "span bound"
        , [spanBoundSource (SpanLink lead spanned) worker]
        , ["dd2b2747980a6bd7"]
        )
    , ("agent gone", [goneSource child 9], ["b809d05a199cd81d"])
    ,
        ( "hand-back up"
        , take 2 (handedUpSources child "7")
        , ["5c0e8dbced9b99d4", "5c0e8ebced9b9b87"]
        )
    , ("answer down", [answeredDownSource link qid], ["b1a9d6b0856aaf5f"])
    ,
        ( "park down"
        , [parkedDownSource link qid (oneLine "later")]
        , ["f4cbab249e579702"]
        )
    , ("child spawned", [childSpawnedSource link], ["e9c6ef2a1d105b66"])
    , ("child reopened", [childReopenedSource link (Just 12)], ["405b9c083db1036b"])
    ,
        ( "child reopened with no stop"
        , [childReopenedSource link Nothing]
        , ["06d57950440f5af6"]
        )
    ]
  where
    lead = runId "r7f2"
    worker = AgentId "a1"
    fixerRole = AgentRole "fixer"
    call = ToolCallId "call_1"
    spanned = SpanId 4
    child = runId "c1"
    link = ParentChild {parent = lead, child}
    qid = QId child 3
