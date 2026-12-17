-- | Which open worker's job an agent at its start, or a worker's own @--self@, holds.
module State.Run.JobSpec (spec) where

import Data.List (nub)
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Hedgehog (Gen, assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Category.Flow (AgentRole (..))
import State.Category.Step (StateName (..))
import State.Run.EventGen (sliceId)
import State.Run.Fold (Worker (..), WorkerNode (..))
import State.Run.Id (SpanId (..))
import State.Run.Job
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Run.Job" $ do
    describe "an open worker's job" $ do
        it "is its slice, its reviewer's, or the step its role runs where the run is" $
            jobsOf
                (\role -> if role == researcher then Just (StateName "research") else Nothing)
                [ Worker implementer implementer 4 (OnSlice (sliceId "s1"))
                , Worker researcher researcher 5 OnNoNode
                , Worker fixer fixer 6 OnNoNode
                ]
                `shouldBe` [ Job (SpanId 4) implementer (Just (OfSlice (sliceId "s1")))
                           , Job (SpanId 5) researcher (Just (Section (StateName "research")))
                           , Job (SpanId 6) fixer Nothing
                           ]

    describe "the job an agent starting holds" $ do
        it "is the one open span of its role no other agent holds" $
            starting implementer (Set.singleton (SpanId 4)) Unprompted twoSlices
                `shouldSatisfy` \case
                    OneJob job -> job.spanId == SpanId 5
                    _ -> False

        it "is none of two spans of its role both unheld" $
            starting implementer mempty Unprompted twoSlices `shouldSatisfy` \case
                Jobs {} -> True
                _ -> False

        it "is none where no span of its role is open" $
            starting fixer mempty Unprompted twoSlices `shouldBe` NoJob

        it "binds each span to at most one agent, however agents start" . hedgehog $ do
            jobs <- forAll genJobs
            arrivals <- forAll (Gen.list (Range.linear 0 8) genRole)
            let taken = snd (foldl' start (mempty, []) arrivals)
                start (held, took) role = case starting role held Unprompted jobs of
                    OneJob job -> (Set.insert job.spanId held, job.spanId : took)
                    NoJob -> (held, took)
                    Jobs {} -> (held, took)
            assert (nub taken == taken)

        it "is the span its prompt briefed, of two of its role open" $
            starting implementer mempty (Briefed (Set.singleton (SpanId 5))) twoSlices
                `shouldBe` OneJob (Job (SpanId 5) implementer (Just (OfSlice (sliceId "s2"))))

        it
            "is the newest of the spans its prompt briefed, past an older one a failed spawn left open"
            $ starting
                implementer
                mempty
                (Briefed (Set.fromList [SpanId 4, SpanId 5]))
                twoSlices
                `shouldBe` OneJob (Job (SpanId 5) implementer (Just (OfSlice (sliceId "s2"))))

        it
            "is none when its prompt briefed no open span of its role, though one is open"
            $ starting researcher mempty (Briefed (Set.singleton (SpanId 4))) twoSlices
                `shouldBe` NoJob

        it
            "binds distinct agents to distinct spans their prompt briefed, however they start"
            . hedgehog
            $ do
                jobs <- forAll genJobs
                arrivals <-
                    forAll (Gen.list (Range.linear 0 8) ((,) <$> genRole <*> genBriefs jobs))
                let took = snd (foldl' start (mempty, []) arrivals)
                    start (held, taken) (role, briefs) = case starting role held (Briefed briefs) jobs of
                        OneJob job -> (Set.insert job.spanId held, (job, briefs) : taken)
                        NoJob -> (held, taken)
                        Jobs {} -> (held, taken)
                assert (unique (map ((.spanId) . fst) took))
                assert (all (\(job, briefs) -> Set.member job.spanId briefs) took)

    describe "the job --self holds" $ do
        it "is each one with a part to print, of any role" . hedgehog $ do
            jobs <- forAll genJobs
            let listed = case briefed jobs of
                    NoJob -> []
                    OneJob one -> [one]
                    Jobs first second rest -> first : second : rest
            length listed === length (filter (isJust . (.part)) jobs)
  where
    implementer = AgentRole "implementer"
    researcher = AgentRole "researcher"
    fixer = AgentRole "fixer"
    twoSlices =
        [ Job (SpanId 4) implementer (Just (OfSlice (sliceId "s1")))
        , Job (SpanId 5) implementer (Just (OfSlice (sliceId "s2")))
        , Job (SpanId 6) researcher (Just (Section (StateName "research")))
        ]
    unique xs = nub xs == xs
    -- Some of these jobs' spans, as one prompt briefs them.
    genBriefs :: [Job] -> Gen (Set.Set SpanId)
    genBriefs jobs = Set.fromList <$> Gen.subsequence (map (.spanId) jobs)
    genRole :: Gen AgentRole
    genRole = Gen.element [implementer, researcher, fixer]
    -- Open spans, each its own seq.
    genJobs :: Gen [Job]
    genJobs = do
        roles <- Gen.list (Range.linear 0 6) genRole
        parts <-
            traverse
                ( const
                    (Gen.maybe (Gen.element [OfSlice (sliceId "s1"), Section (StateName "research")]))
                )
                roles
        pure (zipWith3 Job (map SpanId [2 ..]) roles parts)
