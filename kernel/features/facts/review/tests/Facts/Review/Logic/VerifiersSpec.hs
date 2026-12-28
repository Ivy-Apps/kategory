module Facts.Review.Logic.VerifiersSpec (spec) where

import Data.Either (fromRight)
import Data.Foldable (for_, toList)
import Data.List (mapAccumL, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Plan.Work (AsSpan (..), Ending (..), Kind (..))
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Event (EngineEvent (Started))
import Engine.Run.Stored.Span (SpanEnding (WithHandback), Told (Rejected))
import Facts.Review.Data.Derived.Verification (GroupStanding (..))
import Facts.Review.Data.Derived.Work (VerifierWork)
import Facts.Review.Data.Stored.Event (
    ReviewEvent (VerifierPlanted, VerifiersPastCap),
 )
import Facts.Review.Data.Stored.Finding (
    Category (..),
    Confidence (..),
    Decision (..),
    DropReason (..),
    FindingId,
    Severity (..),
 )
import Facts.Review.Data.Stored.Verification (VerifierGroup (..))
import Facts.Review.Logic.Verifiers qualified as Verifier
import Facts.Review.Testlib.FindingGen (genCategory, genFindingId, genSeverity)
import Facts.Review.Testlib.Fixtures qualified as Review
import Hedgehog (Gen, PropertyT, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Run.Event (Event (OfEngine, OfReview))
import Run.Fold (replay)
import Run.State (RunState (..))
import Run.Testlib.EditEvents (groupsPlanted, groupsReplanted)
import Run.Testlib.LogLines (logOf, start)
import Run.Testlib.RunGen (g)
import Shared.Stored.Fuel (Fuel (..), atFuel, monotone)
import Shared.Stored.Id (SpanId (..))
import Shared.Stored.StepArtifact (knownNonBlank)
import Shared.Stored.Words (tshow)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Review.Logic.Verifiers" $ do
    describe "verifyGroups" $ do
        it "puts each kept finding in exactly one group, worst first, then by id"
            . hedgehog
            $ do
                decisions <- forAll genDecisions
                let grouped = foldMap toList (Verifier.verifyGroups decisions)
                    severityOf = severityIn decisions
                    inOrder earlier later = case compare (severityOf earlier) (severityOf later) of
                        GT -> True
                        EQ -> earlier < later
                        LT -> False
                sort grouped === sort (map fst (keptOf decisions))
                [ pair
                  | pair@(earlier, later) <- zip grouped (drop 1 grouped)
                  , not (inOrder earlier later)
                  ]
                    === []

        it
            "gives each Blocker and Major its own group, and batches Minor and Nit up to 25"
            . hedgehog
            $ do
                decisions <- forAll genDecisions
                let blocking = (`elem` [Just Blocker, Just Major]) . severityIn decisions
                for_ (Verifier.verifyGroups decisions) $ \findings -> case filter blocking (toList findings) of
                    [] -> assert (length findings <= Verifier.minorBatch)
                    _ -> length findings === 1

        it "batches 26 Minor findings as 25 then 1, after the Blocker" $
            map
                length
                (Verifier.verifyGroups (keeping ((Blocker, 1) : [(Minor, n) | n <- [2 .. 27]])))
                `shouldBe` [1, 25, 1]

    describe "planting" $ do
        it
            "plants groups within the cap and logs the rest past it, a partition of the kept set"
            . hedgehog
            $ do
                fuel <- forAll Gen.enumBounded
                decisions <- forAll genDecisions
                let events = groupsPlanted fuel decisions Work.empty
                    planted = [findings | OfReview (VerifierPlanted _ findings) <- events]
                    past = concat [toList findings | OfReview (VerifiersPastCap findings) <- events]
                assert
                    ( length planted
                        <= fromIntegral (atFuel fuel Verifier.verifierKind.runsAs.perPlan)
                    )
                sort (foldMap toList planted <> past) === sort (map fst (keptOf decisions))
                [n | OfReview (VerifierPlanted (VerifierGroup n) _) <- events]
                    === [1 .. fromIntegral (length planted)]

        it "past 8 groups at Low, logs the rest as past the cap" $
            ( length [() | OfReview (VerifierPlanted _ _) <- planting9]
            , [findings | OfReview (VerifiersPastCap findings) <- planting9]
            )
                `shouldBe` (8, [fid 9 :| []])

        it
            "plants again only the findings no group took, numbered past the groups before"
            $ let first = groupsPlanted Max (keeping [(Blocker, 1)]) Work.empty
                  again = groupsPlanted Max (keeping [(Blocker, 1), (Major, 2)]) (folded first)
               in again `shouldBe` [OfReview (VerifierPlanted (VerifierGroup 2) (fid 2 :| []))]

    describe "caps" $
        it "law: each cap is monotone in Fuel" $
            [ cap.name
            | cap <- Work.spanCaps Verifier.verifierKind
            , not (monotone (<=) cap.limit)
            ]
                `shouldBe` []

    describe "standings" $ do
        it "stands each finding by its group, or by the cap" $
            let standsAfter ops finding =
                    Map.lookup finding . standings . moved ops $ folded planting9
             in ( standsAfter [] (fid 1)
                , standsAfter [Start 1, End 1 Completed] (fid 1)
                , standsAfter [Start 1, End 1 Failed] (fid 1)
                , standsAfter [Start 1, End 1 Failed, Start 1, End 1 Failed] (fid 1)
                , standsAfter [Start 1, Start 1] (fid 1)
                , standsAfter [] (fid 9)
                , standsAfter [] (fid 10)
                )
                    `shouldBe` ( Just Open
                               , Just Settled
                               , Just Open
                               , Just Settled
                               , Just Open
                               , Just PastCap
                               , Nothing
                               )

        it "stands a finding planted again by its latest group" $
            let spent = moved [Start 1, End 1 Failed, Start 1, End 1 Failed] (folded planting9)
                again = moved [Plant 10 [1]] spent
             in ( Map.lookup (fid 1) (standings again)
                , Map.lookup (fid 1) (standings (moved [Start 10, End 10 Completed] again))
                )
                    `shouldBe` (Just Open, Just Settled)

        it "law: no event but a plant brings a finding back to Open or pending"
            . hedgehog
            $ do
                ops <- forAll (Gen.list (Range.linear 0 30) genOp)
                let steps = scanl (flip step) Work.empty ops
                for_ (zip3 ops steps (drop 1 steps)) $ \(op, before, after) -> case op of
                    Plant _ _ -> pure ()
                    Cap _ -> unworse before after
                    Start _ -> unworse before after
                    End _ _ -> unworse before after
                    Restart -> unworse before after

    describe "replanting" $ do
        it
            "plants a Blocker its spent group left with no verdict again, past the groups"
            $ replantingThree Set.empty (spendsLast 1 atThree)
                `shouldBe` [OfReview (VerifierPlanted (VerifierGroup 4) (fid 1 :| []))]

        it "plants a Major so too" $
            replantingThree Set.empty (spendsLast 2 atThree)
                `shouldBe` [OfReview (VerifierPlanted (VerifierGroup 4) (fid 2 :| []))]

        it "plants no finding that has a verdict" $
            replantingThree (Set.singleton (fid 1)) (spendsLast 1 atThree) `shouldBe` []

        it "plants a Minor its spent batch left with no verdict again, in a fresh batch" $
            replantingThree Set.empty (spendsLast 3 atThree)
                `shouldBe` [OfReview (VerifierPlanted (VerifierGroup 4) (fid 3 :| []))]

        it "plants nothing for a group that settled before the event" $
            let (_, spent) = spendsLast 1 atThree
             in replantingThree Set.empty (spent, moved [Start 2] spent) `shouldBe` []

        it "plants a finding again only once" $
            let again = replanted (spendsLast 1 atThree)
             in replantingThree Set.empty (spendsLast 4 again) `shouldBe` []

        it "plants nothing past the cap" $
            uncurry
                (groupsReplanted Low blockerAndMajors Set.empty)
                (spendsLast 1 (folded planting9))
                `shouldBe` []

        it
            "plants only Minor and worse findings with no verdict, never a Nit, at most twice each, within the cap, and once folded no more"
            . hedgehog
            $ do
                fuel <- forAll Gen.enumBounded
                severities <- forAll (Gen.list (Range.linear 1 12) genSeverity)
                verified <- forAll (Set.fromList . map fid <$> Gen.subsequence [1 .. 12])
                ops <- forAll (Gen.list (Range.linear 0 60) genSpanOp)
                let decisions = keeping (zip severities [1 ..])
                    replants = groupsReplanted fuel decisions verified
                    -- Each op as the fold takes it, then the plants it brings, as the shell writes them.
                    run before op =
                        let after = step op before
                            planted = folded' after (replants before after)
                         in (planted, (before, after, planted))
                    start' = folded (groupsPlanted fuel decisions Work.empty)
                    trace = snd (mapAccumL run start' ops)
                cover
                    5
                    "plants a finding again"
                    (any (\(_, after, planted) -> after /= planted) trace)
                for_ trace $ \(before, after, planted) -> do
                    [ finding
                      | OfReview (VerifierPlanted _ findings) <- replants before after
                      , finding <- toList findings
                      , Set.member finding verified
                            || severityIn decisions finding < Just Minor
                      ]
                        === []
                    replants before planted === []
                    assert
                        ( length (Work.nodesOf Verifier.verifierKind planted)
                            <= fromIntegral (atFuel fuel Verifier.verifierKind.runsAs.perPlan)
                        )
                    assert (all (<= 2) (groupsPerFinding planted))

    describe "a group whose findings all have a verdict" $ do
        let again = replanted (spendsLast 1 atThree)
            groupsOf = map (\(VerifierGroup n) -> n)
        it "is sent no worker" $
            ( groupsOf (map (.group) (Verifier.sendableGroups Max Set.empty again))
            , groupsOf
                (map (.group) (Verifier.sendableGroups Max (Set.singleton (fid 1)) again))
            )
                `shouldBe` ([2, 3, 4], [2, 3])

        it "is not waited on" $
            ( groupsOf (Verifier.unsettledGroups Max Set.empty again)
            , groupsOf (Verifier.unsettledGroups Max (Set.singleton (fid 1)) again)
            )
                `shouldBe` ([2, 3, 4], [2, 3])

    describe "lastRejection" $ do
        it "gives a group planted again the rejection its finding's earlier group left" $
            Verifier.lastRejection (VerifierGroup 4) (replanted rejectedSpend)
                `shouldBe` Just (knownNonBlank noVerdict)

        it "gives a group its own rejection over its finding's earlier group's" $
            let own = rejectedBy 4 "a misquote" . moved [Start 4] $ replanted rejectedSpend
             in Verifier.lastRejection (VerifierGroup 4) own
                    `shouldBe` Just (knownNonBlank "a misquote")

    describe "over the run's log" $
        it "folds plants and the cap into the run's verifiers" $
            standings . (.verifiers)
                <$> replay
                    g
                    ( logOf
                        ( OfEngine (Started start)
                            :| [ OfReview (VerifierPlanted (VerifierGroup 1) (fid 1 :| []))
                               , OfReview (VerifiersPastCap (fid 2 :| []))
                               ]
                        )
                    )
                `shouldBe` Right (Map.fromList [(fid 1, Open), (fid 2, PastCap)])

-- | One Blocker and eight Majors at Low: the ninth group is past the cap of 8.
planting9 :: [Event]
planting9 = groupsPlanted Low blockerAndMajors Work.empty

blockerAndMajors :: Map FindingId Decision
blockerAndMajors = keeping ((Blocker, 1) : [(Major, n) | n <- [2 .. 9]])

-- | A Blocker, a Major and a Minor, each in its group at Max.
threeKept :: Map FindingId Decision
threeKept = keeping [(Blocker, 1), (Major, 2), (Minor, 3)]

atThree :: VerifierWork
atThree = folded (groupsPlanted Max threeKept Work.empty)

-- | The plants again of 'threeKept' at Max as the work moved from the first to the second.
replantingThree :: Set FindingId -> (VerifierWork, VerifierWork) -> [Event]
replantingThree verified (before, after) =
    groupsReplanted Max threeKept verified before after

-- | The work after the move, with the plants it brings, no finding having a verdict.
replanted :: (VerifierWork, VerifierWork) -> VerifierWork
replanted spend@(_, after) = folded' after (replantingThree Set.empty spend)

-- | The work before and after the event that ends the group's second failed worker.
spendsLast :: Integer -> VerifierWork -> (VerifierWork, VerifierWork)
spendsLast n work =
    let before = moved [Start n, End n Failed, Start n] work
     in (before, moved [End n Failed] before)

-- | 'spendsLast' of the Blocker's group in 'atThree', each worker's hand-back rejected.
rejectedSpend :: (VerifierWork, VerifierWork)
rejectedSpend =
    let before = moved [Start 1] . rejectedBy 1 noVerdict . moved [Start 1] $ atThree
     in (before, rejectedBy 1 noVerdict before)

noVerdict :: Text
noVerdict = "no verdict for 1.blockers.1"

-- | The group's running worker handed back, and the kernel rejected it so.
rejectedBy :: Integer -> Text -> VerifierWork -> VerifierWork
rejectedBy n why =
    Verifier.groupEnded
        (VerifierGroup (fromInteger n))
        (WithHandback (Rejected (knownNonBlank why)) "")

-- | How many groups hold each planted finding.
groupsPerFinding :: VerifierWork -> Map FindingId Int
groupsPerFinding work =
    Map.fromListWith
        (+)
        [ (finding, 1)
        | node <- Work.nodesOf Verifier.verifierKind work
        , finding <- toList node.findings
        ]

standings :: VerifierWork -> Map FindingId GroupStanding
standings = Verifier.standings Max

-- | Each finding that stood before stands no worse after.
unworse :: VerifierWork -> VerifierWork -> PropertyT IO ()
unworse before after =
    for_ (Map.toList (standings before)) $ \(finding, was) ->
        assert (noWorse was (Map.lookup finding (standings after)))

-- | True when a finding that stood so stands now no worse: never back to Open, never pending again.
noWorse :: GroupStanding -> Maybe GroupStanding -> Bool
noWorse was now = case (was, now) of
    (_, Nothing) -> False
    (Open, Just _) -> True
    (PastCap, Just Open) -> False
    (PastCap, Just _) -> True
    (Settled, Just Settled) -> True
    (Settled, Just _) -> False

-- | What can happen to verifier work: a plant, a cap, a worker's start or end, a restart.
data Op
    = Plant Integer [Integer]
    | Cap [Integer]
    | Start Integer
    | End Integer Ending
    | Restart
    deriving stock (Show)

genOp :: Gen Op
genOp =
    Gen.choice
        [ Plant <$> small <*> Gen.list (Range.linear 0 3) small
        , Cap <$> Gen.list (Range.linear 0 3) small
        , Start <$> small
        , End <$> small <*> Gen.element [Completed, Failed, HandedOver]
        , pure Restart
        ]
  where
    small = Gen.integral (Range.linear 1 4)

-- | A worker's start or end on one of a few groups, most ends failed.
genSpanOp :: Gen Op
genSpanOp =
    Gen.choice
        [ Start <$> small
        , End
            <$> small
            <*> Gen.frequency [(3, pure Failed), (1, Gen.element [Completed, HandedOver])]
        ]
  where
    small = Gen.integral (Range.linear 1 6)

-- | An op as the fold would take it: a span refused moves nothing.
step :: Op -> VerifierWork -> VerifierWork
step op work = case op of
    Plant n (f : fs) ->
        Verifier.groupPlanted
            0
            (VerifierGroup (fromInteger n))
            (fid f :| map fid fs)
            work
    Plant _ [] -> work
    Cap (f : fs) -> Verifier.pastCapped (fid f :| map fid fs) work
    Cap [] -> work
    Start n -> Verifier.groupSpanned Max (group n) (SpanId (fromInteger n)) work
    End n ending ->
        fromRight work $
            Work.ended
                Verifier.verifierKind
                (group n)
                (Work.versionOf work (group n))
                ending
                work
    Restart -> Work.restarted work
  where
    group = VerifierGroup . fromInteger

moved :: [Op] -> VerifierWork -> VerifierWork
moved ops work = foldl (flip step) work ops

-- | The events of a planting, as the fold takes them.
folded :: [Event] -> VerifierWork
folded = folded' Work.empty

folded' :: VerifierWork -> [Event] -> VerifierWork
folded' = foldl take'
  where
    take' work = \case
        OfReview (VerifierPlanted group findings) -> Verifier.groupPlanted 0 group findings work
        OfReview (VerifiersPastCap findings) -> Verifier.pastCapped findings work
        _ -> work

genDecisions :: Gen (Map FindingId Decision)
genDecisions =
    Map.fromList
        <$> Gen.list (Range.linear 0 70) ((,) <$> genFindingId <*> genDecision)
  where
    genDecision =
        Gen.frequency
            [ (6, Kept <$> genSeverity <*> genCategory)
            , (1, pure (Dropped Refuted))
            ]

keptOf :: Map FindingId Decision -> [(FindingId, Severity)]
keptOf decisions = [(finding, severity) | (finding, Kept severity _) <- Map.toList decisions]

-- | The severity the finding was kept at, if it was kept.
severityIn :: Map FindingId Decision -> FindingId -> Maybe Severity
severityIn decisions finding = lookup finding (keptOf decisions)

-- | Kept findings of these severities, by number.
keeping :: [(Severity, Integer)] -> Map FindingId Decision
keeping kept = Map.fromList [(fid n, Kept severity (Bug Confirmed)) | (severity, n) <- kept]

fid :: Integer -> FindingId
fid n = Review.findingId ("1.blockers." <> tshow n)
