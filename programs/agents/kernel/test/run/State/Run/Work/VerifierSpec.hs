module State.Run.Work.VerifierSpec (spec) where

import Data.Either (fromRight)
import Data.Foldable (for_, toList)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Hedgehog (Gen, PropertyT, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Category.Fuel (Fuel (..), atFuel, monotone)
import State.Review.Finding (
    Category (..),
    Confidence (..),
    Decision (..),
    DropReason (..),
    FindingId,
    Severity (..),
 )
import State.Review.FindingGen (genCategory, genFindingId, genSeverity)
import State.Review.Fixtures qualified as Review
import State.Review.Verification (GroupStanding (..), VerifierGroup (..))
import State.Run.Event (
    Event (Started, VerifierPlanted, VerifiersPastCap),
    SpanEnding (WithHandback),
    SpanId (..),
    Told (Rejected),
 )
import State.Run.EventGen (logOf, start)
import State.Run.Fold (RunState (..), replay)
import State.Run.RunGen (g)
import State.Run.Work (AsSpan (..), Ending (..), Kind (..))
import State.Run.Work qualified as Work
import State.Run.Work.Verifier (VerifierWork)
import State.Run.Work.Verifier qualified as Verifier
import State.Show (tshow)
import State.Step.Artifact (knownNonBlank)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Run.Work.Verifier" $ do
    describe "verifyGroups" $ do
        it "puts each kept finding in exactly one group, worst first, then by id"
            . hedgehog
            $ do
                decisions <- forAll genDecisions
                let grouped = concatMap toList (Verifier.verifyGroups decisions)
                    severityOf finding = Map.lookup finding (Map.fromList (keptOf decisions))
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
                let severityOf finding = Map.lookup finding (Map.fromList (keptOf decisions))
                    blocking = (`elem` [Just Blocker, Just Major]) . severityOf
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
                let events = Verifier.planting fuel decisions Work.empty
                    planted = [findings | VerifierPlanted _ findings <- events]
                    past = concat [toList findings | VerifiersPastCap findings <- events]
                assert
                    (length planted <= fromIntegral (atFuel fuel Verifier.kind.runsAs.perPlan))
                sort (concatMap toList planted <> past) === sort (map fst (keptOf decisions))
                [n | VerifierPlanted (VerifierGroup n) _ <- events]
                    === [1 .. fromIntegral (length planted)]

        it "past 8 groups at Low, logs the rest as past the cap" $
            ( length [() | VerifierPlanted _ _ <- planting9]
            , [findings | VerifiersPastCap findings <- planting9]
            )
                `shouldBe` (8, [fid 9 :| []])

        it
            "plants again only the findings no group took, numbered past the groups before"
            $ let first = Verifier.planting Max (keeping [(Blocker, 1)]) Work.empty
                  again = Verifier.planting Max (keeping [(Blocker, 1), (Major, 2)]) (folded first)
               in again `shouldBe` [VerifierPlanted (VerifierGroup 2) (fid 2 :| [])]

    describe "caps" $
        it "law: each cap is monotone in Fuel" $
            [cap.name | cap <- Work.spanCaps Verifier.kind, not (monotone (<=) cap.limit)]
                `shouldBe` []

    describe "standings" $ do
        it "stands each finding by its group, or by the cap" $
            let work = folded planting9
             in ( Map.lookup (fid 1) (standings work)
                , Map.lookup (fid 1) (standings (moved [Start 1, End 1 Completed] work))
                , Map.lookup (fid 1) (standings (moved [Start 1, End 1 Failed] work))
                , Map.lookup
                    (fid 1)
                    (standings (moved [Start 1, End 1 Failed, Start 1, End 1 Failed] work))
                , Map.lookup (fid 1) (standings (moved [Start 1, Start 1] work))
                , Map.lookup (fid 9) (standings work)
                , Map.lookup (fid 10) (standings work)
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
                `shouldBe` [VerifierPlanted (VerifierGroup 4) (fid 1 :| [])]

        it "plants a Major so too" $
            replantingThree Set.empty (spendsLast 2 atThree)
                `shouldBe` [VerifierPlanted (VerifierGroup 4) (fid 2 :| [])]

        it "plants no finding that has a verdict" $
            replantingThree (Set.singleton (fid 1)) (spendsLast 1 atThree) `shouldBe` []

        it "plants a Minor its spent batch left with no verdict again, in a fresh batch" $
            replantingThree Set.empty (spendsLast 3 atThree)
                `shouldBe` [VerifierPlanted (VerifierGroup 4) (fid 3 :| [])]

        it "plants nothing for a group that settled before the event" $
            let (_, spent) = spendsLast 1 atThree
             in replantingThree Set.empty (spent, moved [Start 2] spent) `shouldBe` []

        it "plants a finding again only once" $
            let spend = spendsLast 1 atThree
                again = folded' (snd spend) (replantingThree Set.empty spend)
             in replantingThree Set.empty (spendsLast 4 again) `shouldBe` []

        it "plants nothing past the cap" $
            uncurry
                (Verifier.replanting Low blockerAndMajors Set.empty)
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
                    replants = Verifier.replanting fuel decisions verified
                    severityOf finding = Map.lookup finding (Map.fromList (keptOf decisions))
                    -- Each op as the fold takes it, then the plants it brings, as the shell writes them.
                    run before op =
                        let after = step op before
                         in (before, after, folded' after (replants before after))
                    trace =
                        drop
                            1
                            ( scanl
                                (\(_, _, work) -> run work)
                                (Work.empty, Work.empty, folded (Verifier.planting fuel decisions Work.empty))
                                ops
                            )
                cover
                    5
                    "plants a finding again"
                    (any (\(_, after, planted) -> after /= planted) trace)
                for_ trace $ \(before, after, planted) -> do
                    [ finding
                      | VerifierPlanted _ findings <- replants before after
                      , finding <- toList findings
                      , Set.member finding verified
                            || severityOf finding < Just Minor
                      ]
                        === []
                    replants before planted === []
                    assert
                        ( length (Work.nodesOf Verifier.kind planted)
                            <= fromIntegral (atFuel fuel Verifier.kind.runsAs.perPlan)
                        )
                    assert (all (<= 2) (groupsPerFinding planted))

    describe "a group whose findings all have a verdict" $ do
        let spend = spendsLast 1 atThree
            again = folded' (snd spend) (replantingThree Set.empty spend)
            groupsOf = map (\(VerifierGroup n) -> n)
        it "is sent no worker" $
            ( groupsOf (map (.group) (Verifier.sendable Max Set.empty again))
            , groupsOf (map (.group) (Verifier.sendable Max (Set.singleton (fid 1)) again))
            )
                `shouldBe` ([2, 3, 4], [2, 3])

        it "is not waited on" $
            ( groupsOf (Verifier.unsettled Max Set.empty again)
            , groupsOf (Verifier.unsettled Max (Set.singleton (fid 1)) again)
            )
                `shouldBe` ([2, 3, 4], [2, 3])

    describe "lastRejection" $ do
        it "gives a group planted again the rejection its finding's earlier group left" $
            let again = folded' (snd rejectedSpend) (replantingThree Set.empty rejectedSpend)
             in Verifier.lastRejection (VerifierGroup 4) again
                    `shouldBe` Just (knownNonBlank noVerdict)

        it "gives a group its own rejection over its finding's earlier group's" $
            let again = folded' (snd rejectedSpend) (replantingThree Set.empty rejectedSpend)
                own = rejectedBy 4 "a misquote" (moved [Start 4] again)
             in Verifier.lastRejection (VerifierGroup 4) own
                    `shouldBe` Just (knownNonBlank "a misquote")

    describe "over the run's log" $
        it "folds plants and the cap into the run's verifiers" $
            standings . (.verifiers)
                <$> replay
                    g
                    ( logOf
                        ( Started start
                            :| [ VerifierPlanted (VerifierGroup 1) (fid 1 :| [])
                               , VerifiersPastCap (fid 2 :| [])
                               ]
                        )
                    )
                `shouldBe` Right (Map.fromList [(fid 1, Open), (fid 2, PastCap)])

-- | One Blocker and eight Majors at Low: the ninth group is past the cap of 8.
planting9 :: [Event]
planting9 = Verifier.planting Low blockerAndMajors Work.empty

blockerAndMajors :: Map FindingId Decision
blockerAndMajors = keeping ((Blocker, 1) : [(Major, n) | n <- [2 .. 9]])

-- | A Blocker, a Major and a Minor, each in its group at Max.
threeKept :: Map FindingId Decision
threeKept = keeping [(Blocker, 1), (Major, 2), (Minor, 3)]

atThree :: VerifierWork
atThree = folded (Verifier.planting Max threeKept Work.empty)

-- | The plants again of 'threeKept' at Max as the work moved from the first to the second.
replantingThree :: Set FindingId -> (VerifierWork, VerifierWork) -> [Event]
replantingThree verified (before, after) =
    Verifier.replanting Max threeKept verified before after

-- | The work before and after the event that ends the group's second failed worker.
spendsLast :: Integer -> VerifierWork -> (VerifierWork, VerifierWork)
spendsLast n work =
    let before = moved [Start n, End n Failed, Start n] work
     in (before, moved [End n Failed] before)

-- | 'spendsLast' of the Blocker's group in 'atThree', each worker's hand-back rejected.
rejectedSpend :: (VerifierWork, VerifierWork)
rejectedSpend =
    let before = moved [Start 1] (rejectedBy 1 noVerdict (moved [Start 1] atThree))
     in (before, rejectedBy 1 noVerdict before)

noVerdict :: Text
noVerdict = "no verdict for 1.blockers.1"

-- | The group's running worker handed back, and the kernel rejected it so.
rejectedBy :: Integer -> Text -> VerifierWork -> VerifierWork
rejectedBy n why =
    Verifier.ended
        (VerifierGroup (fromInteger n))
        (WithHandback (Rejected (knownNonBlank why)) "")

-- | How many groups hold each planted finding.
groupsPerFinding :: VerifierWork -> Map FindingId Int
groupsPerFinding work =
    Map.fromListWith
        (+)
        [ (finding, 1)
        | node <- Work.nodesOf Verifier.kind work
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
        Verifier.planted 0 (VerifierGroup (fromInteger n)) (fid f :| map fid fs) work
    Plant _ [] -> work
    Cap (f : fs) -> Verifier.pastCapped (fid f :| map fid fs) work
    Cap [] -> work
    Start n -> Verifier.spanned Max (group n) (SpanId (fromInteger n)) work
    End n ending ->
        fromRight
            work
            (Work.ended Verifier.kind (group n) (Work.versionOf work (group n)) ending work)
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
        VerifierPlanted group findings -> Verifier.planted 0 group findings work
        VerifiersPastCap findings -> Verifier.pastCapped findings work
        _ -> work

genDecisions :: Gen (Map FindingId Decision)
genDecisions =
    Map.fromList
        <$> Gen.list
            (Range.linear 0 70)
            ( (,)
                <$> genFindingId
                <*> Gen.frequency
                    [ (6, Kept <$> genSeverity <*> genCategory)
                    , (1, pure (Dropped Refuted))
                    ]
            )

keptOf :: Map FindingId Decision -> [(FindingId, Severity)]
keptOf decisions = [(finding, severity) | (finding, Kept severity _) <- Map.toList decisions]

-- | Kept findings of these severities, by number.
keeping :: [(Severity, Integer)] -> Map FindingId Decision
keeping kept = Map.fromList [(fid n, Kept severity (Bug Confirmed)) | (severity, n) <- kept]

fid :: Integer -> FindingId
fid n = Review.findingId ("1.blockers." <> tshow n)
