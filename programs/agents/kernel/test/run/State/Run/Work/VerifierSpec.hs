module State.Run.Work.VerifierSpec (spec) where

import Data.Either (fromRight)
import Data.Foldable (for_, toList)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Hedgehog (Gen, assert, forAll, (===))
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
    SpanId (..),
 )
import State.Run.EventGen (logOf, start)
import State.Run.Fold (RunState (..), replay)
import State.Run.RunGen (g)
import State.Run.Work (AsSpan (..), Ending (..), Kind (..))
import State.Run.Work qualified as Work
import State.Run.Work.Verifier (VerifierWork)
import State.Run.Work.Verifier qualified as Verifier
import State.Show (tshow)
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

        it "law: no event brings a finding back to Open or pending" . hedgehog $ do
            ops <- forAll (Gen.list (Range.linear 0 30) genOp)
            let steps = scanl (flip step) Work.empty ops
            for_ (zip steps (drop 1 steps)) $ \(before, after) ->
                for_ (Map.toList (standings before)) $ \(finding, was) ->
                    assert (noWorse was (Map.lookup finding (standings after)))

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
planting9 =
    Verifier.planting
        Low
        (keeping ((Blocker, 1) : [(Major, n) | n <- [2 .. 9]]))
        Work.empty

standings :: VerifierWork -> Map FindingId GroupStanding
standings = Verifier.standings Max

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
folded = foldl take' Work.empty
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
