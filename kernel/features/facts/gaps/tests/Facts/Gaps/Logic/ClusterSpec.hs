-- | Gap clusters: roots resolved across links, and the cross-run link rules.
module Facts.Gaps.Logic.ClusterSpec (spec) where

import Control.Monad (when)
import Data.Foldable (for_)
import Data.Function (applyWhen)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Facts.Gaps.Data.Derived.Cluster (
    ClusterStatus (..),
    LinkDecision (..),
    LinkRefusal (..),
 )
import Facts.Gaps.Data.Derived.State (GapStatus (..))
import Facts.Gaps.Data.Stored.Gap (Closure (..))
import Facts.Gaps.Logic.Cluster
import Hedgehog (Gen, cover, discard, forAll, (/==), (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Artifact (Uri)
import Shared.Stored.Id (EventRef (..), RunId)
import Shared.Testlib.IdGen (genRunId)
import Shared.Testlib.PathGen (genUri)
import Shared.Testlib.Spelled (oneLine, run, uri)
import Shared.Testlib.TextGen (genOneLine)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Gaps.Logic.Cluster" $ do
    describe "a gap's root" $ do
        it "is the gap itself when it names no link" $
            rootOf (linksOf (world [(a, Open)] [])) a `shouldBe` a

        it "is the end of a chain of links, at any depth" $
            rootOf (linksOf (world [(a, Open), (b, Open), (c, Open)] [(a, b), (b, c)])) a
                `shouldBe` c

        it "is the member itself when its root was voided" $
            rootOf (linksOf (world [(a, Open)] [(a, b)])) a `shouldBe` a

        it "is each gap itself on a cycle a log still holds" $ do
            let cyclic = linksOf (world [(a, Open), (b, Open)] [(a, b), (b, a)])
            (rootOf cyclic a, rootOf cyclic b) `shouldBe` (a, b)

    describe "the gap a gap is linked to" $ do
        it "is the gap its link names, while that gap is logged" $
            linkedTo (linksOf (world [(a, Linked b), (b, Open)] [(a, b)])) a
                `shouldBe` Just b

        it "is none for the member of a voided root: it is open again" $
            linkedTo (linksOf (world [(a, Linked b)] [(a, b)])) a `shouldBe` Nothing

    describe "a gap's cluster status" $ do
        it "is the root's status for a member" $
            clusterStatus' (world [(a, Open), (b, fixed)] [(a, b)]) a
                `shouldBe` Just (RootClosed (Fixed pr))

        it "is open for the member of a voided root, stored linked still" $
            clusterStatus' (world [(a, Linked b)] [(a, b)]) a `shouldBe` Just RootOpen

        it "is unknown for a gap no log holds" $
            clusterStatus' (world [(a, Open)] []) b `shouldBe` Nothing

    describe "deciding a link" $ do
        it "links an open gap to another open gap" $
            decide (world [(a, Open), (b, Open)] []) a b `shouldBe` Link

        it "holds already when the dup resolves to the root, even a closed one" $
            decide (world [(a, Open), (b, fixed)] [(a, b)]) a b `shouldBe` AlreadyHolds

        it "refuses a self link, even from a member" $
            decide (world [(a, Open), (b, Open)] [(a, b)]) a a `shouldBe` Refused Cycle

        it "refuses a link into a closed cluster, naming its root" $
            decide (world [(a, Open), (b, Open), (c, wontFix)] [(b, c)]) a b
                `shouldBe` Refused (ClosedRoot c (WontFix (oneLine "not ours")))

    describe "properties" $ do
        it "P1: every gap has one root, and a root is its own root" $ hedgehog $ do
            w <- forAll genWorld
            for_ (Map.keys w.statuses) $ \gap -> do
                let root = rootIn w gap
                rootIn w root === root
                Map.member root w.statuses === True

        it "P2: a self link and an unknown root are refused" $ hedgehog $ do
            w <- forAll genWorld
            gap <- forAll (Gen.element (Map.keys w.statuses))
            stranger <- forAll (Gen.filter (`Map.notMember` w.statuses) genRef)
            decide w gap gap === Refused Cycle
            decide w gap stranger === Refused UnknownRoot

        it "P2: each refusal names a cycle, an unknown or a closed root" $ hedgehog $ do
            w <- forAll genWorld
            (dup, root) <- forAll (genProposal w)
            let decision = decide w dup root
            cover 5 "cycle" (decision == Refused Cycle)
            cover 5 "unknown root" (decision == Refused UnknownRoot)
            cover 5 "closed root" (isClosedRoot decision)
            case decision of
                Refused UnknownRoot -> Map.lookup root w.statuses === Nothing
                Refused Cycle -> True === (dup == root || rootIn w root == dup)
                Refused (ClosedRoot resolved closure) -> do
                    resolved === rootIn w root
                    Map.lookup resolved w.statuses === Just (Closed closure)
                AlreadyHolds -> rootIn w dup === rootIn w root
                Link -> pure ()

        it "P2: a link from another cluster into a closed one is refused" $ hedgehog $ do
            w <- forAll genWorld
            (dup, root) <- forAll (genProposal w)
            when
                (not (isClosed (clusterStatus' w root)) || rootIn w dup == rootIn w root)
                discard
            True === isRefused (decide w dup root)

        it "P3: accepted links replayed in any order give the same roots" $ hedgehog $ do
            w <- forAll genWorld
            reordered <- forAll (Gen.shuffle (Map.toList w.named))
            let again = replayLinks w.statuses reordered
            again.named === w.named
            for_ (Map.keys w.statuses) $ \gap -> rootIn again gap === rootIn w gap

        it "P3: re-linking an accepted link holds already" $ hedgehog $ do
            w <- forAll genWorld
            for_ (Map.toList w.named) $ \(dup, root) -> decide w dup root === AlreadyHolds

        it "P3: a voided root's members are roots again, other clusters unchanged" $ hedgehog $ do
            w <- forAll genWorld
            gone <- forAll (Gen.element (Map.keys w.statuses))
            let voided = w {statuses = Map.delete gone w.statuses}
            cover 10 "the voided gap had members" (gone `elem` Map.elems w.named)
            for_ (Map.keys voided.statuses) $ \gap -> do
                rootIn voided gap /== gone
                when (rootIn w gap /= rootIn w gone) $ rootIn voided gap === rootIn w gap
                when (Map.lookup gap w.named == Just gone) $ rootIn voided gap === gap

        it "same root is the equivalence the links generate" $ hedgehog $ do
            w <- forAll genWorld
            for_ (Map.toList w.named) $ \(dup, root) -> rootIn w dup === rootIn w root
            for_ (Map.keys w.statuses) $ \gap ->
                (rootIn w gap == gap) === Map.notMember gap w.named

        it "an accepted link changes the root only of the dup's cluster" $ hedgehog $ do
            w <- forAll genWorld
            let gaps = Map.keys w.statuses
                accepted = filter (accepts w) ((,) <$> gaps <*> gaps)
            when (null accepted) discard
            (dup, root) <- forAll (Gen.element accepted)
            let after = linkIn w (dup, root)
            for_ (Map.keys w.statuses) $ \gap ->
                rootIn after gap
                    === if rootIn w gap == dup then rootIn w root else rootIn w gap

-- | Gaps by status, and the raw links the logs hold, dup to named gap.
data World = World {statuses :: Map EventRef GapStatus, named :: Map EventRef EventRef}
    deriving stock (Show)

world :: [(EventRef, GapStatus)] -> [(EventRef, EventRef)] -> World
world gaps named = World (Map.fromList gaps) (Map.fromList named)

linksOf :: World -> Links
linksOf w = links (`Map.member` w.statuses) w.named

rootIn :: World -> EventRef -> EventRef
rootIn = rootOf . linksOf

clusterStatus' :: World -> EventRef -> Maybe ClusterStatus
clusterStatus' w = clusterStatus (linksOf w) (`Map.lookup` w.statuses)

decide :: World -> EventRef -> EventRef -> LinkDecision
decide w = decideLink (linksOf w) (`Map.lookup` w.statuses)

-- | Whether the whole kernel accepts a link: the fold's rules, then 'decideLink'.
accepts :: World -> (EventRef, EventRef) -> Bool
accepts w (dup, root) =
    Map.lookup dup w.statuses == Just Open
        && Map.notMember dup w.named
        && decide w dup root == Link

linkIn :: World -> (EventRef, EventRef) -> World
linkIn w (dup, root) = w {named = Map.insert dup root w.named}

-- | The world after proposing each link in turn, keeping the accepted ones.
replayLinks :: Map EventRef GapStatus -> [(EventRef, EventRef)] -> World
replayLinks statuses = foldl' step (World statuses Map.empty)
  where
    step w proposal = applyWhen (accepts w proposal) (`linkIn` proposal) w

isClosedRoot :: LinkDecision -> Bool
isClosedRoot = \case
    Refused (ClosedRoot _ _) -> True
    Refused UnknownRoot -> False
    Refused Cycle -> False
    AlreadyHolds -> False
    Link -> False

isRefused :: LinkDecision -> Bool
isRefused = \case
    Refused _ -> True
    AlreadyHolds -> False
    Link -> False

isClosed :: Maybe ClusterStatus -> Bool
isClosed = \case
    Just (RootClosed _) -> True
    Just (RootFixProposed _) -> False
    Just RootOpen -> False
    Nothing -> False

-- | A few gaps over a few runs, linked by the proposals the kernel accepts.
genWorld :: Gen World
genWorld = do
    runs <- Gen.list (Range.singleton 3) genRunId
    gaps <- Gen.list (Range.linear 1 12) ((,) <$> genRefIn runs <*> genStatus)
    let statuses = Map.fromList gaps
    proposals <- Gen.list (Range.linear 0 30) (genPair (Map.keys statuses))
    pure (replayLinks statuses proposals)
  where
    genPair refs = (,) <$> Gen.element refs <*> Gen.element refs

-- | A dup and a root to link: known gaps, now and then an unknown root.
genProposal :: World -> Gen (EventRef, EventRef)
genProposal w = do
    let refs = Map.keys w.statuses
    dup <- Gen.element refs
    root <- Gen.frequency [(6, Gen.element refs), (1, genRef)]
    pure (dup, root)

genRef :: Gen EventRef
genRef = genRunId >>= genRefIn . pure

genRefIn :: [RunId] -> Gen EventRef
genRefIn runs = EventRef <$> Gen.element runs <*> Gen.integral (Range.linear 1 6)

genStatus :: Gen GapStatus
genStatus =
    Gen.frequency
        [ (5, pure Open)
        , (2, FixProposed <$> genUri)
        , (2, Closed . Fixed <$> genUri)
        , (1, Closed . WontFix <$> genOneLine)
        ]

a, b, c :: EventRef
a = EventRef run 1
b = EventRef run 2
c = EventRef run 3

fixed, wontFix :: GapStatus
fixed = Closed (Fixed pr)
wontFix = Closed (WontFix (oneLine "not ours"))

pr :: Uri
pr = uri "https://github.com/o/r/pull/1"
