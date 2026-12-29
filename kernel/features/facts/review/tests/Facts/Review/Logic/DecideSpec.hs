-- | The checks made before a review's event is logged: its plan's shards, its reviewers and their caps, its verdicts and their quotes.
module Facts.Review.Logic.DecideSpec (spec) where

import Data.Foldable (for_, toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Plan.Work (Refusal (Unknown), SpanRefusal (..))
import Engine.Plan.Work qualified as Work
import Facts.Review.Data.Derived.ReviewLog (OrderedShard (..), ReviewLog (..))
import Facts.Review.Data.Derived.Work (PastCap (..), SlotEdit (..))
import Facts.Review.Data.Stored.Finding (
    Decision (..),
    Severity (..),
 )
import Facts.Review.Data.Stored.Reviewer (
    Depth (..),
    LockedReviewer (..),
    Reviewer (..),
    ReviewerId (..),
    laneOf,
    reviewerId,
 )
import Facts.Review.Data.Stored.Shard (Shard (..), ShardScope (..))
import Facts.Review.Data.Stored.Slot (
    Placed (..),
    ShardRef,
    Slot (..),
    wholeDiff,
 )
import Facts.Review.Data.Stored.Slot qualified as Slot
import Facts.Review.Data.Stored.Source (Change (..), DiffFile (..), Filter (..))
import Facts.Review.Data.Stored.Verification (Evidence, Verification (..))
import Facts.Review.Logic.Decide (
    VerifyRefusal (..),
    deferrable,
    maxShardFiles,
    planHolds,
    plannable,
    quoteRefusal,
    renderRefusal,
    unassigned,
    verdictRefusal,
 )
import Facts.Review.Logic.Decide qualified as Decide
import Facts.Review.Logic.Evolve (ReviewerRefusal (SpanRefused))
import Facts.Review.Logic.Evolve qualified as Reviewer
import Facts.Review.Logic.Log (
    ReadOf (..),
    Refusal (..),
    deferred,
    empty,
    shardDropped,
    toPlan,
 )
import Facts.Review.Logic.Seed (Reach (..), shardsPerReviewer, slotReads)
import Facts.Review.Testlib.FindingGen (
    genCategory,
    genDecision,
    genEvidence,
    genFixVerdict,
    genPotential,
    genReach,
    genReason,
    genSeverity,
    genUnreachedProof,
    genVerification,
    potential,
 )
import Facts.Review.Testlib.Fixtures (diffFile, path, quoted)
import Facts.Review.Testlib.Planted (
    allWhole,
    api,
    g1,
    gid,
    group,
    groupsTo,
    planted,
    planting,
    r,
    seams,
    tests,
    ui,
    wholeOnly,
 )
import Facts.Review.Testlib.ShardGen (
    changed,
    planShard,
    plannedAll,
    shardOver,
    withIndex,
 )
import Facts.Review.Testlib.SourceGen (genFiltered)
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Stored.FilePath (Path)
import Shared.Stored.Fuel (Fuel (..))
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled (fromRight', shardId, titled)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Review.Logic.Decide" $ do
    describe "a deferral" $ do
        let index =
                [ changed "src/Api.hs"
                , changed "src/Db.hs"
                , diffFile (path "gen/Api.hs") Modified (Just Generated) []
                , diffFile (path "src/Old.hs") Deleted Nothing []
                ]
            log' = empty `withIndex` index
        it "is taken for a file or directory covering a file a reviewer would read" $
            map (`deferrable` log') [path "src/Api.hs", path "src"]
                `shouldBe` [Right (), Right ()]

        it
            "is refused for a path covering only filtered, deleted or no files of the diff"
            $ map
                (`deferrable` log')
                [path "gen", path "src/Old.hs", path "docs", path "sr"]
                `shouldBe` map
                    (Left . NothingToDefer . path)
                    ["gen", "src/Old.hs", "docs", "sr"]

    describe "a plan's shards" $ do
        it "law Partition: refused exactly when a file is in no shard, naming each one"
            . hedgehog
            $ do
                areas <- forAll genAreas
                overlap <- forAll Gen.bool
                let files = foldMap (.files) areas
                    entries = NonEmpty.fromList (foldMap assignedIn areas)
                    -- The files the generator left in no shard, in the index's order.
                    left =
                        [ file.path
                        | area <- areas
                        , file <- area.files
                        , isNothing file.filtered
                        , not (isAssigned area.assignment file.path)
                        ]
                    shards = shardsOf overlap entries
                    log' = plannedAll shards `withIndex` files
                cover 10 "a file left out" (not (null left))
                cover 10 "every file in a shard" (null left)
                cover 5 "a left area's name extends an assigned one" (prefixTrap areas)
                unassigned (toPlan log') shards === left
                planHolds log'
                    === maybe (Right ()) (Left . Unassigned) (nonEmpty left)

        it "refuses an assigned path that covers no file of the diff" $
            planHolds
                ( plannedAll [planShard "api" ["src/Api.hs", "src/Gone.hs"]]
                    `withIndex` [changed "src/Api.hs"]
                )
                `shouldBe` Left (Unmatched (path "src/Gone.hs" :| []))

        it
            "holds with no shard over a diff one reviewer reads whole, or with no diff index to cover"
            $ ( planHolds (empty `withIndex` [changed "src/Api.hs"])
              , planHolds (plannedAll [planShard "api" ["src/Gone.hs"]])
              )
                `shouldBe` (Right (), Right ())

        it
            "refuses no shard over more files to plan than one reviewer reads, naming them"
            $ let filtered' = onFirst (\file -> file {filtered = Just Vendored}) overCap
               in ( planHolds (empty `withIndex` overCap)
                  , planHolds (empty `withIndex` filtered')
                  , planHolds
                        =<< deferred (path "src/F1.hs") (titled "a fixture") (empty `withIndex` overCap)
                  )
                    `shouldBe` ( Left (ShardTooLarge ReadWhole (NonEmpty.fromList (map (.path) overCap)))
                               , Right ()
                               , Right ()
                               )

        it
            "law Seams: two or more shards hold seams, planned anywhere"
            $ let index = [changed "src/Api.hs", changed "ui/App.tsx"]
                  holds = planHolds . (`withIndex` index) . plannedAll
                  api' = planShard "api" ["src"]
                  ui' = planShard "ui" ["ui"]
               in map
                    holds
                    [ [planShard "api" ["src", "ui"]]
                    , [api', ui']
                    , [planShard "seams" ["src"], api', ui']
                    , [api', ui', planShard "seams" ["src"]]
                    ]
                    `shouldBe` [ Right ()
                               , Left (SeamsMissing (api' :| [ui']))
                               , Right ()
                               , Right ()
                               ]

        it "law: dropping any shard but seams keeps a plan that holds" . hedgehog $ do
            count <- forAll (Gen.int (Range.linear 2 5))
            dropped <- forAll (Gen.int (Range.linear 1 count))
            let ids = ["s" <> tshow n | n <- [1 .. count]]
                log' =
                    plannedAll
                        ([planShard id' ["src"] | id' <- ids] <> [planShard "seams" ["src"]])
            (shardDropped [] (shardId ("s" <> tshow dropped)) log' >>= planHolds)
                === Right ()

        describe "a shard state shard add plans" $ do
            let many' =
                    (empty `withIndex` overCap)
                        { plan = (plannedAll [planShard "api" ["lib"]]).plan
                        }

            it "refuses seams tests-only, and takes a named shard tests-only" $
                let testsOnly id' = (planShard id' ["src/F1.hs"]) {scope = TestsOnly}
                 in ( plannable onDisk (testsOnly "seams") many'
                    , plannable onDisk (testsOnly "ui") many'
                    )
                        `shouldBe` (Left (SeamsTests (testsOnly "seams")), Right ())

            it "refuses a shard covering more files of the diff than its cap, naming them" $
                plannable onDisk (planShard "ui" ["src"]) many'
                    `shouldBe` Left
                        ( ShardTooLarge
                            (ReadShard (planShard "ui" ["src"]))
                            (NonEmpty.fromList (map (.path) overCap))
                        )

            it
                "takes a shard at its cap, a filtered, deferred or deleted file left out of the count"
                $ let onUi = plannable onDisk (planShard "ui" ["src"])
                      without mark = onUi (empty `withIndex` onFirst mark overCap)
                   in ( without (\file -> file {filtered = Just Generated})
                      , without (\file -> file {change = Deleted})
                      , onUi
                            =<< deferred (path "src/F1.hs") (titled "a fixture") (empty `withIndex` overCap)
                      , onUi empty
                      )
                        `shouldBe` (Right (), Right (), Right (), Right ())

            it
                "refuses a shard porting from a path neither on disk nor deleted, naming it, and takes the others"
                $ let porting from = (planShard "ui" ["src/F1.hs"]) {ports = map path from}
                      gone =
                        empty
                            `withIndex` [changed "src/F1.hs", (changed "old/Gone.hs") {change = Deleted}]
                      onDisk' = (`elem` [path "lib/Kept.hs"])
                   in ( plannable onDisk' (porting ["lib/Kept.hs", "old/Gone.hs", "old"]) gone
                      , plannable onDisk' (porting ["lib/Kept.hs", "lib/Lost.hs"]) gone
                      )
                        `shouldBe` ( Right ()
                                   , Left
                                        ( PortsMissing
                                            (porting ["lib/Kept.hs", "lib/Lost.hs"])
                                            (path "lib/Lost.hs" :| [])
                                        )
                                   )

    describe "planting" $ do
        it
            "plants a single lane on every shard and groups on seams"
            $ let shards = allWhole (api :| [ui, seams])
               in Decide.planting shards [DataModel] [r 1 :| []] Work.empty
                    `shouldBe` [ PlantSlot (Placed (Locked DataModel) api)
                               , PlantSlot (Placed (Locked DataModel) ui)
                               , PlantSlot (Placed (Locked DataModel) seams)
                               , PlantSlot (Placed (group 1 [1]) seams)
                               ]

        it "plants groups on seams alone, wherever it sits" $
            let shards = allWhole (seams :| [api, ui])
             in [ placed.shard
                | PlantSlot placed@Placed {reviewer = Grouped _ _} <-
                    Decide.planting shards [Tests] [r 1 :| [], r 2 :| []] Work.empty
                ]
                    `shouldBe` [seams, seams]

        it
            "plants a paired lane on the first of two shards, seams and an odd last alone"
            $ let shards = allWhole (api :| [ui, db, seams])
               in Decide.planting shards [HouseRules, DataModel] [] Work.empty
                    `shouldBe` [ PlantSlot (Placed (Locked HouseRules) api)
                               , PlantSlot (Placed (Locked DataModel) api)
                               , PlantSlot (Placed (Locked DataModel) ui)
                               , PlantSlot (Placed (Locked HouseRules) db)
                               , PlantSlot (Placed (Locked DataModel) db)
                               , PlantSlot (Placed (Locked HouseRules) seams)
                               , PlantSlot (Placed (Locked DataModel) seams)
                               ]

        it
            "law: each lane's slots read every shard of a fresh plan once, a paired lane's two consecutive named ones or one, wherever seams sits"
            . hedgehog
            $ do
                count <- forAll (Gen.int (Range.linear 0 9))
                at <- forAll (Gen.int (Range.linear 0 count))
                locked <- forAll genLocked
                let named = namedShards count
                    (before, after) = splitAt at named
                    shards = NonEmpty.prependList before (seams :| after)
                    order = toList shards
                    placed =
                        [ p
                        | PlantSlot p <-
                            Decide.planting (allWhole shards) locked [] Work.empty
                        ]
                    readsOf lane =
                        [ toList (slotReads (shardsPerReviewer lane) order p.shard)
                        | p <- placed
                        , reviewerId p.reviewer == LaneId lane
                        ]
                cover 10 "a paired lane" (any ((== Paired) . shardsPerReviewer . laneOf) locked)
                cover 10 "an odd count of named shards" (odd count)
                cover 10 "seams between named shards" (at > 0 && at < count)
                for_ (map laneOf locked) $ \lane -> do
                    foldMap (filter (/= seams)) (readsOf lane) === named
                    foldMap (filter (== seams)) (readsOf lane) === [seams]
                    case shardsPerReviewer lane of
                        Single -> map length (readsOf lane) === map (const 1) order
                        Paired -> do
                            length (readsOf lane) === (count + 1) `div` 2 + 1
                            for_ (readsOf lane) $ \read' ->
                                assert (read' == [seams] || seams `notElem` read')

        it
            "law: a plan with tests-only shards plants what the same plan all whole does, less the single lanes on the tests-only shards; paired lanes and groups alike"
            . hedgehog
            $ do
                count <- forAll (Gen.int (Range.linear 1 6))
                scopes <- forAll (Gen.list (Range.singleton count) Gen.enumBounded)
                locked <- forAll genLocked
                groups <- soloGroups <$> forAll (Gen.integral (Range.linear 0 2))
                let named = namedShards count
                    testsOnly = [shard | (shard, TestsOnly) <- zip named scopes]
                    slotsOf scopes' =
                        [ (p.reviewer, p.shard)
                        | PlantSlot p <-
                            Decide.planting
                                (OrderedShard seams Whole :| zipWith OrderedShard named scopes')
                                locked
                                groups
                                Work.empty
                        ]
                    singleOnTests (reviewer, shard) = case reviewer of
                        Locked lane -> shardsPerReviewer (laneOf lane) == Single && shard `elem` testsOnly
                        Grouped {} -> False
                cover 10 "a tests-only shard" (not (null testsOnly))
                cover 10 "a single lane" (any ((== Single) . shardsPerReviewer . laneOf) locked)
                slotsOf scopes
                    === filter (not . singleOnTests) (slotsOf (map (const Whole) scopes))

        it "regroups on seams, dropping the live groups first" $
            let shards = allWhole (api :| [seams])
                held = planting [Placed (Locked Tests) api, Placed (group 1 [1]) seams]
             in Decide.planting shards [] [r 2 :| []] held
                    `shouldBe` [ DropSlot (Slot (GroupId 1) seams)
                               , PlantSlot (Placed (group 2 [2]) seams)
                               ]

        it
            "plants past the cap, which is the record's to refuse: 8, 24 and 80 live slots"
            $ ( length (Work.nodesOf Reviewer.kind (planted (groupsTo 81)))
              , [ Decide.pastCap fuel (plants count) Work.empty
                | (fuel, cap) <- [(Low, 8), (Balanced, 24), (Max, 80)]
                , count <- [cap, cap + 1]
                ]
              )
                `shouldBe` ( 81
                           ,
                               [ Nothing
                               , Just (PastCap 9 8)
                               , Nothing
                               , Just (PastCap 25 24)
                               , Nothing
                               , Just (PastCap 81 80)
                               ]
                           )

        it "counts the plan's live slots and a regroup's drops toward the cap" $
            let held = planted (groupsTo 8)
             in ( Decide.pastCap Low (plants 1) held
                , Decide.pastCap Low (Decide.planting wholeOnly [] [r 1 :| []] held) held
                )
                    `shouldBe` (Just (PastCap 9 8), Nothing)

        it "law: a plan past the cap at a Fuel is past it at every lower Fuel"
            . hedgehog
            $ do
                count <- forAll (Gen.integral (Range.constant 0 95))
                let past =
                        map (\fuel -> isJust (Decide.pastCap fuel (plants count) Work.empty)) [Low ..]
                cover 5 "past every cap" (and past)
                cover 5 "past some cap only" (or past && not (and past))
                past === sortOn Down past

    describe "the shards that fit the cap" $ do
        it
            "law: a fresh plan of as many shards as fit plants within the cap, and one more shard past it"
            . hedgehog
            $ do
                fuel <- forAll Gen.enumBounded
                locked <- forAll genLocked
                groups <- soloGroups <$> forAll (Gen.integral (Range.linear 0 4))
                let fit = Decide.shardsFit fuel locked groups
                    -- One shard alone, or named shards and seams.
                    plan count =
                        allWhole (NonEmpty.prependList (namedShards (count - 1)) (seams :| []))
                    past count =
                        let events = Decide.planting (plan count) locked groups Work.empty
                         in isJust (Decide.pastCap fuel events Work.empty)
                cover 10 "several shards fit" (fit > 1)
                assert (fit == 0 || not (past fit))
                assert (past (fit + 1))

        it
            "counts 1 shard at Low for four lanes and a group, as 1 shard and seams plant 9"
            $ Decide.shardsFit
                Low
                [HouseRules, Blockers Standard, DataModel, Tests]
                [r 1 :| []]
                `shouldBe` 1

        it "counts none when one shard's lanes and groups are past the cap" $
            Decide.shardsFit
                Low
                [HouseRules, Blockers Standard, DataModel, Tests]
                (soloGroups 5)
                `shouldBe` 0

    describe "the slots to send a worker to" $ do
        it "seeds only the lanes the plan lacks" $
            Decide.planting
                wholeOnly
                [Blockers Deep, Regressions, Tests]
                []
                (planted [Locked Regressions])
                `shouldBe` map
                    (PlantSlot . wholeDiff . Locked)
                    [Blockers Deep, Tests]

        it
            "regroups: drops each live group, then numbers the new ones past every group the plan had"
            $ Decide.planting
                wholeOnly
                []
                [r 1 :| [], r 2 :| [r 3]]
                ( fromRight'
                    (Reviewer.dropped (gid 2) (planted [Locked Tests, group 1 [1], group 2 [2]]))
                )
                `shouldBe` [ DropSlot g1
                           , PlantSlot (wholeDiff (Grouped 3 (r 1 :| [])))
                           , PlantSlot (wholeDiff (Grouped 4 (r 2 :| [r 3])))
                           ]

    describe "a record naming a slot" $ do
        it "is refused for a slot the plan lacks, once the plan holds one" $
            map
                (Decide.unplanned (Slot tests api))
                [planted [Locked Tests], Work.empty]
                `shouldBe` [Just (SpanRefused (SpanGraph (Unknown (Slot tests api)))), Nothing]

    describe "verdictRefusal" $ do
        it "refuses a Proven Major or Blocker with no reach" . hedgehog $ do
            severity <- forAll (Gen.element [Major, Blocker])
            (kept, at, fix) <- forAll ((,,) <$> genKept <*> genEvidence <*> genFixVerdict)
            verdictRefusal (Just kept) (Proven severity at Nothing fix)
                === Just (NoReach severity)

        it "takes a Proven finding with a reach, or a Minor or Nit one without"
            . hedgehog
            $ do
                kept <- forAll genKept
                verification <-
                    forAll $
                        Gen.choice [genReachedProof, genUnreachedProof (Gen.element [Nit, Minor])]
                verdictRefusal (Just kept) verification === Nothing

        it "refuses a Proven Potential finding with no reach, whatever its severity"
            . hedgehog
            $ do
                kept <- forAll (Kept <$> genSeverity <*> genPotential)
                (severity, at, fix) <-
                    forAll ((,,) <$> genSeverity <*> genEvidence <*> genFixVerdict)
                verdictRefusal (Just kept) (Proven severity at Nothing fix)
                    === Just NoAssumption

        it "takes a Proven Potential finding with a reach" . hedgehog $ do
            kept <- forAll (Kept <$> genSeverity <*> genPotential)
            verification <- forAll genReachedProof
            verdictRefusal (Just kept) verification === Nothing

        it "takes an Unproven or Disproven verdict on a kept finding" . hedgehog $ do
            kept <- forAll genKept
            verification <-
                forAll $
                    Gen.choice [Unproven <$> genReason, Disproven <$> genReason <*> genEvidence]
            verdictRefusal (Just kept) verification === Nothing

        it "refuses any verdict on a finding triage dropped or never decided" . hedgehog $ do
            decision <- forAll (Gen.maybe (Gen.filter isDropped genDecision))
            verification <- forAll genVerification
            verdictRefusal decision verification === Just NotKept

    describe "quoteRefusal" $ do
        it "takes a quote cut from the evidence's line, spaces around it trimmed"
            . hedgehog
            $ do
                fileLines <- forAll (genFileOf ['a' .. 'z'])
                n <- forAll (genLineNumberIn fileLines)
                slice <-
                    forAll (Gen.filter (Text.any (/= ' ')) (genSliceOf (fileLines !! (n - 1))))
                (before, after) <- forAll ((,) <$> genSpaces <*> genSpaces)
                let cut = before <> slice <> after
                quoteRefusal (evidenceAt (fromIntegral n) cut) fileLines === Nothing

        it "refuses a quote not on the evidence's line" . hedgehog $ do
            fileLines <- forAll (genFileOf ['a' .. 'm'])
            n <- forAll (genLineNumberIn fileLines)
            cut <- forAll ((<> "z") <$> genLineOf ['a' .. 'z'])
            let at = evidenceAt (fromIntegral n) cut
            quoteRefusal at fileLines === Just (QuoteNotAt at)

        it "takes a line escaped as a JSON string body as a quote of that line"
            . hedgehog
            $ do
                fileLines <- forAll (genFileOf "ab\\\"")
                n <- forAll (genLineNumberIn fileLines)
                let escaped = jsonStringBody (fileLines !! (n - 1))
                quoteRefusal (evidenceAt (fromIntegral n) escaped) fileLines === Nothing

        it "refuses a quote whose raw and unescaped forms are both off the line"
            . hedgehog
            $ do
                fileLines <- forAll (genFileOf "ab\\\"")
                n <- forAll (genLineNumberIn fileLines)
                cut <- forAll ((<> "z") <$> genLineOf "ab\\\"z")
                let at = evidenceAt (fromIntegral n) cut
                quoteRefusal at fileLines === Just (QuoteNotAt at)

        it "takes a quote whose double quotes a verifier escaped" $
            quoteRefusal
                (evidenceAt 1 "run: echo \\\"${{ github.event.comment.body }}\\\"")
                ["        run: echo \"${{ github.event.comment.body }}\""]
                `shouldBe` Nothing

        it "takes a quote whose backslash a verifier escaped" $
            quoteRefusal (evidenceAt 1 "split \"\\\\n\"") ["xs = split \"\\n\" s"]
                `shouldBe` Nothing

        it "refuses an escaped quote off the line, showing it raw" $ do
            let at = evidenceAt 1 "echo \\\"x\\\""
            fmap renderRefusal (quoteRefusal at ["echo \"y\""])
                `shouldBe` Just "the quote `echo \\\"x\\\"` is not on src/a.hs:1"

        it "refuses a line past the file's end" . hedgehog $ do
            fileLines <- forAll (Gen.list (Range.linear 0 20) (genLineOf ['a' .. 'z']))
            past <- forAll (Gen.int (Range.linear 1 5))
            let at = evidenceAt (fromIntegral (length fileLines + past)) "a"
            quoteRefusal at fileLines === Just (QuoteNotAt at)

        it "takes a quote on a CRLF file's line" $
            quoteRefusal (evidenceAt 1 "x = 1") ["let x = 1\r"] `shouldBe` Nothing

        it "refuses a quote that stands only on another line" $ do
            let at = evidenceAt 1 "x = 1"
            quoteRefusal at ["let y = 2", "let x = 1"] `shouldBe` Just (QuoteNotAt at)

        it "refuses a quote spanning two lines' text" $ do
            let at = evidenceAt 1 "a b"
            quoteRefusal at ["a", "b"] `shouldBe` Just (QuoteNotAt at)

    describe "renderRefusal" $ do
        it "names the place a quote is not at" $
            renderRefusal (QuoteNotAt (evidenceAt 3 "  x = 1 "))
                `shouldBe` "the quote `x = 1` is not on src/a.hs:3"

        it "names the severity that needs a reach and an entry point's own reach" $
            renderRefusal (NoReach Blocker)
                `shouldBe` "a Proven Blocker needs a reach: the locations from an entry point to the flagged line. \
                           \An entry point with no caller, such as a CLI or a script, is its own reach: \
                           \the lines that read argv or main, or the workflow step or cron line that runs it"

        it "names the file read for a missing file or base" $
            map renderRefusal [FileAbsent (evidenceAt 3 "x"), NoBase (evidenceAt 3 "x")]
                `shouldSatisfy` all (Text.isInfixOf "src/a.hs:3")

-- | A checkout holding every path a shard ports from.
onDisk :: Path -> Bool
onDisk = const True

-- | One file more than a shard may cover: @src/F1.hs@, @src/F2.hs@ and on.
overCap :: [DiffFile]
overCap = [changed ("src/F" <> tshow n <> ".hs") | n <- [1 .. maxShardFiles + 1]]

-- | The files, the first one changed.
onFirst :: (DiffFile -> DiffFile) -> [DiffFile] -> [DiffFile]
onFirst change' files = map change' (take 1 files) <> drop 1 files

{- | A directory of the diff and what the plan assigns of it: the directory,
some of its files, or nothing.
-}
data Area = Area {name :: Text, files :: [DiffFile], assignment :: Assignment}
    deriving stock (Show)

data Assignment = WholeDir | SomeFiles [Path] | Left'
    deriving stock (Show)

{- | One to four areas under distinct names, some a prefix of another
(@src@, @src2@), each of one to three files, some filtered: the first area
is always assigned whole, so every plan has a shard.
-}
genAreas :: Gen [Area]
genAreas = do
    names <- Gen.subsequence ["srcx", "src2", "lib", "lib-old"]
    traverse
        area
        (zip (const (pure WholeDir) : repeat genAssignment) ("src" : names))
  where
    area (assign, name) = do
        count <- Gen.int (Range.linear 1 3)
        files <- traverse (fileIn name) [1 .. count]
        assignment <- assign files
        pure (Area name files assignment)
    fileIn name n =
        diffFile (path (name <> "/f" <> tshow n <> ".hs")) Modified
            <$> genFiltered
            <*> pure []

-- | What the plan assigns of an area of these files.
genAssignment :: [DiffFile] -> Gen Assignment
genAssignment files =
    Gen.choice
        [ pure WholeDir
        , SomeFiles . map (.path) <$> Gen.filter (not . null) (Gen.subsequence files)
        , pure Left'
        ]

-- | The paths the plan assigns of the area.
assignedIn :: Area -> [Path]
assignedIn area = case area.assignment of
    WholeDir -> [path area.name]
    SomeFiles paths -> paths
    Left' -> []

-- | Whether the generator put the file in a shard, by what it drew: no cover rule recomputed.
isAssigned :: Assignment -> Path -> Bool
isAssigned assignment file = case assignment of
    WholeDir -> True
    SomeFiles paths -> file `elem` paths
    Left' -> False

{- | The entries split over one to three shards, the first entry in two when
they overlap; two or more end with seams.
-}
shardsOf :: Bool -> NonEmpty Path -> [Shard]
shardsOf overlap entries = case mapMaybe nonEmpty parts of
    [one] -> [shardOver (shardId "s0") one]
    several ->
        zipWith shardOver ids several
            <> [shardOver (shardId "seams") (NonEmpty.head entries :| [])]
  where
    ids = [shardId ("s" <> tshow n) | n <- [0 :: Int ..]]
    parts =
        [ [ entry
          | (i, entry) <- zip [0 :: Int ..] (NonEmpty.toList entries)
          , i `mod` 3 == k
          ]
            <> [NonEmpty.head entries | overlap, k == 1]
        | k <- [0 .. 2]
        ]

-- | Whether a left area's name has an assigned directory's name as its prefix.
prefixTrap :: [Area] -> Bool
prefixTrap areas =
    or
        [ dir.name `Text.isPrefixOf` left.name
        | dir@Area {assignment = WholeDir} <- areas
        , left@Area {assignment = Left'} <- areas
        , dir.name /= left.name
        ]

-- | The requirements of groups 1 to @n@ of a plan, one to each.
soloGroups :: Natural -> [NonEmpty RequirementId]
soloGroups n = [r k :| [] | k <- [1 .. n]]

-- | The edits planting groups 1 to @n@ on the whole diff.
plants :: Natural -> [SlotEdit]
plants = map (PlantSlot . wholeDiff) . groupsTo

-- | A review's locked reviewers: one or more, in the order the lanes run.
genLocked :: Gen [LockedReviewer]
genLocked =
    Gen.filter
        (not . null)
        ( Gen.subsequence
            [HouseRules, Blockers Standard, Regressions, DataModel, Tests]
        )

-- | Planned shards @s1@ to @sn@.
namedShards :: (Enum n, Num n, Show n) => n -> [ShardRef]
namedShards n = [Slot.Planned (shardId ("s" <> tshow k)) | k <- [1 .. n]]

db :: ShardRef
db = Slot.Planned (shardId "db")

-- | A kept finding whose category is not Potential, which needs a reach only at Major or above.
genKept :: Gen Decision
genKept = Kept <$> genSeverity <*> Gen.filter (not . potential) genCategory

-- | A Proven verdict with a reach.
genReachedProof :: Gen Verification
genReachedProof =
    Proven <$> genSeverity <*> genEvidence <*> (Just <$> genReach) <*> genFixVerdict

isDropped :: Decision -> Bool
isDropped = \case
    Kept _ _ -> False
    Dropped _ -> True

-- | The text as the body of a JSON string escapes it (RFC 8259 section 7), for the two characters it must.
jsonStringBody :: Text -> Text
jsonStringBody = Text.replace "\"" "\\\"" . Text.replace "\\" "\\\\"

-- | A file's lines of these letters and spaces, at least one line.
genFileOf :: [Char] -> Gen [Text]
genFileOf = Gen.list (Range.linear 1 20) . genLineOf

-- | The number of one of the file's lines, from 1.
genLineNumberIn :: [Text] -> Gen Int
genLineNumberIn fileLines = Gen.int (Range.linear 1 (length fileLines))

-- | One line's text of these letters and spaces, at least one letter.
genLineOf :: [Char] -> Gen Text
genLineOf letters = do
    letter <- Gen.element letters
    rest <-
        Gen.text (Range.linear 0 30) $
            Gen.frequency [(4, Gen.element letters), (1, pure ' ')]
    pure (Text.cons letter rest)

-- | A part of the text, one character or more.
genSliceOf :: Text -> Gen Text
genSliceOf whole = do
    start <- Gen.int (Range.linear 0 (Text.length whole - 1))
    size <- Gen.int (Range.linear 1 (Text.length whole - start))
    pure . Text.take size . Text.drop start $ whole

genSpaces :: Gen Text
genSpaces = Gen.text (Range.linear 0 3) (pure ' ')

-- | Evidence in @src/a.hs@.
evidenceAt :: Natural -> Text -> Evidence
evidenceAt = quoted "src/a.hs"
