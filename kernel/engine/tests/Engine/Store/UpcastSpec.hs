-- | How a chain with a dropped step reads, over a type no kernel has.
module Engine.Store.UpcastSpec (spec) where

import Data.Aeson (Object, Value (..), object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Engine.Store.Upcast (
    Cause (..),
    DropReason (..),
    Upcaster (..),
    Upcasts (..),
    shipped,
    upcastFrom,
 )
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Testlib.JsonGen (genJson, genObject)
import Shared.Testlib.TextGen (genText)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Engine.Store.Upcast" $ do
    it "a_version_at_or_below_a_drop_is_dropped: for the nearest drop's reason"
        . hedgehog
        $ do
            pre <- forAll (genChain genStep)
            why <- forAll genReason
            post <- forAll (genChain genStepOrDrop)
            version <- forAll (genVersion 1 (length pre + 1))
            payload <- forAll genPayload

            cover 5 "a step is below the drop" (version <= fromIntegral (length pre))
            cover 5 "a second drop is above" (any isDrop post)
            readBy (pre <> [Dropped why] <> post) version payload
                === Left (DroppedFor why)

    it "a_version_above_a_drop_reads_as_if_the_step_were_not_there"
        . hedgehog
        $ do
            pre <- forAll (genChain genStep)
            why <- forAll genReason
            post <- forAll (genChain genStepOrDrop)
            version <- forAll (genVersion (length pre + 2) (length pre + length post + 2))
            payload <- forAll genPayload

            let without = readBy (pre <> post) (version - 1) payload
            cover 5 "a step above the drop changes the payload" $
                either (const False) (/= payload) without
            readBy (pre <> [Dropped why] <> post) version payload === without

    it
        "a_version_no_kernel_wrote_is_not_readable: under 1 or past today's, drop or not"
        . hedgehog
        $ do
            chain <- forAll (genChain genStepOrDrop)
            version <-
                forAll $
                    Gen.choice
                        [ Gen.integral (Range.linearFrom 0 minBound 0)
                        , Gen.integral (Range.linear (fromIntegral (length chain) + 2) maxBound)
                        ]
            payload <- forAll genPayload

            cover 5 "the chain holds a drop" (any isDrop chain)
            readBy chain version payload === Left NotReadable

-- | The payload at this version, read by a kernel whose made-up type has this chain.
readBy :: [Upcaster] -> Int64 -> Object -> Either Cause Object
readBy chain = upcastFrom shipped {upcasters = Map.singleton "made_up" chain} "made_up"

isDrop :: Upcaster -> Bool
isDrop = \case
    Dropped _ -> True
    PickVerdictsByText -> False
    TriagedWithCategory -> False
    FilesFiltered -> False
    AfterRetired -> False
    TrivialRetired -> False
    RetierFixesOrMerges -> False

genChain :: Gen Upcaster -> Gen [Upcaster]
genChain = Gen.list (Range.linear 0 4)

genStepOrDrop :: Gen Upcaster
genStepOrDrop = Gen.frequency [(4, genStep), (1, Dropped <$> genReason)]

-- | A step that lifts.
genStep :: Gen Upcaster
genStep =
    Gen.element
        [ PickVerdictsByText
        , TriagedWithCategory
        , FilesFiltered
        , AfterRetired
        , TrivialRetired
        , RetierFixesOrMerges
        ]

genReason :: Gen DropReason
genReason = DropReason <$> genText

genVersion :: Int -> Int -> Gen Int64
genVersion low high = fromIntegral <$> Gen.int (Range.linear low high)

-- | Any object, often with the keys the steps change, in the shape they expect or another.
genPayload :: Gen Object
genPayload = do
    known <- traverse sequenceA =<< Gen.subsequence fields
    KeyMap.union (KeyMap.fromList known) <$> genObject
  where
    fields =
        [ ("verdicts", expected (itemsWith "requirement" (String <$> genText)))
        , ("files", expected (itemsWith "generated" (Bool <$> Gen.bool)))
        , ("after", genJson)
        , ("trivial", Bool <$> Gen.bool)
        , ("decision", expected (Gen.element ["kept", "dropped"]))
        ,
            ( "reason"
            , expected (Gen.element ["out_of_scope", "no_rule", "duplicate", "fixed"])
            )
        ]
    expected shape = Gen.frequency [(9, shape), (1, genJson)]
    itemsWith key value =
        toJSON <$> Gen.list (Range.linear 1 3) (object . pure . (key .=) <$> value)
