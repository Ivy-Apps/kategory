-- | Generators of JSON: any value, and I-JSON's with its integers' edges.
module Shared.Testlib.JsonGen (
    genJson,
    genObject,
    edgeNumbers,
    genJsonOf,
    genObjectOf,
    genIJson,
    genIJsonNatural,
) where

import Data.Aeson (Object, Value (..), toJSON)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Stored.IJson (IJson, ijsonOf)
import Shared.Testlib.TextGen (genText)

-- | Any JSON value, its numbers at the edges of I-JSON's integers.
genJson :: Gen Value
genJson = genJsonOf edgeNumbers

-- | Any JSON object, its keys any text.
genObject :: Gen Object
genObject = genObjectOf edgeNumbers

-- | Numbers at the edges of I-JSON's integers, and past them.
edgeNumbers :: Gen Value
edgeNumbers =
    Number
        <$> Gen.element [0, -1, 7, 1.5, 9007199254740991, 9007199254740992, 1e300]

{- | A stopgap's value: I-JSON, its integers within 2^53-1 either way, under
the cap and not null at the top.
-}
genIJson :: Gen IJson
genIJson =
    Gen.mapMaybe
        (either (const Nothing) Just . ijsonOf)
        ( genJsonOf
            ( Number
                <$> Gen.element [0, -1, 7, 1.5, 1e-300, 9007199254740991, -9007199254740991]
            )
        )

-- | Any JSON value, its numbers drawn from these.
genJsonOf :: Gen Value -> Gen Value
genJsonOf numbers =
    Gen.recursive
        Gen.choice
        [pure Null, Bool <$> Gen.bool, numbers, String <$> genText]
        [ toJSON <$> Gen.list (Range.linear 0 3) (genJsonOf numbers)
        , Object <$> genObjectOf numbers
        ]

genObjectOf :: Gen Value -> Gen Object
genObjectOf numbers =
    KeyMap.fromList
        <$> Gen.list
            (Range.linear 0 3)
            ((,) . Key.fromText <$> genText <*> genJsonOf numbers)

{- | An I-JSON integer (RFC 7493 s2.2), 0 to 2^53-1, its two edges drawn
often: the log's only payload integer, a voided seq, stays in that range.
-}
genIJsonNatural :: Gen Natural
genIJsonNatural =
    Gen.frequency
        [ (1, pure 0)
        , (1, pure (2 ^ (53 :: Int) - 1))
        , (8, Gen.integral (Range.linear 0 (2 ^ (53 :: Int) - 1)))
        ]
