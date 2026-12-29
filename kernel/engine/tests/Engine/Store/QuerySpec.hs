-- | A report's @--since@ and @--until@: any RFC 3339 date-time, as the store's UTC text; a usage range's bounds.
module Engine.Store.QuerySpec (spec) where

import Data.Maybe (fromMaybe)
import Engine.Store.Query (
    Bounds (..),
    Period (..),
    Range (..),
    boundsAt,
    parseBound,
 )
import Shared.Stored.Field qualified as Field
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
    describe "boundsAt" $ do
        let at = fmap (Field.encode Field.time) . parseBound
            encoded bounds =
                ( Field.encode Field.time <$> bounds.since
                , Field.encode Field.time <$> bounds.until
                )
            now = fromMaybe (error "a time") (parseBound "2026-12-16T12:00:00Z")
        it "keeps --since and --until as given, whatever the time" $
            map
                (encoded . boundsAt now)
                [ Between Nothing Nothing
                , Between (parseBound "2026-12-01T00:00:00Z") Nothing
                , Between Nothing (parseBound "2026-12-02T00:00:00Z")
                , Between (parseBound "2026-12-01T00:00:00Z") (parseBound "2026-12-02T00:00:00Z")
                ]
                `shouldBe` [ (Nothing, Nothing)
                           , (at "2026-12-01T00:00:00Z", Nothing)
                           , (Nothing, at "2026-12-02T00:00:00Z")
                           , (at "2026-12-01T00:00:00Z", at "2026-12-02T00:00:00Z")
                           ]
        it "starts a --window its period before now, with no end" $
            map (encoded . boundsAt now . Trailing) [FiveHours, Week]
                `shouldBe` [ (at "2026-12-16T07:00:00Z", Nothing)
                           , (at "2026-12-09T12:00:00Z", Nothing)
                           ]
    describe "parseBound" $ do
        it "takes Z, an offset and any fraction, as UTC" $
            map
                (fmap (Field.encode Field.time) . parseBound)
                [ "2026-11-27T09:00:00Z"
                , "2026-11-27T11:00:00.5+02:00"
                , "2026-11-27T09:00:00.123456Z"
                ]
                `shouldBe` map
                    Just
                    [ "2026-11-27T09:00:00.000Z"
                    , "2026-11-27T09:00:00.500Z"
                    , "2026-11-27T09:00:00.124Z"
                    ]

        it
            "rounds a fraction past the millisecond up, so an earlier stored time stays before it"
            $ fmap (Field.encode Field.time) (parseBound "2026-11-27T23:59:59.9995Z")
                `shouldBe` Just "2026-11-28T00:00:00.000Z"

        it "refuses what is no date-time" $
            map parseBound ["yesterday", "2026-11-27", "2026-11-27T09:00:00"]
                `shouldBe` [Nothing, Nothing, Nothing]
