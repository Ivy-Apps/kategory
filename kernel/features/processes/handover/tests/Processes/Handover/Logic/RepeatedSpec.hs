module Processes.Handover.Logic.RepeatedSpec (spec) where

import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, assert, cover, evalMaybe, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Handover.Api (Rank (..), Words (..), standsIn)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "which words of a packet stand in it twice" $ do
    it "points only at a text that prints whole and holds the words" . hedgehog $ do
        said <- forAll genSaid
        let pointers = standsIn said
            byKey = Map.fromList [(one.key, one) | one <- said]
        cover 40 "a pointer" (not (Map.null pointers))
        for_ (Map.toList pointers) $ \(from, to) -> do
            one <- evalMaybe (Map.lookup from byKey)
            over <- evalMaybe (Map.lookup to byKey)
            assert over.whole
            assert (Text.strip one.text `Text.isInfixOf` over.text)
            -- So no pointer leads to a pointer, and none in a circle.
            Map.lookup to pointers === Nothing

    it "prints each text once: of equal ones that print whole, one stands"
        . hedgehog
        $ do
            said <- forAll genSaid
            let standing =
                    [ Text.strip one.text
                    | one <- said
                    , one.whole
                    , Map.notMember one.key (standsIn said)
                    , not (Text.null (Text.strip one.text))
                    ]
            cover
                20
                "equal texts"
                (length said > length (Map.fromList [(one.text, ()) | one <- said]))
            length standing === length (Map.fromList (map (,()) standing))

    it "says the same whatever order the texts come in" . hedgehog $ do
        said <- forAll genSaid
        mixed <- forAll (Gen.shuffle said)
        standsIn mixed === standsIn said

    for_
        [ ("the longest stands over the goal", [goal "b", user 2 "a b"], [(1, 2)])
        ,
            ( "of equal texts the goal stands over an older one"
            , [user 0 "a", goal "a"]
            , [(0, 1)]
            )
        , ("of equal texts the oldest stands", [user 3 "a", user 2 "a"], [(3, 2)])
        ,
            ( "the user's own words stand over an equal, older answer"
            , [Words 2 2 "a" OfAnswer True, user 3 "a"]
            , [(2, 3)]
            )
        ,
            ( "a longer answer stands over the user's words"
            , [answer "a b", user 3 "a"]
            , [(3, 2)]
            )
        , ("words cut out of a longer word stay", [user 2 "art", user 3 "start"], [])
        , ("blank words stay", [user 2 " ", user 3 "a b"], [])
        ,
            ( "a text that does not print whole holds none"
            , [Words 2 2 "a b" OfGoal False, user 3 "a"]
            , []
            )
        ]
        $ \(what, said, pointers) ->
            it what $ standsIn said `shouldBe` Map.fromList pointers
  where
    goal text = Words 1 1 text OfGoal True
    user n text = Words n n text OfUser True
    answer text = Words 2 2 text OfAnswer True

genSaid :: Gen [Words Natural]
genSaid = do
    texts <- Gen.list (Range.constant 2 8) genWords
    sequenceA
        [ Words n n text
            <$> Gen.enumBounded
            <*> Gen.frequency [(4, pure True), (1, pure False)]
        | (n, text) <- zip [1 ..] texts
        ]

-- | Few words, so one text often holds another.
genWords :: Gen Text
genWords =
    Text.intercalate " "
        <$> Gen.list (Range.constant 0 4) (Gen.element ["a", "b", "ab"])
