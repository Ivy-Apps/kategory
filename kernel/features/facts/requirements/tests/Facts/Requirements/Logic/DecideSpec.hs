-- | Which events of a requirement are taken, and why one is refused.
module Facts.Requirements.Logic.DecideSpec (spec) where

import Control.Monad (foldM)
import Data.Either (isRight)
import Facts.Requirements.Data.Derived.State (
    Refusal (..),
    empty,
    live,
    nextId,
 )
import Facts.Requirements.Data.Stored.Event (RequirementEvent (..))
import Facts.Requirements.Logic.Decide (added, changed, decide, dropped)
import Facts.Requirements.Logic.Evolve (evolve)
import Facts.Requirements.Testlib.Edits (
    add,
    drop',
    edited,
    genEdit,
    lenient,
    plan,
 )
import Facts.Requirements.Testlib.RequirementGen (
    eventId,
    genRequirementEvent,
 )
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Testlib.Spelled (requirementId, titled)
import Shared.Testlib.TextGen (genNonBlank)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "requirements" $ do
    describe "ids" $ do
        it "refuses an add under an id taken already, a dropped one's included" $
            map
                (added (r 1) (plan "c"))
                [edited [add "a"], edited [add "a", drop' 1]]
                `shouldBe` [Left (Taken (r 1)), Left (Taken (r 1))]

    describe "change" $ do
        it "refuses an id the run never took" $
            changed (r 2) (titled "b") (edited [add "a"])
                `shouldBe` Left (Unknown (r 2))

        it "refuses a dropped requirement" $
            changed (r 1) (titled "b") (edited [add "a", drop' 1])
                `shouldBe` Left (Dropped (r 1))

    describe "drop" $ do
        it "refuses an id the run never took" $
            dropped (r 1) empty `shouldBe` Left (Unknown (r 1))

    describe "over the run's log" $ do
        it "refuses a change of a dropped requirement" $
            foldM
                (\requirements event -> evolve requirements event <$ decide requirements event)
                empty
                [ RequirementAdded (r 1) (plan "a")
                , RequirementDropped (r 1)
                , RequirementChanged (r 1) (titled "b")
                ]
                `shouldBe` Left (Dropped (r 1))

    describe "laws" $ do
        it
            "refusal: an add needs a free id, a change a live one, a drop one ever taken; each refusal names the id"
            . hedgehog
            $ do
                requirements <- lenient <$> forAll (Gen.list (Range.constant 0 20) genEdit)
                -- 'lenient' adds under 'nextId' alone, so every id below it was taken.
                let takenIds = takeWhile (< nextId requirements) (map r [1 ..])
                    droppedIds = filter (`notElem` map fst (live requirements)) takenIds
                -- A change of a dropped id is rare among events on any id, so it is drawn on its own too.
                event <-
                    forAll . Gen.frequency $
                        (6, genRequirementEvent)
                            : [ (1, RequirementChanged <$> Gen.element droppedIds <*> genNonBlank)
                              | not (null droppedIds)
                              ]
                let rid = eventId event
                    wasTaken = rid < nextId requirements
                    isLive = rid `elem` map fst (live requirements)
                    expected = case event of
                        RequirementAdded _ _
                            | wasTaken -> Left (Taken rid)
                            | otherwise -> Right ()
                        RequirementChanged _ _
                            | isLive -> Right ()
                            | wasTaken -> Left (Dropped rid)
                            | otherwise -> Left (Unknown rid)
                        RequirementDropped _
                            | wasTaken -> Right ()
                            | otherwise -> Left (Unknown rid)
                cover 10 "taken" (isRight expected)
                cover 5 "an id taken already" (expected == Left (Taken rid))
                cover 2 "a dropped id" (expected == Left (Dropped rid))
                cover 5 "an id never taken" (expected == Left (Unknown rid))
                decide requirements event === expected
  where
    r = requirementId
