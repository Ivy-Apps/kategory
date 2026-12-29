{- | What a taken event leaves: an add a first version, a change the next, a
drop a tombstone.
-}
module Facts.Requirements.Logic.EvolveSpec (spec) where

import Data.Either (isRight)
import Facts.Requirements.Data.Derived.State (Versioned (..), empty, live)
import Facts.Requirements.Data.Stored.Event (RequirementEvent (..))
import Facts.Requirements.Data.Stored.Requirement (Requirement (..))
import Facts.Requirements.Logic.Decide (changed, decide, dropped)
import Facts.Requirements.Logic.Evolve (evolve)
import Facts.Requirements.Testlib.Edits (
    add,
    drop',
    edited,
    genEdit,
    lenient,
    plan,
 )
import Facts.Requirements.Testlib.RequirementGen (eventId, genRequirementEvent)
import Facts.Requirements.View.Lines (markdown)
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.RequirementId (Version (..))
import Shared.Testlib.Spelled (requirementId, titled)
import Shared.Testlib.TextGen (genNonBlank)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "requirements" $ do
    describe "change" $ do
        it "makes the text the next version, keeping the source" $
            live <$> changed (r 1) (titled "b") (edited [add "a"])
                `shouldBe` Right [(r 1, Versioned (Version 2) (plan "b"))]

        it "leaves the requirements as they are for the text it has already" $
            changed (r 1) (titled "a") (edited [add "a"])
                `shouldBe` Right (edited [add "a"])

    describe "drop" $ do
        it "leaves the live requirements without it" $
            map fst . live
                <$> dropped (r 1) (edited [add "a", add "b"])
                `shouldBe` Right [r 2]

        it "leaves the requirements as they are for one dropped already" $
            dropped (r 1) (edited [add "a", drop' 1])
                `shouldBe` Right (edited [add "a", drop' 1])

    describe "over the run's log" $ do
        it "folds adds, changes and drops into the run's requirements" $
            markdown
                ( foldl
                    evolve
                    empty
                    [ RequirementAdded (r 1) (plan "a")
                    , RequirementAdded (r 2) (plan "b")
                    , RequirementChanged (r 2) (titled "b2")
                    , RequirementDropped (r 1)
                    ]
                )
                `shouldBe` "- R2 (v2): b2\n"

    describe "laws" $ do
        it "version: a change bumps the version exactly when the text differs"
            . hedgehog
            $ do
                edits <- forAll (Gen.list (Range.linear 1 20) genEdit)
                let before = lenient edits
                case live before of
                    [] -> pure ()
                    alive -> do
                        (rid, Versioned (Version n) requirement) <- forAll (Gen.element alive)
                        text <- forAll (Gen.choice [pure requirement.text, genNonBlank])
                        let same = text == requirement.text
                        cover 10 "the same text" same
                        cover 10 "a new text" (not same)
                        (lookup rid . live <$> changed rid text before)
                            === (Right . Just)
                                ( if same
                                    then Versioned (Version n) requirement
                                    else Versioned (Version (n + 1)) (Requirement requirement.source text)
                                )

        it "own entry: a taken event leaves every other live requirement as it was"
            . hedgehog
            $ do
                before <- lenient <$> forAll (Gen.list (Range.linear 0 12) genEdit)
                event <- forAll (Gen.filter (isRight . decide before) genRequirementEvent)
                let others = filter ((/= eventId event) . fst) . live
                cover 20 "others live" (not (null (others before)))
                others (evolve before event) === others before
  where
    r = requirementId
