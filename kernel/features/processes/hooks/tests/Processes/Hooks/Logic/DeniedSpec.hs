module Processes.Hooks.Logic.DeniedSpec (spec) where

import Data.Foldable (for_)
import Data.Text (Text)
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Processes.Hooks.Data.Stored.Denial (
    Denial (..),
    DeniedCall (..),
    Denier (..),
    GuardName (..),
    ToolName (..),
 )
import Processes.Hooks.Logic.Denied
import Run.Testlib.ObservationGen (genDenial)
import Shared.Stored.Id (Key (Main))
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "denialRun" $ do
    it
        "logs any denial but the kernel's own in the caller's run, else its session's"
        $ hedgehog
        $ do
            denial <- forAll genDenial
            lead <- forAll Gen.bool
            bound <- forAll genBound
            cover 10 "own run" (bound == OwnRun own)
            cover 10 "session's run" (bound == SessionRun session)

            denialRun lead bound denial === runOf bound

    it "logs no denial of a hand-back or by the spawn hook, which logged it" $ hedgehog $ do
        hook <- forAll (Gen.element ["state-handback", "state-spawn"])
        denial <- forAll (by hook <$> genDenial)
        lead <- forAll Gen.bool
        bound <- forAll genBound

        denialRun lead bound denial === Nothing

    it "logs every shell call the route hook denies" $ hedgehog $ do
        denial <- forAll (by "state-route" <$> genDenial)
        command <- forAll (Gen.element ["", "state show", "git push"])
        lead <- forAll Gen.bool
        bound <- forAll genBound

        denialRun lead bound (calling (ShellCall command) denial) === runOf bound

    describe "of another call the route hook denies"
        $ for_
            [
                ( "skips a lead's in its own run, a spawn logged as refused"
                , True
                , OwnRun own
                , Nothing
                )
            , ("logs a worker's in its own run", False, OwnRun own, Just own)
            ,
                ( "logs an unbound lead's in its session's run"
                , True
                , SessionRun session
                , Just session
                )
            ,
                ( "logs an unbound worker's in its session's run"
                , False
                , SessionRun session
                , Just session
                )
            ]
        $ \(name, lead, bound, logs) ->
            it name $ denialRun lead bound routedSpawn `shouldBe` logs
  where
    own = runId "0a1b2c3d"
    session = runId "5e6f7a8b"
    genBound = Gen.element [OwnRun own, SessionRun session, Nowhere]
    runOf = \case
        OwnRun run -> Just run
        SessionRun run -> Just run
        Nowhere -> Nothing
    routedSpawn =
        Denial
            Main
            Nothing
            (OtherCall (ToolName "Task"))
            (Guard (GuardName "state-route"))
            "held"

-- | The denial, made by this hook.
by :: Text -> Denial -> Denial
by hook denial = denial {denier = Guard (GuardName hook)}

-- | The denial, of this call.
calling :: DeniedCall -> Denial -> Denial
calling call denial = denial {denied = call}
