{- | @state record decision@ over the doubles: a lead logs what it decided
without the user, wherever its run stands.
-}
module App.Shell.RecordDecisionSpec (spec) where

import App.Testlib.World
import Data.Foldable (for_)
import Engine.Run.Stored.Decision (DecidedBy (Lead), Decision (Decision))
import Engine.Run.Stored.Weight (Weight (..))
import Run.Event (Envelope (..), decisionEvent)
import Shared.Testlib.Spelled (verbatim)
import Test.Hspec (Spec, before, describe, it, shouldBe)

spec :: Spec
spec = describe "state record decision over the doubles" $ before newWorld $ do
    for_
        [ ("a running run", runningRun)
        , ("a stopped run", stoppedRun)
        , ("a finished run", (`driveOut` balancedPath))
        ]
        $ \(name, reach) ->
            it ("logs one in " <> name <> ", state next as before") $ \world -> do
                _ <- reach world
                next <- state world ["next"]
                earlier <- events world

                _ <- called world ["record", "decision", "Kept SQLite"]

                logs <- events world
                again <- state world ["next"]
                drop (length earlier) logs
                    `shouldBe` [decisionEvent (Decision Lead Routine (verbatim "Kept SQLite"))]
                (again.code, again.stdout, again.err)
                    `shouldBe` (next.code, next.stdout, next.err)

    it "prints the decision with its weight before the recorded line" $ \world -> do
        _ <- startedRun world
        important <- called world ["record", "decision", "Kept SQLite", "--important"]
        mistyped <- called world ["record", "decision", "Kept SQLite", "--urgent"]
        (take 1 important, take 1 mistyped)
            `shouldBe` ( ["decision by the lead, important: Kept SQLite"]
                       , ["decision by the lead: Kept SQLite --urgent"]
                       )

    it "keeps the line breaks and spaces of the words" $ \world -> do
        _ <- startedRun world
        succeeds
            world
            ["record", "decision", " Kept  SQLite,\n\na server adds a service\n"]
        logs <- events world
        take 1 (reverse logs)
            `shouldBe` [ decisionEvent
                            ( Decision
                                Lead
                                Routine
                                (verbatim " Kept  SQLite,\n\na server adds a service\n")
                            )
                       ]

    it "refuses blank words with a fix, logging nothing" $ \world -> do
        _ <- startedRun world
        ran <- loggingNothing world $ state world ["record", "decision", " \n "]
        ran
            `shouldRefuseWith` [ "state record: record decision - the decision's words"
                               , "fix: state record decision '<words>' [--important]"
                               ]
  where
    events world = map (.event) <$> logged world
    runningRun world = driveOut world (Record ["fuel.set", "balanced"] : toImplement)
    stoppedRun world = do
        reached <- runningRun world
        succeeds world ["stop", "failed", "no", "access"]
        pure reached
