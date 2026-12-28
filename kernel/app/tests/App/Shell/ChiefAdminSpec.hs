{- | @state chief admin@ over the doubles: which line of chief's run it takes,
who may ask, and that it logs nothing.
-}
module App.Shell.ChiefAdminSpec (spec) where

import App.Shell qualified as Shell
import App.Testlib.ChiefWorld (chiefLogs)
import App.Testlib.World
import Data.Aeson (Value (Null), decodeStrict, object, (.=))
import Data.Foldable (for_)
import Data.IORef (IORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Api (RoadmapEvent (DeployRequested))
import Facts.Roadmap.Testlib.Fixtures (added, lower, prSet, seenMerged)
import Run.Event (Event (Roadmap))
import System.Exit (ExitCode (ExitFailure))
import Test.Hspec (Spec, before, describe, it, shouldBe)

spec :: Spec
spec = describe "state chief admin over the doubles" $ before newWorld $ do
    it "prints the start on the user's line as one JSON object, and logs nothing" $ \world -> do
        run <- chiefOf world
        order <- told world ["deploy web"]
        before' <- loggedEvents world

        ran <- state world (adminOn order)

        after' <- loggedEvents world
        let line = run <> ":" <> order
            printed =
                object
                    [ "session" .= ("04050607-0809-4a0b-8c0d-0e0f10111213" :: Text)
                    , "order" .= line
                    , "prompt"
                        .= Text.intercalate
                            "\n"
                            [ "/deploy web "
                            , ""
                            , "Chief sent this prompt, the agent that manages the user's sessions. The user did not type it here."
                            , "The user's words that ask for it, line " <> line <> " of chief's log:"
                            , "deploy web"
                            , "End of the user's words."
                            ]
                    ]
        (ran.code, decodeStrict ran.stdout, after')
            `shouldBe` (0, Just printed, before')

    describe "the line it takes" $ do
        it "is not one that was replaced" $ \world -> do
            old <- toldToDeploy world
            _ <- told world ["do not deploy", "--replaces", old]

            refusesOrder world old

        it "is a replaced one again once the line that replaced it is void" $ \world -> do
            old <- toldToDeploy world
            new <- told world ["do not deploy", "--replaces", old]
            succeeds world ["void", new, "misheard"]

            refusesOrder world new
            ran <- state world (adminOn old)

            ran.code `shouldBe` 0

        it "is not a void one" $ \world -> do
            order <- toldToDeploy world
            succeeds world ["void", order, "misheard"]

            refusesOrder world order

        it "is the autonomous mode's for a deploy the roadmap waits for" $ \world -> do
            mode <- modeOn world
            chiefLogs world (Roadmap <$> [added, prSet, seenMerged, DeployRequested lower])

            ran <- state world (admin mode deployOfLower)

            ran.code `shouldBe` 0

        it "is not the mode's once the mode is off" $ \world -> do
            mode <- modeOn world
            chiefLogs world (Roadmap <$> [added, prSet, seenMerged, DeployRequested lower])
            succeeds world ["chief", "autonomous", "off", "I'm back"]

            refusesFor world mode deployOfLower notInForce

        it "is not the mode's for a prompt that asks for no deploy of the roadmap" $ \world -> do
            mode <- modeOn world

            refusesFor
                world
                mode
                "/deploy web"
                "the autonomous mode's line starts only a deploy of the roadmap: the prompt must end with exactly 'Roadmap deploy of <item>.'"

        it "is not the mode's for a deploy nobody logged as requested" $ \world -> do
            mode <- modeOn world
            chiefLogs world (Roadmap <$> [added, prSet, seenMerged])

            refusesFor
                world
                mode
                deployOfLower
                "the autonomous mode's line starts only a deploy the roadmap waits for: that of lower is not logged as requested, is live already, or is parked"

        it "is no other event, nor a seq the log lacks" $ \world -> do
            _ <- chiefOf world

            for_ ["1", "99"] (refusesOrder world)

    describe "who may ask" $ do
        it "is chief alone, refused as check refuses" $ \world -> do
            run <- chiefOf world
            order <- told world ["deploy web"]
            takenOverBy world "s2" Null run

            checked <- refusal world "" ["chief", "check"]
            refused <- refusal world "" (adminOn order)

            refused `shouldBe` checked

        it "is no session whose run another takes over before the lock" $ \world -> do
            run <- parsedRunId =<< chiefOf world
            order <- told world ["deploy web"]

            code <- inWorld world (takenOverFirst run (Shell.main (adminOn order)))

            code `shouldBe` ExitFailure 2

    it "refuses a prompt that is too long with the user's line" $ \world -> do
        _ <- chiefOf world
        order <- told world [Text.replicate 12000 "a"]

        (said, fixes) <- refusal world "" (adminOn order)

        (Text.isPrefixOf "state chief: the prompt - the prompt would be 12" said, fixes)
            `shouldBe` (True, ["state chief admin --help"])

    describe "its grammar"
        $ for_
            [ (["--order", "x", "go"], "seq x - a seq is a line's number in the log, from 1")
            ,
                ( ["--order", "2", " "]
                , "the prompt - it is not blank and does not start with -"
                )
            ,
                ( ["--order", "2", "--", "-p"]
                , "the prompt - it is not blank and does not start with -"
                )
            ]
        $ \(argv, said) -> it ("refuses " <> show argv) $ \world -> do
            _ <- chiefOf world

            refused <- refusal world "" (["chief", "admin"] <> argv)

            refused `shouldBe` ("state chief: " <> said, ["state chief admin --help"])

-- | The user's words, logged to the run chief leads, with any more arguments: the line's seq.
told :: IORef World -> [Text] -> IO Text
told world words' = do
    succeeds world (["record", "instructed", "permission"] <> words')
    lastLine world

-- | The user turned the autonomous mode on for a chief: the seq of its line.
modeOn :: IORef World -> IO Text
modeOn world = do
    _ <- chiefOf world
    succeeds world ["chief", "autonomous", "on", "go on, deploy web"]
    lastLine world

-- | The seq of the last line of chief's run.
lastLine :: IORef World -> IO Text
lastLine world = Text.pack . show . length <$> loggedEvents world

-- | A chief the user told to deploy web: the line's seq.
toldToDeploy :: IORef World -> IO Text
toldToDeploy world = chiefOf world *> told world ["deploy web"]

adminOn :: Text -> [Text]
adminOn order = admin order "/deploy web"

admin :: Text -> Text -> [Text]
admin order prompt = ["chief", "admin", "--order", order, prompt]

deployOfLower :: Text
deployOfLower = "/deploy web. Roadmap deploy of lower."

notInForce :: Text
notInForce =
    "no instruction in force has this seq: name the user's line that asks for the session"

refusesOrder :: IORef World -> Text -> IO ()
refusesOrder world order = refusesFor world order "/deploy web" notInForce

-- | A start with this prompt on this line is refused, and why.
refusesFor :: IORef World -> Text -> Text -> Text -> IO ()
refusesFor world order prompt why = do
    run <- runOf world
    refused <- refusal world "" (admin order prompt)
    refused
        `shouldBe` ( "state chief: --order "
                        <> run
                        <> ":"
                        <> order
                        <> " - "
                        <> why
                   ,
                       [ "state record instructed permission '<the user's words that ask for it>'  # only once the user said them: then --order its seq"
                       ]
                   )
