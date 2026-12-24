{- | @state chief admin@ over the doubles: which line of chief's run it takes,
who may ask, and that it logs nothing.
-}
module State.Cli.Shell.ChiefAdminSpec (spec) where

import Data.Aeson (Value (Null), decodeStrict, object, (.=))
import Data.Foldable (for_)
import Data.IORef (IORef)
import Data.Text (Text)
import Data.Text qualified as Text
import State.Cli.Shell qualified as Shell
import State.Cli.Shell.World
import State.Run.Id (parseRunId)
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
        (ran.code, decodeStrict ran.stdout, after')
            `shouldBe` ( 0
                       , Just
                            ( object
                                [ "session" .= ("04050607-0809-4a0b-8c0d-0e0f10111213" :: Text)
                                , "order" .= (run <> ":" <> order)
                                , "prompt"
                                    .= Text.intercalate
                                        "\n"
                                        [ "/deploy web "
                                        , ""
                                        , "Chief sent this prompt, the agent that manages the user's sessions. The user did not type it here."
                                        , "The user's words that ask for it, line "
                                            <> run
                                            <> ":"
                                            <> order
                                            <> " of chief's log:"
                                        , "deploy web"
                                        , "End of the user's words."
                                        ]
                                ]
                            )
                       , before'
                       )

    describe "the line it takes" $ do
        it "is not one that was replaced" $ \world -> do
            _ <- chiefOf world
            old <- told world ["deploy web"]
            _ <- told world ["do not deploy", "--replaces", old]

            refusesOrder world old

        it "is a replaced one again once the line that replaced it is void" $ \world -> do
            _ <- chiefOf world
            old <- told world ["deploy web"]
            new <- told world ["do not deploy", "--replaces", old]
            _ <- succeeded =<< state world ["void", new, "misheard"]

            refusesOrder world new
            ran <- state world (adminOn old)

            ran.code `shouldBe` 0

        it "is not a void one" $ \world -> do
            _ <- chiefOf world
            order <- told world ["deploy web"]
            _ <- succeeded =<< state world ["void", order, "misheard"]

            refusesOrder world order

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
            run <- maybe (fail "no run id") pure . parseRunId =<< chiefOf world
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
    _ <-
        succeeded =<< state world (["record", "instructed", "permission"] <> words')
    Text.pack . show . length <$> loggedEvents world

adminOn :: Text -> [Text]
adminOn order = ["chief", "admin", "--order", order, "/deploy web"]

refusesOrder :: IORef World -> Text -> IO ()
refusesOrder world order = do
    run <- runOf world
    refused <- refusal world "" (adminOn order)
    refused
        `shouldBe` ( "state chief: --order "
                        <> run
                        <> ":"
                        <> order
                        <> " - no instruction in force has this seq: name the user's line that asks for the session"
                   ,
                       [ "state record instructed permission '<the user's words that ask for it>'  # only once the user said them: then --order its seq"
                       ]
                   )
