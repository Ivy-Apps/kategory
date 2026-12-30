module Processes.Relay.View.BackendSpec (spec) where

import Data.Aeson (Object, ToJSON, Value (Object), encode, object, toJSON, (.=))
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Processes.Relay.Data.Derived.Backend
import Processes.Relay.Data.Derived.Environment (knownName)
import Processes.Relay.Data.Derived.Limits (limitsOf)
import Processes.Relay.View.Backend (readBackend)
import Shared.Stored.StepArtifact (knownNonBlank)
import Shared.Testlib.Spelled (absolutePath, spelled)
import Test.Hspec (Expectation, Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "the backend's data file" $ do
    it "is read whole" $
        readBackend (bytes file)
            `shouldBe` Just
                Backend
                    { command =
                        Command
                            { program = absolutePath "/bin/agent"
                            , arguments = ["--settings", "/etc/s.json"]
                            }
                    , login = "auth" :| ["status"]
                    , pidVariable = knownName "AGENT_PID"
                    , drops = Set.fromList (map knownName ["AGENT_PID", "AGENT_SESSION"])
                    , flags =
                        Map.fromList
                            [ (knownNonBlank "--name", FromSessionName Always)
                            , (knownNonBlank "--mode", FromVariable (knownName "MODE" :| []))
                            ,
                                ( knownNonBlank "--phone"
                                , FromSessionName (AnyOf (knownName "A" :| [knownName "B"]))
                                )
                            ]
                    , trust = absolutePath "/bin/trust"
                    , limits = spelled "no limits" id (limitsOf 20 5 30 10 60)
                    }

    it "is refused when it is no JSON object" $
        for_ ["", "{", "[]", Lazy.toStrict (encode file) <> "}"] $ \raw ->
            readBackend raw `shouldSatisfy` isNothing

    it "is refused without any one of its keys" $
        for_ (KeyMap.keys file) $ \key ->
            refused (KeyMap.delete key file)

    it "is refused with a key it does not know" $
        refused (set "drops" ([] :: [Text]) file)

    it "is refused with no program, or one by a relative path" $
        for_ [[], ["agent"]] $ \command ->
            refused (set "command" (command :: [Text]) file)

    it "is refused with no login command, which would start an agent" $
        refused (set "login" ([] :: [Text]) file)

    it "is refused with a name no variable can have" $
        for_ ["", "A=B"] $ \name ->
            refused (set "drop" [name :: Text] file)

    it "is refused with a limit of no seconds, or an unknown one" $ do
        refused (set "seconds" (set "poll" (0 :: Int) limits) file)
        refused (set "seconds" (set "wait" (1 :: Int) limits) file)

    describe "a flag rule" $ do
        it "is refused without when, value or flag" $
            for_ (KeyMap.keys always) $ \key ->
                refusedRules [KeyMap.delete key always]

        it "is refused with a when that names no variable" $
            for_ [toJSON ([] :: [Text]), "sometimes"] $ \when' ->
                refusedRules [set "when" when' always]

        it "is refused when it takes a variable's value and names none" $
            refusedRules [set "value" ("variable" :: Text) always]

        it "is refused with an unknown value source or key" $ do
            refusedRules [set "value" ("session" :: Text) always]
            refusedRules [set "unless" ("always" :: Text) always]

        it "is refused when another has its flag" $
            refusedRules [always, always]

file :: Object
file =
    KeyMap.fromList
        [ "command" .= ["/bin/agent", "--settings", "/etc/s.json" :: Text]
        , "login" .= ["auth", "status" :: Text]
        , "pidVariable" .= ("AGENT_PID" :: Text)
        , "drop" .= ["AGENT_PID", "AGENT_SESSION" :: Text]
        , "flags"
            .= [ Object always
               , object
                    [ "when" .= ["MODE" :: Text]
                    , "flag" .= ("--mode" :: Text)
                    , "value" .= ("variable" :: Text)
                    ]
               , object
                    [ "when" .= ["A", "B" :: Text]
                    , "flag" .= ("--phone" :: Text)
                    , "value" .= ("session-name" :: Text)
                    ]
               ]
        , "trust" .= ("/bin/trust" :: Text)
        , "seconds" .= limits
        ]

always :: Object
always =
    KeyMap.fromList
        [ "when" .= ("always" :: Text)
        , "flag" .= ("--name" :: Text)
        , "value" .= ("session-name" :: Text)
        ]

limits :: Object
limits =
    KeyMap.fromList
        [ "open" .= (20 :: Int)
        , "answer" .= (5 :: Int)
        , "idle" .= (30 :: Int)
        , "end" .= (10 :: Int)
        , "poll" .= (60 :: Int)
        ]

bytes :: Object -> ByteString
bytes = Lazy.toStrict . encode

refused :: Object -> Expectation
refused changed = readBackend (bytes changed) `shouldSatisfy` isNothing

refusedRules :: [Object] -> Expectation
refusedRules rules = refused (set "flags" rules file)

set :: (ToJSON a) => Key -> a -> Object -> Object
set key = KeyMap.insert key . toJSON
