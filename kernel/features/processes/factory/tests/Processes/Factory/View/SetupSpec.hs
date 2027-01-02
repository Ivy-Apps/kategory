module Processes.Factory.View.SetupSpec (spec) where

import Data.Aeson (Object, Value (Object), encode, object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (for_)
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Processes.Factory.Api
import Processes.Relay.Api (Command (..))
import Shared.Testlib.Spelled (absolutePath)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "the factory's data file" $ do
    it "is read whole" $
        readSetup (bytes file)
            `shouldBe` Just
                Setup
                    { names =
                        Names
                            { agents = Set.fromList ["agent", ".agent-wrapped"]
                            , serve = "serve"
                            , remoteFlag = "--remote"
                            , loop = "agent-loop"
                            , relay = "agent-relay"
                            }
                    , inside = Command {program = absolutePath "/bin/relay", arguments = ["inside"]}
                    , prepare = absolutePath "/bin/prepare"
                    , launcher = Command {program = absolutePath "/bin/rc", arguments = []}
                    , ownFolders = OwnFolders {folder = ".factory", chief = "chief", admin = "admin"}
                    , homeFlags = ["--same"]
                    , tmux =
                        Tmux
                            { program = absolutePath "/bin/tmux"
                            , prefixes = ["chief-"]
                            , except = ["chief-admin"]
                            }
                    , seconds = Times {up = 30, steady = 5, end = 20}
                    }

    it "is refused without any one of its keys" $
        for_ (KeyMap.keys file) $ \key ->
            readSetup (bytes (KeyMap.delete key file)) `shouldSatisfy` isNothing

    it "is refused with a key it does not know" $
        readSetup (bytes (KeyMap.insert "more" (toJSON True) file))
            `shouldSatisfy` isNothing

bytes :: Object -> ByteString
bytes = Lazy.toStrict . encode . Object

file :: Object
file =
    KeyMap.fromList
        [ "names"
            .= object
                [ "agents" .= texts ["agent", ".agent-wrapped"]
                , "serve" .= text "serve"
                , "remoteFlag" .= text "--remote"
                , "loop" .= text "agent-loop"
                , "relay" .= text "agent-relay"
                ]
        , "inside" .= texts ["/bin/relay", "inside"]
        , "prepare" .= text "/bin/prepare"
        , "launcher" .= texts ["/bin/rc"]
        , "ownFolders"
            .= object
                [ "folder" .= text ".factory"
                , "chief" .= text "chief"
                , "admin" .= text "admin"
                ]
        , "homeFlags" .= texts ["--same"]
        , "tmux"
            .= object
                [ "program" .= text "/bin/tmux"
                , "prefixes" .= texts ["chief-"]
                , "except" .= texts ["chief-admin"]
                ]
        , "seconds"
            .= object ["up" .= (30 :: Int), "steady" .= (5 :: Int), "end" .= (20 :: Int)]
        ]
  where
    text = id :: Text -> Text
    texts = id :: [Text] -> [Text]
