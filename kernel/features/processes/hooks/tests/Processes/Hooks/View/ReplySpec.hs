module Processes.Hooks.View.ReplySpec (spec) where

import Data.Aeson (Value (..), eitherDecode, object, (.=))
import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Processes.Hooks.Data.Derived.Call (Earlier (..), Origin (..))
import Processes.Hooks.Data.Derived.Job
import Processes.Hooks.Testlib.Fixtures (claudeOpened, handedBack)
import Processes.Hooks.View.Reply
import Shared.Stored.Id (AgentId (..))
import Shared.Stored.Trigger (StartSource (..))
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "the hooks" $
    describe "the reply" $ do
        it "names the run a hook's text is about, and says nothing for nothing" $
            map
                (aboutRun (runId "0a1b2c3d"))
                ["state: recorded 9 implement.done -> refactor\n", ""]
                `shouldBe` ["run 0a1b2c3d: state: recorded 9 implement.done -> refactor\n", ""]

        it "names a run when one is known, and none before" $
            [ aboutKnown run' "state hook resume: gone\n"
            | run' <- [Just (runId "0a1b2c3d"), Nothing]
            ]
                `shouldBe` ["run 0a1b2c3d: state hook resume: gone\n", "state hook resume: gone\n"]

        it "prints nothing with nothing to say" $
            encodeReply (replyOf (Asks (ResumeRun (claudeOpened Startup))) "")
                `shouldBe` Nothing

        it "tells what a hand-back recorded as context, never rewriting the call" $
            decoded
                (replyOf (Asks handedBack) "state: recorded 9 review.rows -> pick\n")
                `shouldBe` Right
                    ( object
                        [ "decision" .= ("allow" :: Text)
                        , "context" .= ("state: recorded 9 review.rows -> pick\n" :: Text)
                        ]
                    )

        it "never denies: a spawn's error is context" $
            decoded
                ( toldOf
                    (Asks (SpawnRole Nothing Nothing ByAgentCall EarlierAllowed))
                    "state hook spawn: disk full"
                )
                `shouldBe` Right
                    ( object
                        [ "decision" .= ("allow" :: Text)
                        , "context" .= ("state hook spawn: disk full" :: Text)
                        ]
                    )

        it "denies a routed call, with why" $
            decoded (Deny "state next: the run at /a is not this agent's")
                `shouldBe` Right
                    ( object
                        [ "decision" .= ("deny" :: Text)
                        , "reason" .= ("state next: the run at /a is not this agent's" :: Text)
                        ]
                    )

        it
            "gives a spawned agent's and a typed skill's begin context alone, a called skill's beside the call"
            $ map
                (\begin -> decoded (replyOf (Begins begin) "state: begins"))
                [SpawnedLead, TypedSkill EngineerSkill Nothing, CalledSkill EngineerSkill]
                `shouldBe` [ Right (object ["context" .= ("state: begins" :: Text)])
                           , Right (object ["context" .= ("state: begins" :: Text)])
                           , Right
                                (object ["decision" .= ("allow" :: Text), "context" .= ("state: begins" :: Text)])
                           ]

        it "gives sessionStart and afterTool context alone" $
            map
                (\job -> decoded (replyOf job "state: noted"))
                [ Asks (ResumeRun (claudeOpened Startup))
                , Binds (BindSpawned (AgentId "a1") Nothing (Just (AgentRole "researcher")))
                ]
                `shouldBe` replicate 2 (Right (object ["context" .= ("state: noted" :: Text)]))
  where
    decoded reply =
        maybe (Left "nothing printed") eitherDecode (encodeReply reply) ::
            Either String Value
