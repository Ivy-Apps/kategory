module Processes.Chief.View.ChiefStartSpec (spec) where

import Data.Aeson (Value (Null), object, (.=))
import Data.Either (isLeft)
import Data.Maybe (fromJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Facts.Roadmap.Testlib.Fixtures (itemId)
import Processes.Chief.Data.Stored.Event (ItemKey (..))
import Processes.Chief.Logic.ChiefStart (
    Building (..),
    Case (..),
    Starting (..),
    revivePrompt,
 )
import Processes.Chief.View.ChiefStart
import Processes.Handover.Api (parseTitle)
import Shared.Stored.FlowName (LedFlow (Engineer))
import Shared.Stored.Id (Digest (..), RunId, SessionId (..))
import Shared.Stored.StepArtifact (Branch (..), Repo (..), parseNonBlank)
import Shared.Testlib.Spelled (absolutePath, runId)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Processes.Chief.View.ChiefStart" $ do
    describe "startingJson" $ do
        let contract tmuxGone kind =
                object
                    [ "session" .= ("3f2a1b4c-0000-4000-8000-000000000000" :: Text)
                    , "title" .= ("fix it" :: Text)
                    , "worktree" .= ("/work/.claude/worktrees/chief-fix-a" :: Text)
                    , "prompt" .= ("/engineer resume 0a1b2c3d" :: Text)
                    , "dead" .= ["s7" :: Text]
                    , "tmux_gone" .= (tmuxGone :: [Text])
                    , "item" .= ("ab00000000000000" :: Text)
                    , "case" .= object kind
                    ]
        it "writes a launch with every key of the launcher's contract" $
            startingJson (starting (Launch (Repo "acme" "widget") (Branch "fix/a") Nothing))
                `shouldBe` contract
                    []
                    [ "kind" .= ("launch" :: Text)
                    , "repo" .= ("acme/widget" :: Text)
                    , "branch" .= ("fix/a" :: Text)
                    , "roadmap" .= Null
                    ]

        it "names the roadmap item a launch builds, and its bases" $
            startingJson
                ( starting
                    ( Launch
                        (Repo "acme" "widget")
                        (Branch "fix/a")
                        (Just (Building (itemId "upper") (Set.fromList [itemId "other", itemId "lower"])))
                    )
                )
                `shouldBe` contract
                    []
                    [ "kind" .= ("launch" :: Text)
                    , "repo" .= ("acme/widget" :: Text)
                    , "branch" .= ("fix/a" :: Text)
                    , "roadmap"
                        .= object
                            [ "item" .= ("upper" :: Text)
                            , "bases" .= ["lower" :: Text, "other"]
                            ]
                    ]

        it "names a revive's run and the successors that never took it over" $
            startingJson (starting (TakesOver run [fromJust (parseNonBlank "relay-2")]))
                `shouldBe` contract
                    ["relay-2"]
                    ["kind" .= ("revive" :: Text), "run" .= ("0a1b2c3d" :: Text)]

    describe "parsePullRequest" $ do
        it "reads no PR where GitHub nulls it or its repository" $
            map
                (parsePullRequest . (\shown -> object ["data" .= object ["repository" .= shown]]))
                [Null, object ["pullRequest" .= Null]]
                `shouldBe` replicate 2 (Right Nothing)

        it "refuses a reply of another shape" $
            parsePullRequest (object []) `shouldSatisfy` isLeft

run :: RunId
run = runId "0a1b2c3d"

starting :: Case -> Starting
starting kind =
    Starting
        { session = SessionId "3f2a1b4c-0000-4000-8000-000000000000"
        , title = fromJust (parseTitle "fix it")
        , worktree = absolutePath "/work/.claude/worktrees/chief-fix-a"
        , prompt = revivePrompt Engineer run
        , dead = [SessionId "s7"]
        , item = Just (ItemKey (Digest "ab00000000000000"))
        , kind
        }
