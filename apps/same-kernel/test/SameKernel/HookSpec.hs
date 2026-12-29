module SameKernel.HookSpec (spec) where

import Data.Aeson (
    Object,
    Result (..),
    Value (..),
    decodeStrict,
    fromJSON,
    object,
    (.=),
 )
import Data.Aeson.KeyMap qualified as KeyMap
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import SameKernel.Command (Command (..))
import SameKernel.Hook (Place (..), hooks)
import SameKernel.Moment (RunId (..), SessionId (..))
import Test.Hspec (Spec, describe, it, sequential, shouldBe)

spec :: Spec
-- Sequential: the examples share the lazy list below. On GHC 9.10.3 threads that
-- force one `encode` at the same time can block for good, when that is what
-- forces the `formatTime` in its value. A value forced before is safe. A program
-- that shows it: https://github.com/Ivy-Apps/kategory/issues/373
spec = sequential . describe "the hooks of a moment" $ do
    it "tell each event where and in which session it happened" $
        [KeyMap.lookup key event | (_, event) <- told, key <- ["session", "cwd"]]
            `shouldBe` foldMap (const [Just "s1", Just "/repo"]) told

    it "hand back what the worker said, in its role" $
        (KeyMap.lookup "input" =<< lookup "hook-handback" told, agent "hook-handback")
            `shouldBe` ( Just (object ["message" .= ("READY x" :: Text)])
                       , Just (object ["id" .= ("a1" :: Text), "role" .= ("fixer" :: Text)])
                       )

    it "speak for the lead when no worker does" $
        agent "hook-spawn" `shouldBe` Just Null

    it "call the hook they are named after" $
        fmap (.argv) (lookup "hook-stop-error" made)
            `shouldBe` Just ("state-hook" :| ["stop"])

    it "time a request by the case's clock" $
        [ KeyMap.lookup "time" request
        | Just event <- [lookup "hook-stop" told]
        , Just (Success requests) <- [fromJSON <$> KeyMap.lookup "requests" event]
        , request <- requests :: [Object]
        ]
            `shouldBe` [Just "2026-01-02T00:00:03.000Z"]
  where
    agent name = KeyMap.lookup "agent" =<< lookup name told
    made = hooks place (RunId "r1") "fixer" "READY x"
    place =
        Place
            { session = SessionId "s1"
            , worktree = "/repo"
            , clock = UTCTime (fromGregorian 2026 1 2) 3
            }

    told :: [(Text, Object)]
    told =
        [ (name, event)
        | (name, command) <- made
        , Just event <- [decodeStrict command.stdin]
        ]
