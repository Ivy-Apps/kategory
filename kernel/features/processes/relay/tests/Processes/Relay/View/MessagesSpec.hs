module Processes.Relay.View.MessagesSpec (spec) where

import Data.Foldable (for_)
import Data.Text qualified as Text
import Processes.Relay.Data.Derived.Answer
import Processes.Relay.Logic.Inside (Doubt (..))
import Processes.Relay.View.Messages (doubtText)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "why the relay cannot tell where it is" $ do
    it "is what an odd answer looked like" $
        for_ oddities $ \(oddity, code, kind, reason) ->
            doubtText (NoClearAnswer (report (Odd 104 oddity)))
                `shouldBe` Text.unwords
                    [ "unclear answer method=pane.get"
                    , "code=" <> code
                    , "kind=" <> kind
                    , "size=104"
                    , "reason=" <> reason
                    ]

    it "is why no answer came, with the same keys" $
        doubtText (NoClearAnswer (report (Silent TimedOut)))
            `shouldBe` "unclear answer method=pane.get code=none kind=none size=0 reason=timed_out"

    it "is the error's code" $
        doubtText (RefusedWith OtherCode) `shouldBe` "refused code=other"
  where
    report cause = Report {method = "pane.get", cause}
    oddities =
        [ (NotJson, "none", "not_json", "wrong_shape")
        , (NotAnObject, "none", "not_an_object", "wrong_shape")
        , (NoResultNoError, "none", "no_result_no_error", "wrong_shape")
        ,
            ( ResultAndError (Just PaneNotFound)
            , "pane_not_found"
            , "result_and_error"
            , "wrong_shape"
            )
        , (ResultWithOtherId, "none", "result", "other_id")
        , (UnreadableResult, "none", "result", "unreadable_result")
        , (ErrorWithOtherId (Just InvalidRequest), "invalid_request", "error", "other_id")
        , (ErrorWithoutCode, "none", "error", "unreadable_error")
        ]
