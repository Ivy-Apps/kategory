module Processes.Relay.View.MessagesSpec (spec) where

import Processes.Relay.Data.Derived.Answer
import Processes.Relay.Logic.Inside (Doubt (..))
import Processes.Relay.View.Messages (doubtText)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "why the relay cannot tell where it is" $ do
    it "is what an odd answer looked like" $
        doubtText (NoClearAnswer (report (Odd odd')))
            `shouldBe` "unclear answer method=pane.get code=invalid_request kind=error size=104 reason=other_id"

    it "is why no answer came, with the same keys" $
        doubtText (NoClearAnswer (report (Silent TimedOut)))
            `shouldBe` "unclear answer method=pane.get code=none kind=none size=0 reason=timed_out"

    it "is the error's code" $
        doubtText (RefusedWith OtherCode) `shouldBe` "refused code=other"
  where
    report cause = Report {method = "pane.get", cause}
    odd' =
        Oddity
            { size = 104
            , kind = ErrorOnly
            , code = Just InvalidRequest
            , reason = OtherId
            }
