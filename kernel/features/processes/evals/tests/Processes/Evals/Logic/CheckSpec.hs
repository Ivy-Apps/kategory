module Processes.Evals.Logic.CheckSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Engine.Graph.Flow (AgentRole (..))
import Engine.Run.Stored.Span (TokenWord (..))
import Processes.Evals.Api (
    Act (..),
    Call (..),
    Ending (..),
    Place (..),
    WrittenAct (..),
    WrittenCase (..),
 )
import Processes.Evals.Logic.Check (misgraded)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "misgraded" $ do
    it "names no act of a case that tells its acts apart" $
        wrongIn
            ( (stateNext, "cd /tmp && state next")
                :| [(EndsOn (HandsBack ReadyWord), "READY"), (Messages, "")]
            )
            ( (Calls (Call ("state" :| ["log"]) []), "state log")
                :| [(Spawns (AgentRole "engineer"), "engineer"), (Edits, ""), (Asks, "")]
            )
            `shouldBe` []

    it "names a wrong act that a right one matches too" $
        wrongIn
            ((EndsOn AnyText, "") :| [(stateNext, "state next")])
            ( (Edits, "")
                :| [(Asks, ""), (EndsOn (HandsBack AwaitWord), "AWAIT"), (stateNext, "state next")]
            )
            `shouldBe` [InBad 1, InBad 2, InBad 3]

    it "names a right act whose command is not the call it was read as" $
        wrongIn ((stateNext, "state log") :| []) ((Edits, "") :| [])
            `shouldBe` [InAccept 0]

stateNext :: Act
stateNext = Calls (Call ("state" :| ["next"]) [])

-- | Where the case of these acts, each with its text, grades otherwise than it lists.
wrongIn :: NonEmpty (Act, Text) -> NonEmpty (Act, Text) -> [Place]
wrongIn accept bad =
    misgraded WrittenCase {accept = written <$> accept, bad = written <$> bad}
  where
    written (act, text) = WrittenAct {act, text}
