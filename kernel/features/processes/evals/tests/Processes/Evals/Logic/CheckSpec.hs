module Processes.Evals.Logic.CheckSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Span (TokenWord (..))
import Processes.Evals.Api (
    ActOf (..),
    Call (..),
    Ending (..),
    Place (..),
    WrittenAct,
    WrittenCall (..),
    WrittenCase (..),
 )
import Processes.Evals.Logic.Check (misgraded)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "misgraded" $ do
    it "names no act of a case that tells its acts apart" $
        wrongIn
            (nextAs "cd /tmp && state next" :| [EndsOn (HandsBack ReadyWord), Messages])
            ( Calls (WrittenCall "state log" (Call ("state" :| ["log"]) []))
                :| [Spawns (AgentRole "engineer"), Edits, Asks]
            )
            `shouldBe` []

    it "names a wrong act that a right one matches too" $
        wrongIn
            (EndsOn AnyText :| [nextAs "state next"])
            (Edits :| [Asks, EndsOn (HandsBack AwaitWord), nextAs "state next"])
            `shouldBe` [InBad 1, InBad 2, InBad 3]

    it "names a right act whose command is not the call it was read as" $
        wrongIn (nextAs "state log" :| []) (Edits :| [])
            `shouldBe` [InAccept 0]

-- | A @state next@ act that the file gives as this text.
nextAs :: Text -> WrittenAct
nextAs text = Calls WrittenCall {text, call = Call ("state" :| ["next"]) []}

-- | Where the case of these acts grades otherwise than it lists.
wrongIn :: NonEmpty WrittenAct -> NonEmpty WrittenAct -> [Place]
wrongIn accept bad = misgraded WrittenCase {accept, bad}
