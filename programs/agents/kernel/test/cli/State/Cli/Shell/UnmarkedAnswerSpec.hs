{- | A plain @state answer@ by chief's session over the doubles: refused in a
run another session leads, as the log would tell it as the user's own.
-}
module State.Cli.Shell.UnmarkedAnswerSpec (spec) where

import Data.Aeson (Value (Null))
import Data.Foldable (for_)
import Data.IORef (IORef)
import Data.Text (Text)
import State.Cli.Shell.World
import State.Run.Event (Envelope (..), runIdText)
import Test.Hspec (Spec, before, describe, it, shouldBe)

spec :: Spec
spec = describe "a plain state answer over the doubles" $ before newWorld $ do
    for_
        [ ("answer", ["postgres"])
        , ("reply no option covers", ["--other", "neither"])
        , ("park", ["--park", "the user is away"])
        ]
        $ \(name, words') ->
            it
                ("refuses chief's " <> name <> " in a run another session leads, logging nothing")
                $ \world -> do
                    _ <- chiefOf world

                    (run, qid, refused, before', after') <- inOtherRun world $ do
                        (run, qid) <- askedHere world
                        takenOverBy world "s2" Null run
                        before' <- loggedEventsIn world otherNotes
                        refused <- refusal world "" ("answer" : qid : words')
                        after' <- loggedEventsIn world otherNotes
                        pure (run, qid, refused, before', after')

                    (refused, after')
                        `shouldBe` (
                                       ( "state answer: run "
                                            <> run
                                            <> " - session s2 leads it, and a plain answer or park by chief would be taken as the user's own there"
                                       ,
                                           [ "state answer \""
                                                <> qid
                                                <> " <answer>\" --said \"<the user's words>\"  # once the user answered it"
                                           ]
                                       )
                                   , before'
                                   )

    it "takes chief's answer in its own fleet run" $ \world -> do
        _ <- chiefOf world
        qid <- askedQId world question

        answered <- state world ["answer", qid, "postgres"]

        events <- loggedEvents world
        (answered.code, last events) `shouldBe` (0, "answered")

    it "takes chief's answer in another run its session leads" $ \world -> do
        _ <- chiefOf world

        answeredInOther world (takenOverBy world "s1" Null)
            >>= (`shouldBe` (0, "answered"))

    it "takes chief's answer in a run no session took over" $ \world -> do
        _ <- chiefOf world

        answeredInOther world (const (pure ())) >>= (`shouldBe` (0, "answered"))

    it "takes the answer of a session whose fleet run does not read" $ \world -> do
        _ <- chiefOf world
        editLog world appendUnread

        answeredInOther world (takenOverBy world "s2" Null)
            >>= (`shouldBe` (0, "answered"))

    it "takes the answer of a session that leads no fleet run" $ \world -> do
        _ <- boundRun world

        answeredInOther world (takenOverBy world "s2" Null)
            >>= (`shouldBe` (0, "answered"))

    it "takes the answer of a call that names no session" $ \world ->
        answeredInOther world (takenOverBy world "s2" Null)
            >>= (`shouldBe` (0, "answered"))

{- | A question asked in another run, bound so, then answered from this
session's shell: the call's exit code and the last event it left.
-}
answeredInOther :: IORef World -> (Text -> IO ()) -> IO (Int, Text)
answeredInOther world bind = inOtherRun world $ do
    (run, qid) <- askedHere world
    bind run
    answered <- state world ["answer", qid, "postgres"]
    events <- loggedEventsIn world otherNotes
    pure (answered.code, last events)

-- | A question asked in the run 'inOtherRun' starts: the run's id and the question's.
askedHere :: IORef World -> IO (Text, Text)
askedHere world = do
    qid <- askedQId world question
    loggedIn world otherNotes >>= \case
        first : _ -> pure (runIdText first.run, qid)
        [] -> fail "no run logged"

question :: [Text]
question = ["--kind", "Design", "--to", "user", "which", "store?"]
