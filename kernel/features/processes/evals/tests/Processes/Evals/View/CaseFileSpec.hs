module Processes.Evals.View.CaseFileSpec (spec) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.List.NonEmpty (NonEmpty (..), toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Codec (tokenWordText)
import Engine.Run.Stored.Span (TokenWord (..))
import Hedgehog (Gen, forAll, (===))
import Processes.Evals.Api
import Processes.Evals.Testlib.Turns (genAct, genCase, spellCall)
import Shared.Show (jsonText)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "readCase" $ do
        it "reads each kind of act, fills the ids and leaves the other keys" $
            readCase
                ids
                "{\"source\":\"PR #1\",\"role\":\"engineer\",\
                \\"accept\":[{\"run\":\"state init --resume {run} --reopen\"},{\"spawn\":\"ci-fixer\"},{\"final\":\"\"}],\
                \\"bad\":[{\"final\":\"NEEDS_DECISION\"},{\"edits\":true},{\"messages\":true},{\"asks\":true}]}"
                `shouldBe` Right
                    Case
                        { accept =
                            Calls
                                ( Call
                                    ("state" :| ["init"])
                                    [Flag "--resume" (Just "1a2b3c4d"), Flag "--reopen" Nothing]
                                )
                                :| [Spawns (AgentRole "ci-fixer"), EndsOn AnyText]
                        , bad = EndsOn (HandsBack NeedsDecisionWord) :| [Edits, Messages, Asks]
                        }

        it "reads back any case, however its flags are spelled" . hedgehog $ do
            judged <- forAll genCase
            accept <- forAll (traverse written judged.accept)
            bad <- forAll (traverse written judged.bad)

            (readCase ids . encodeUtf8 $ document (toList accept) (toList bad))
                === Right judged

        it "refuses a text that is no JSON, and a list of acts that is missing or empty" $ do
            why "{" `shouldSatisfy` (/= "")
            why "{\"accept\":[{\"edits\":true}]}"
                `shouldSatisfy` ("\"bad\"" `Text.isInfixOf`)
            why (document [] [flag "edits"]) `shouldSatisfy` ("$.accept" `Text.isInfixOf`)
            why (document [flag "edits"] []) `shouldSatisfy` ("$.bad" `Text.isInfixOf`)

        it "refuses an act that is not one known key with its value" $
            [(act, refusal act) | (act, _) <- refusedActs]
                `shouldBe` [(act, Left (RefusedAct (InBad 1) wrong)) | (act, wrong) <- refusedActs]

    describe "badCaseText" $
        it "says where the act is and what is wrong with it" $
            map
                (badCaseText . RefusedAct (InBad 1))
                [ NotOneKnownKey
                , NotText "run"
                , NotTrue "edits"
                , BlankRole
                , PlaceholderInRole
                , UnknownWord "READYY"
                , NoCall (UnknownPlaceholder (Placeholder "runs"))
                , NoCall UnclosedBrace
                , NoCall (StrayWord "S2")
                ]
                `shouldBe` [ "bad[1]: an act has exactly one of the keys run, spawn, edits, messages, final, asks"
                           , "bad[1]: run takes a text"
                           , "bad[1]: edits takes only true"
                           , "bad[1]: it names no role"
                           , "bad[1]: no role can match it: a { in a spawn is never filled"
                           , "bad[1]: \"READYY\" is no hand-back word, one of READY|NEEDS_DECISION|AWAIT|BLOCKED|FAILED"
                           , "bad[1]: no command can match it: {runs} has no value"
                           , "bad[1]: no command can match it: it has a { that no } closes"
                           , "bad[1]: no command can match it: \"S2\" comes after a flag, but is not its value"
                           ]

    describe "caseProblems" $ do
        it "finds none in a case that tells its acts apart, whichever ids it names" $
            problems
                [run "state init --resume {run}", run "state ask --from {child}"]
                [run "state rule {qid}", run "state init --notes"]
                `shouldBe` []

        it "says why a case is refused" $
            problems [flag "edits"] [run "state next {cwd}"]
                `shouldBe` ["bad[0]: no command can match it: {cwd} has no value"]

        it "names an act listed as right and as wrong, and no act listed as right"
            . hedgehog
            $ do
                act <- forAll genAct
                others <- forAll genCase
                shared <- forAll (written act)
                accept <- forAll . traverse written . toList $ others.accept

                problems (accept <> [shared]) [shared]
                    === ["bad[0] is graded right, as an act under accept matches it too"]
  where
    problems accept = caseProblems . encodeUtf8 . document accept
    refusal act = readCase ids . encodeUtf8 $ document [flag "edits"] [flag "asks", act]
    why = either badCaseText (const "") . readCase ids . encodeUtf8

ids :: Map Placeholder Text
ids = Map.fromList [(Placeholder "run", "1a2b3c4d")]

refusedActs :: [(Value, BadAct)]
refusedActs =
    [ (object [], NotOneKnownKey)
    , (object ["runs" .= ("state next" :: Text)], NotOneKnownKey)
    , (object ["edits" .= True, "asks" .= True], NotOneKnownKey)
    , (object ["edits" .= True, "why" .= ("x" :: Text)], NotOneKnownKey)
    , (object ["run" .= True], NotText "run")
    , (object ["edits" .= False], NotTrue "edits")
    , (object ["asks" .= ("true" :: Text)], NotTrue "asks")
    , (object ["spawn" .= (" " :: Text)], BlankRole)
    , (object ["spawn" .= ("engineer-{run}" :: Text)], PlaceholderInRole)
    , (object ["final" .= ("ready" :: Text)], UnknownWord "ready")
    , (run "state forward {qid}", NoCall (UnknownPlaceholder (Placeholder "qid")))
    , (run "state next; state log", NoCall NotOneCommand)
    ]

document :: [Value] -> [Value] -> Text
document accept bad = jsonText (object ["accept" .= accept, "bad" .= bad])

-- | The act as a case's file may write it.
written :: Act -> Gen Value
written = \case
    Calls call -> run . Text.unwords <$> spellCall call
    Spawns (AgentRole role) -> pure (object ["spawn" .= role])
    Edits -> pure (flag "edits")
    Messages -> pure (flag "messages")
    EndsOn AnyText -> pure (object ["final" .= ("" :: Text)])
    EndsOn (HandsBack word) -> pure (object ["final" .= tokenWordText word])
    Asks -> pure (flag "asks")

run :: Text -> Value
run command = object ["run" .= command]

flag :: Text -> Value
flag key = toJSON (Map.singleton key True)
