{- | @v_decisions@ on a real store: what agents decided without the user. Each
event is spelled as its stored payload, which is what the view reads.
-}
module App.Views.DecisionsSpec (spec) where

import App.Store.Log qualified as Log
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Store.EventRow qualified as Row
import Engine.Store.Upcast (shipped)
import Run.Codec (Decoded (..), decodeRow, eventRow)
import Run.Event (Envelope (event), Event)
import Run.Testlib.LogLines (line, start, started)
import Run.Testlib.Store.Fixtures (atStore, balancedRun, cellsOf, writeLogs)
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled (runId)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotSatisfy, shouldReturn)

spec :: Spec
spec = describe "v_decisions" $ do
    describe "holds" $ do
        it "a lead's and a worker's logged decision, with no question" $
            viewed
                "run_id, seq, who, important, withheld, question, words"
                [ logOf
                    "r1"
                    [ ("decision", "{'by':{'kind':'lead'},'important':true,'words':'Kept SQLite'}")
                    ,
                        ( "decision"
                        , "{'by':{'kind':'worker','role':'implementer'},'words':'One table'}"
                        )
                    ]
                ]
                `shouldReturn` [ ["r1", "4", "lead", "1", "0", "\\N", "Kept SQLite"]
                               , ["r1", "5", "implementer", "0", "0", "\\N", "One table"]
                               ]

        it "a lead's ruling, with its question, reason and cost" $
            viewed
                "seq, who, important, withheld, question, words"
                [logOf "r1" [asked "pick" "r1:4", ruled "r1:4"]]
                `shouldReturn` [["5", "lead", "1", "0", "Which?", "v2 - the docs say so. Cost: an hour"]]

        it "an answer chief gave on its own" $
            viewed
                "seq, who, important, withheld, question, words"
                [logOf "r1" (provenOn "design")]
                `shouldReturn` [["6", "chief", "0", "0", "Which?", "v1"]]

        it "the run a settled question's id names, no run for a logged decision" $
            viewed
                "run_id, seq, source_run_ids"
                [ logOf "c1" [asked "pick" "c1:4"]
                , logOf "r1" [asked "pick" "c1:4", ruled "c1:4", decision]
                ]
                `shouldReturn` [["r1", "5", "[\"c1\"]"], ["r1", "6", "\\N"]]

        it
            "each child any run's log names as the asker of the question, once, voided lines too"
            $ viewed
                "run_id, seq, source_run_ids"
                [ logOf "c2" []
                , logOf "c3" []
                , logOf "c1" [askedFrom "c2" "pick" "c1:4", voided 4]
                , logOf "r1" [askedFrom "c1" "pick" "c1:4", ruled "c1:4"]
                , logOf "r2" [askedFrom "c3" "pick" "r2:4", ruled "r2:4"]
                ]
                `shouldReturn` [ ["r1", "5", "[\"c1\",\"c2\"]"]
                               , ["r2", "5", "[\"c3\",\"r2\"]"]
                               ]

        it "the child whose hand-back asked the question up" $
            viewed
                "run_id, seq, source_run_ids"
                [ logOf "r1" [asked "pick" "r1:4", ruled "r1:4"]
                , logOf
                    "r2"
                    [
                        ( "handed_back"
                        , "{'child':'c1','task':'t1','breakdown':9,'kind':'asks_up','qid':'r1:4'}"
                        )
                    ]
                ]
                `shouldReturn` [["r1", "5", "[\"c1\",\"r1\"]"]]

        it "a run the log does not name, for a decision by a role that may lead one" $
            viewed
                "who, source_run_ids"
                [logOf "r1" (map decisionBy tellers)]
                `shouldReturn` [ ["implementer", "\\N"]
                               , ["review-lead", "[null]"]
                               , ["engineer", "[null]"]
                               , ["general-purpose", "[null]"]
                               ]

        it "a run the log does not name, for a question from a role that may lead one" $
            viewed
                "seq, source_run_ids"
                [ logOf
                    "r1"
                    ( concat
                        [ [askedByRole role "pick" qid, ruled qid]
                        | (n, role) <- zip [4 :: Int, 6 ..] tellers
                        , let qid = "r1:" <> tshow n
                        ]
                    )
                ]
                `shouldReturn` [ ["5", "[\"r1\"]"]
                               , ["7", "[null,\"r1\"]"]
                               , ["9", "[null,\"r1\"]"]
                               , ["11", "[null,\"r1\"]"]
                               ]

        it "each line's time and its own run's step then, for two runs at one time" $
            viewed
                "run_id, time, step"
                [ logAt "plan" "r1" [decision]
                , logAt "confirm" "r2" [decision]
                ]
                `shouldReturn` [ ["r1", "2025-11-21T00:00:04.000Z", "plan"]
                               , ["r2", "2025-11-21T00:00:04.000Z", "confirm"]
                               ]

    describe "leaves out" $ do
        it "a voided decision, ruling and answer" $
            viewed
                "run_id, seq"
                [ logOf "r1" [decision, voided 4, decision]
                , logOf "r2" [asked "pick" "r2:4", ruled "r2:4", voided 5]
                , logOf "r3" (provenOn' "r3:4" "design" <> [voided 6])
                ]
                `shouldReturn` [["r1", "6"]]

        it "an answer the user gave" $
            viewed
                "run_id, seq"
                [ logOf "r1" (forwarded "r1:4" "design" <> [answered "r1:4" user ""])
                , logOf "r2" (forwarded "r2:4" "design" <> [answered "r2:4" user userSaid])
                ]
                `shouldReturn` []

        it "chief's answer relayed down to a child run" $
            viewed
                "run_id, seq"
                [ logOf "r1" (provenOn "design")
                , logOf
                    "r2"
                    ( forwarded "r2:4" "design"
                        <> [answered "r2:4" "{'kind':'parent_run','run':'r1'}" proven]
                    )
                ]
                `shouldReturn` [["r1", "6"]]

        it "chief's answer the user overruled, unless that instruction is voided" $
            viewed
                "run_id, seq"
                [ logOf "r1" (provenOn "design" <> [overruled "r1:4"])
                , logOf "r2" (provenOn' "r2:4" "design" <> [overruled "r2:4", voided 7])
                , logOf "r3" (provenOn' "r3:4" "design" <> [overruled "r1:4"])
                ]
                `shouldReturn` [["r2", "6"], ["r3", "6"]]

        it "a ruling the user overruled, unless that instruction is voided" $
            viewed
                "run_id, seq"
                [ logOf "r1" [asked "pick" "r1:4", ruled "r1:4", overruled "r1:4"]
                , logOf "r2" [asked "pick" "r2:4", ruled "r2:4", overruled "r2:4", voided 6]
                , logOf "r3" [asked "pick" "r3:4", ruled "r3:4", overruled "r1:4"]
                ]
                `shouldReturn` [["r2", "5"], ["r3", "5"]]

    describe "withholds" $ do
        it "an answer to a question of security" $
            viewed "question, withheld" [logOf "r1" (provenOn "security")]
                `shouldReturn` [["Which?", "1"]]

        it "an answer to a question retagged to security" $
            viewed
                "question, withheld"
                [ logOf
                    "r1"
                    [ asked "design" "r1:4"
                    , ("retagged", "{'qid':'r1:4','question_kind':'security'}")
                    , ("forwarded", "{'qid':'r1:4','to':{'kind':'user'}}")
                    , answered "r1:4" user proven
                    ]
                ]
                `shouldReturn` [["Which?", "1"]]

        it "an answer to a question whose tag of security is voided" $
            viewed
                "question, withheld"
                [ logOf
                    "r1"
                    [ asked "design" "r1:4"
                    , ("retagged", "{'qid':'r1:4','question_kind':'security'}")
                    , voided 5
                    , ("forwarded", "{'qid':'r1:4','to':{'kind':'user'}}")
                    , answered "r1:4" user proven
                    ]
                ]
                `shouldReturn` [["Which?", "1"]]

        it "a ruling on a question that is of security in another run only" $
            viewed
                "run_id, question, withheld"
                [ logOf "c1" [asked "security" "c1:4"]
                , logOf "r1" [asked "pick" "c1:4", ruled "c1:4"]
                ]
                `shouldReturn` [["r1", "Which?", "1"]]

        it "a ruling whose question the run does not hold" $
            viewed
                "question, withheld"
                [logOf "r1" [ruled "r1:4"], logOf "r2" [asked "pick" "r1:4"]]
                `shouldReturn` [["\\N", "1"]]

    it "shows a proof's quote in no column" $ do
        cells <- viewed "*" [logOf "r1" (provenOn "design")]
        cells `shouldNotSatisfy` any (any ("small plans" `Text.isInfixOf`))
        map (take 2) cells `shouldBe` [["r1", "6"]]

-- | One worker, two roles that lead runs, and one the kernel does not name.
tellers :: [Text]
tellers = ["implementer", "review-lead", "engineer", "general-purpose"]

-- | These columns of the view over these logs, one list of cells a row, by run and seq.
viewed :: Text -> [NonEmpty Envelope] -> IO [[Text]]
viewed columns logs = withSystemTempDirectory "state-decisions" $ \dir -> do
    atStore dir (writeLogs logs)
    either (error . show) (drop 1 . cellsOf)
        <$> atStore
            dir
            (Log.sql ("SELECT " <> columns <> " FROM v_decisions ORDER BY run_id, seq"))

-- | A run at the plan step from seq 3, then these events from seq 4 on.
logOf :: Text -> [(Text, Text)] -> NonEmpty Envelope
logOf = logAt "plan"

-- | A run moved to this step at seq 3, then these events from seq 4 on.
logAt :: Text -> Text -> [(Text, Text)] -> NonEmpty Envelope
logAt step ofRun events =
    balancedRun (runId ofRun) start (map stored (moved : events))
  where
    moved = ("overridden", "{'to':'" <> step <> "','reason':'a test'}")

-- | The event of this type and payload, its quotes spelled @'@, read as the store reads it.
stored :: (Text, Text) -> Event
stored (kind, payload) =
    case decodeRow
        shipped
        (eventRow (line 1 started)) {Row.eventType = kind, Row.payload = json} of
        Known envelope -> envelope.event
        other -> error (show other)
  where
    json = Text.replace "'" "\"" payload

decision :: (Text, Text)
decision = ("decision", "{'by':{'kind':'lead'},'words':'Kept SQLite'}")

-- | A decision a subagent of this role told in its hand-back.
decisionBy :: Text -> (Text, Text)
decisionBy role =
    ( "decision"
    , "{'by':{'kind':'worker','role':'" <> role <> "'},'words':'One table'}"
    )

voided :: Int -> (Text, Text)
voided line' = ("voided", "{'seq':" <> tshow line' <> ",'reason':'an error'}")

-- | A question the run asked itself.
asked :: Text -> Text -> (Text, Text)
asked = askedBy "{'kind':'self'}"

-- | A question this child run put to the run.
askedFrom :: Text -> Text -> Text -> (Text, Text)
askedFrom child = askedBy ("{'kind':'child_run','run':'" <> child <> "'}")

-- | A question a subagent of this role put to the run.
askedByRole :: Text -> Text -> Text -> (Text, Text)
askedByRole role = askedBy ("{'kind':'subagent','role':'" <> role <> "'}")

askedBy :: Text -> Text -> Text -> (Text, Text)
askedBy from kind qid =
    ( "asked"
    , "{'qid':'"
        <> qid
        <> "','question_kind':'"
        <> kind
        <> "','question':'Which?','step':'plan','from':"
        <> from
        <> "}"
    )

ruled :: Text -> (Text, Text)
ruled qid =
    ( "ruled"
    , "{'qid':'"
        <> qid
        <> "','answer':'v2','reason':'the docs say so','cost':'an hour','basis':{'kind':'none'},'important':true}"
    )

-- | Run r1's question of this kind, first in its log, answered by chief on its own.
provenOn :: Text -> [(Text, Text)]
provenOn = provenOn' "r1:4"

-- | This question of this kind, answered by chief on its own.
provenOn' :: Text -> Text -> [(Text, Text)]
provenOn' qid kind = forwarded qid kind <> [answered qid user proven]

-- | This question of this kind, put to the user.
forwarded :: Text -> Text -> [(Text, Text)]
forwarded qid kind =
    [asked kind qid, ("forwarded", "{'qid':'" <> qid <> "','to':{'kind':'user'}}")]

-- | An answer to this question, by this giver, with who decided it.
answered :: Text -> Text -> Text -> (Text, Text)
answered qid by decidedBy =
    ( "answered"
    , "{'qid':'"
        <> qid
        <> "','reply':'chose','answer':'v1','by':"
        <> by
        <> decidedBy
        <> "}"
    )

user :: Text
user = "{'kind':'user'}"

proven :: Text
proven =
    ",'decided_by':{'kind':'proven','run':'f1','source':{'kind':'instructed','seq':3},'quote':'small plans'}"

userSaid :: Text
userSaid = ",'decided_by':{'kind':'user_said','words':'v1 it is'}"

-- | The user's own words on this question, after chief's answer.
overruled :: Text -> (Text, Text)
overruled qid =
    ( "instructed"
    , "{'instruction_kind':'rule','text':'v2','about':{'qid':'"
        <> qid
        <> "','reply':'chose','answer':'v2'}}"
    )
