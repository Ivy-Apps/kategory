-- | When chief's log already holds a deed, through "Processes.Chief.Logic.Acts".
module Processes.Chief.Logic.ActsSpec (spec) where

import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Facts.Questions.Api (QuestionEvent (Answered, Forwarded))
import Facts.Questions.Data.Stored.Asking (Asker (ChildRun))
import Facts.Questions.Data.Stored.Decider (Decider (..), ProofSource (..))
import Facts.Questions.Data.Stored.Question (Above (TheUser), Kind (Pick))
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Chief.Data.Stored.Event hiding (Answered)
import Processes.Chief.Logic.Acts
import Processes.Chief.Logic.Inbox (
    Item (LostLead),
    MayRevive (NoRevive),
    keyOf,
    openAt,
 )
import Processes.Chief.Testlib.InboxGen (r1)
import Processes.Chief.Testlib.LineageGen (engineer, rootOf)
import Run.Event (
    Envelope (..),
    Event (Chief, OfQuestion),
    Source (Cli, Hook),
 )
import Run.Event qualified as Event (SessionId (..))
import Run.Testlib.ChiefGen (genDeed)
import Run.Testlib.EventGen (actOn, asksWhich, provenBy)
import Run.Testlib.LogLines (lineOf)
import Shared.Stored.Artifact (sha256Of)
import Shared.Stored.Id (Digest (..), EventRef (..))
import Shared.Stored.PlanFile (PlanFile (..))
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply (Chose))
import Shared.Testlib.Spelled (absolutePath, oneLine, runId, verbatim)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Chief.Logic.Acts" $ do
    describe "isRepeat" $ do
        it
            "logs a deed run twice while it settles as one line, but an issue closed as two"
            . hedgehog
            $ do
                (deed, items) <- forAll genDeed
                wait <- forAll genWait
                let logged = [did 0 deed items]
                    settling = case settles (Did deed items) of
                        ForGood -> True
                        HidesFor hides -> wait < hides
                        ClaimsFor holds -> wait < holds
                    closes = case deed of IssueClosed _ -> True; _ -> False
                cover 20 "repeat" (settling && not closes)
                cover 5 "issue closed" closes
                isRepeat (after wait) logged deed items === (settling && not closes)

        it "is no repeat of an unlogged deed" . hedgehog $ do
            (deed, items) <- forAll genDeed
            isRepeat (after 0) [] deed items === False

        it "needs each of its items among the logged ones" $
            [ isRepeat (after 1) [did 0 told [one, two]] told items
            | items <- [[], [one], [two, one], [one, three]]
            ]
                `shouldBe` [True, True, True, False]

        it
            "is one message at a new address, and another with other words or to another run"
            $ map
                (\deed -> isRepeat (after 1) [did 0 told [one]] deed [one])
                [ tellTo "z9" "uds:/s3" "go on"
                , tellTo "z9" "uds:/s2" "stop"
                , tellTo "z8" "uds:/s2" "go on"
                ]
                `shouldBe` [True, False, False]

        it
            "stays one done for good after a later act on its item, unlike one that hides it for a time"
            $ [ actCase act
              | act@(Did deed items) <- map (actOn (pure one)) [minBound ..]
              , let logged = [did 0 deed items, acted 1 chief (Marked Seen (pure one))]
              , isRepeat (after 2) logged deed items
              ]
                `shouldBe` [AnsweredCase, MergedCase, ArchivedCase]

        it
            "never calls a resend a repeat once the watch shows its item again, whoever acted since"
            . hedgehog
            $ do
                wait <- forAll genWait
                let item = LostLead r1 3 NoRevive
                    key' = keyOf item
                logged <- forAll (genActsOn key')
                let shows' = not . null . openAt (after wait) chief logged $ [item]
                    toldLately =
                        any
                            (stillWithin (after wait) 900)
                            [line | line <- logged, Chief (Acted (Did _ _)) <- [line.event]]
                cover 3 "shown again, though told lately" (shows' && toldLately)
                cover 10 "shown again" shows'
                cover 10 "hidden" (not shows')
                (shows' && isRepeat (after wait) logged told [key']) === False

    describe "toldByCommand" $ do
        it "finds whom a command told these words, blanks at the ends aside" $
            toldByCommand (after 899) [did 0 told []] (verbatim " go on\n")
                `shouldBe` [LeadOf (runId "z9") (Address "uds:/s2")]

        it "finds none for other words, past 15 minutes, or for a line a hook logged" $
            [ toldByCommand (after 1) [did 0 told []] (verbatim "stop")
            , toldByCommand (after 900) [did 0 told []] (verbatim "go on")
            , toldByCommand
                (after 1)
                [(did 0 told []) {source = Hook (Digest "0123456789abcdef")}]
                (verbatim "go on")
            ]
                `shouldBe` [[], [], []]

    describe "answerGiven"
        $ it
            "reads the answer and who gave it from the root run, though its child asked, none given in its own session"
        $ map
            ((`answerGiven` qid) . answeredBy)
            [ UserSaid (verbatim "A")
            , provenBy "tabs" (InstructedLine 2)
            , provenBy "small plans" (PermittedPlan 2 plan)
            , InAgentSession
            ]
            `shouldBe` ( map
                            (Just . AnswerGiven qid (oneLine "Which?") (Chose "A") (EventRef (runId "a") 3))
                            [UsersWords, ChiefsProof, PlanPermission plan]
                            <> [Nothing]
                       )
  where
    one = key "ab00000000000000"
    two = key "ab10000000000000"
    three = key "ab20000000000000"
    key = ItemKey . Digest
    told = tellTo "z9" "uds:/s2" "go on"
    genActsOn item =
        Gen.list (Range.linear 1 4) $
            acted
                <$> Gen.element [0, 1, 600]
                <*> Gen.element [chief, Event.SessionId "other"]
                <*> Gen.element [Did told [item], Marked Taken (pure item)]
    tellTo to address = Told (LeadOf (runId to) (Address address)) . verbatim
    qid = QId (runId "kid") 1
    plan = PlanFile (absolutePath "/w/plan.md") (sha256Of "the plan")
    answeredBy decider =
        rootOf . engineer "a" $
            [ asksWhich qid Pick (ChildRun (runId "kid"))
            , OfQuestion (Forwarded qid TheUser)
            , OfQuestion (Answered qid (Chose "A") TheUser decider)
            ]

-- | Chief logged this deed so long after 'start'.
did :: NominalDiffTime -> Deed -> [ItemKey] -> Envelope
did wait deed = acted wait chief . Did deed

-- | This session of chief's logged this act so long after 'start'.
acted :: NominalDiffTime -> Event.SessionId -> Act -> Envelope
acted wait session act =
    (lineOf (runId "f1") 2 (Chief (Acted act)))
        { ts = after wait
        , source = Cli
        , session = Just session
        }

chief :: Event.SessionId
chief = Event.SessionId "chief"

after :: NominalDiffTime -> UTCTime
after wait = addUTCTime wait (read "2026-01-02 03:04:05 UTC")

-- | Often at the end of the 15 minutes that a message hides its item for.
genWait :: Gen NominalDiffTime
genWait =
    fromIntegral
        <$> Gen.choice [Gen.int (Range.linear 0 40000), Gen.element [899, 900]]
