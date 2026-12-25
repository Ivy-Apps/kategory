-- | When chief's log already holds a deed, through "State.Protocol.Acts".
module State.Protocol.ActsSpec (spec) where

import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Artifact (sha256Of)
import State.Protocol.Acts
import State.Protocol.Inbox (
    Item (LostLead),
    MayRevive (NoRevive),
    keyOf,
    openAt,
 )
import State.Protocol.InboxGen (r1)
import State.Protocol.LineageGen (engineer, rootOf)
import State.Run.Ask (Above (TheUser), Kind (Pick), QId (..), Reply (Chose))
import State.Run.ChiefEvent hiding (Answered)
import State.Run.Event (
    Asker (Itself),
    Decider (..),
    Envelope (..),
    Event (Answered, Chief, Forwarded),
    ProofSource (..),
    Source (Cli, Hook),
 )
import State.Run.Event qualified as Event (SessionId (..))
import State.Run.EventGen (
    absolutePath,
    asksWhich,
    genAct,
    lineOf,
    oneLine,
    provenBy,
    runId,
    verbatim,
 )
import State.Run.Id (Digest (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Protocol.Acts" $ do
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

        it "never calls a resend a repeat once the watch shows its item again"
            . hedgehog
            $ do
                wait <- forAll genWait
                let item = LostLead r1 3 NoRevive
                    logged = [did 0 told [keyOf item]]
                    shows' = not (null (openAt (after wait) chief logged [item]))
                cover 10 "shown again" shows'
                cover 10 "hidden" (not shows')
                (shows' && isRepeat (after wait) logged told [keyOf item]) === False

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
            "reads the answer and who gave it from the run that asked, none given in its own session"
        $ map
            (\decider -> answerGiven (answeredBy decider) qid)
            [ UserSaid (verbatim "A")
            , provenBy "tabs" (InstructedLine 2)
            , provenBy "small plans" (PermittedPlan 2 plan)
            , InAgentSession
            ]
            `shouldBe` ( map
                            (Just . AnswerGiven qid (oneLine "Which?") (Chose "A") 3)
                            [UsersWords, ChiefsProof, PlanPermission plan]
                            <> [Nothing]
                       )
  where
    one = key "ab00000000000000"
    two = key "ab10000000000000"
    three = key "ab20000000000000"
    key = ItemKey . Digest
    told = tellTo "z9" "uds:/s2" "go on"
    tellTo to address = Told (LeadOf (runId to) (Address address)) . verbatim
    qid = QId (runId "a") 1
    plan = PlanFile (absolutePath "/w/plan.md") (sha256Of "the plan")
    answeredBy decider =
        rootOf
            ( engineer
                "a"
                [ asksWhich qid Pick Itself
                , Forwarded qid TheUser
                , Answered qid (Chose "A") TheUser decider
                ]
            )

-- | Chief logged this deed so long after 'start'.
did :: NominalDiffTime -> Deed -> [ItemKey] -> Envelope
did wait deed items =
    (lineOf (runId "f1") 2 (Chief (Acted (Did deed items))))
        { ts = after wait
        , source = Cli
        , session = Just chief
        }

chief :: Event.SessionId
chief = Event.SessionId "chief"

after :: NominalDiffTime -> UTCTime
after wait = addUTCTime wait (read "2026-01-02 03:04:05 UTC")

genDeed :: Gen (Deed, [ItemKey])
genDeed =
    Gen.mapMaybe
        (\case Did deed items -> Just (deed, items); Marked _ _ -> Nothing)
        genAct

-- | Often at the end of the 15 minutes that a message hides its item for.
genWait :: Gen NominalDiffTime
genWait =
    fromIntegral
        <$> Gen.choice [Gen.int (Range.linear 0 40000), Gen.element [899, 900]]
