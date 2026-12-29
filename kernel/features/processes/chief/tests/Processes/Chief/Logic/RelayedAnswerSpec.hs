-- | The user wins: what a relayed answer logs, over the real fold.
module Processes.Chief.Logic.RelayedAnswerSpec (spec) where

import Control.Arrow ((&&&))
import Control.Monad (foldM)
import Data.Either (fromRight, isLeft)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import Engine.Run.Stored.Child (
    Stop (..),
    StopCause (..),
    StopReason (..),
 )
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Facts.Notes.Api (NoteEvent (..))
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (..),
 )
import Facts.Questions.Api (QuestionEvent (..))
import Facts.Questions.Data.Stored.Asking (Asker (..))
import Facts.Questions.Data.Stored.Decider (Decider (..), ProofSource (..))
import Facts.Questions.Data.Stored.Question (
    Above (..),
    Basis (AnsweredBy),
    Kind (Design, Pick),
    Proposal (..),
    replyWords,
 )
import Facts.Questions.Testlib.QuestionGen (yesOn)
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Chief.Logic.RelayedAnswer
import Run.Event
import Run.Fold (Append (..), appendTo)
import Run.Fold qualified as Fold
import Run.Lifecycle qualified as Lifecycle
import Run.State (Refusal (..), RunState (..))
import Run.State qualified as State
import Run.Testlib.EventGen (answeredHere, asksWhich, provenBy, ruleAbout)
import Run.Testlib.LogLines (fuelSet, line, logOf, start)
import Run.Testlib.RunGen (childLead, flowGraph, replayedOn, toSlice)
import Shared.Stored.FlowName (FlowName (..))
import Shared.Stored.Fuel (Fuel (Balanced))
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Testlib.Spelled (oneLine, run, runId, verbatim)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Chief.Logic.RelayedAnswer" $ do
    describe "the user's words through chief" $ do
        it "answer a question that is open or parked" $
            map
                (newEvents (UserSays b) . after)
                [[], [Park]]
                `shouldBe` replicate 2 (Right [OfQuestion (Answered asked b TheUser (userSaid b))])

        it "replace chief's own answer in one go, the same reply too" $
            map
                (\reply -> newEvents (UserSays reply) (after [ChiefProves a]))
                [a, b]
                `shouldBe` [ Right
                                [ OfEngine (Voided 5 voidReason)
                                , OfQuestion (Answered asked reply TheUser (userSaid reply))
                                ]
                           | reply <- [a, b]
                           ]

        it "are logged beside chief's answer when work was built on it" $
            newEvents (UserSays b) (after [ChiefProves a, RuleOnAnswer])
                `shouldBe` Right [beside b Nothing]

        it "are logged beside the user's other answer, whoever wrote it down" $
            map
                (newEvents (UserSays b) . after . pure)
                [UserSays a, InSession a]
                `shouldBe` replicate 2 (Right [beside b Nothing])

        it "are logged beside the user's same answer when they are other words" $
            map
                (newEvents (UserSays a) . after . pure)
                [InSession a, UserRewords a]
                `shouldBe` replicate 2 (Right [beside a Nothing])

        it "retire the older words on the question they answer" $
            newEvents
                (UserSays a)
                (reopened (after [InSession a, UserSays b, UserRewords b]))
                `shouldBe` Right [beside a (Just 7), OfQuestion (Answered asked a TheUser (userSaid a))]

        it "answer the question where a ruling rests on the older words" $ do
            let relayed =
                    taking (UserSays a) (reopened (after [InSession a, UserSays b, RuleOnWords]))
            fmap (\now -> (map (.given) now.state.answers, wordsInForce now)) relayed
                `shouldBe` Right ([a], [ruleAbout asked a (wordsFor a)])

        it "retire the older words when they replace chief's own answer" $
            newEvents
                (UserSays a)
                (after [ChiefProves a, RuleOnAnswer, UserSays b, VoidRuling])
                `shouldBe` Right
                    [ OfEngine (Voided 5 voidReason)
                    , beside a (Just 7)
                    , OfQuestion (Answered asked a TheUser (userSaid a))
                    ]

        it "log the user's first answer again once the user came back to it" $
            newEvents (UserSays a) (after [UserSays a, UserSays b])
                `shouldBe` Right [beside a (Just 6)]

        it "are logged when the run ruled on the question itself" $
            newEvents
                (UserSays b)
                ( ran
                    start
                    [asksWhich asked Pick Itself, OfQuestion (RuledOn asked (yesOn Nothing))]
                )
                `shouldBe` Right [beside b Nothing]

        it "are news again once another instruction retired them" $
            newEvents
                (UserSays b)
                ( ran
                    start
                    ( forwardedTo TheUser
                        <> [ answeredHere asked a TheUser
                           , beside b Nothing
                           , OfNote
                                (Instructed (Instruction RuleInstruction (verbatim "neither") Nothing) (Just 6))
                           ]
                    )
                )
                `shouldBe` Right [beside b Nothing]

        it "are refused, not lost in silence, when a run over cannot hold them beside" $
            newEvents (UserSays b) (after [UserSays a, StopRun])
                `shouldBe` Left (Barred run (Lifecycle.AfterStop (Stop (Gave Blocked) "enough")))

        it "answer a child's question as its parent run does" $
            newEvents
                (UserSays b)
                ( ran
                    childLead
                    (forwardedTo parent <> [OfQuestion (Answered asked a parent (chiefProof a))])
                )
                `shouldBe` Right
                    [ OfEngine (Voided 5 voidReason)
                    , OfQuestion (Answered asked b parent (userSaid b))
                    ]

    describe "chief's own answer" $ do
        it "answers an open question" $
            newEvents (ChiefProves a) (after [])
                `shouldBe` Right [OfQuestion (Answered asked a TheUser (chiefProof a))]

        it "sends a question in triage up first, once its run's plan is confirmed too" $ do
            let inTriage = asksWhich asked Design Itself
                confirmed = ran start (toSlice <> [inTriage])
            -- Its own agent could not send it up.
            Fold.forwardRefused confirmed.state asked `shouldSatisfy` isLeft
            map (newEvents (ChiefProves a)) [ran start [inTriage], confirmed]
                `shouldBe` replicate
                    2
                    ( Right
                        [ OfQuestion (Forwarded asked TheUser)
                        , OfQuestion (Answered asked a TheUser (chiefProof a))
                        ]
                    )

        it "on a child's question goes up from its parent run, and down into the child" $ do
            let inParent = ran start [asksWhich asked Design (ChildRun (runId "c1"))]
                inChild = ran childLead (forwardedTo parent)
            map (newEvents (ChiefProves a)) [inParent, inChild]
                `shouldBe` [ Right
                                [ OfQuestion (Forwarded asked TheUser)
                                , OfQuestion (Answered asked a TheUser (chiefProof a))
                                ]
                           , Right [OfQuestion (Answered asked a parent (chiefProof a))]
                           ]

        it "is refused on an open question the user has words on" $
            newEvents
                (ChiefProves a)
                (after [ChiefProves a, RuleOnAnswer, UserSays b, VoidRuling, VoidProof])
                `shouldBe` Left (AnsweredOtherwise asked b)

    describe "in any order and with retries" $ do
        it "the_users_last_word_is_the_current_one" . hedgehog $ do
            History said final <- forAll genHistory
            cover 30 "the user said something" (not (null said))
            cover 15 "more than once" (length said > 1)
            cover 5 "beside chief's answer" (isJust (heldProof final) && not (null said))
            [ (now.reply, byChief now.decider)
              | not (null said)
              , now <- toList (newest final)
              ]
                === [(word, False) | word <- take 1 (reverse said)]

        it "the_same_relay_twice_logs_nothing_the_second_time" . hedgehog $ do
            before <- (.ran) <$> forAll genHistory
            reply <- forAll genReply
            case taking (UserSays reply) before of
                Left _ -> pure ()
                Right once -> do
                    cover 5 "logged beside" (not (answeredWith reply once))
                    cover 30 "answered" (answeredWith reply once)
                    newEvents (UserSays reply) once === Right []

        it "an_accepted_relay_is_the_newest_word_and_no_older_one_stays_in_force"
            . hedgehog
            $ do
                history <- (.ran) <$> forAll genHistory
                before <-
                    forAll (Gen.frequency [(1, pure history), (3, pure (reopened history))])
                reply <- forAll genReply
                (act, decider, words') <-
                    forAll . Gen.element $
                        [ (UserSays reply, userSaid reply, wordsFor reply)
                        , (UserRewords reply, reworded reply, otherWordsFor reply)
                        ]
                case taking act before of
                    Left _ -> assert (State.over before.state)
                    Right once -> do
                        let overOlder =
                                isJust (State.pendingAt before.state asked)
                                    && not (null (wordsInForce before))
                        cover 3 "answered over older words" overOlder
                        cover 1 "over older words a ruling rests on" $
                            overOlder && ruledOnWords before
                        cover 10 "logged beside" (not (null (wordsInForce once)))
                        fmap ((.reply) &&& (.decider)) (newest once) === Just (reply, decider)
                        filter (/= ruleAbout asked reply words') (wordsInForce once) === []

        it "chiefs_answer_after_the_users_changes_nothing" . hedgehog $ do
            before <- (.ran) <$> forAll genHistory
            said <- forAll genReply
            proven <- forAll genReply
            case taking (UserSays said) before of
                Left _ -> pure ()
                Right once -> do
                    cover 20 "another reply" (said /= proven)
                    fromRight [] (newEvents (ChiefProves proven) once) === []

        it "a_replacement_is_whole_or_nothing_of_it" . hedgehog $ do
            before <- (.ran) <$> forAll genHistory
            reply <- forAll genReply
            case newEvents (UserSays reply) before of
                Left _ -> pure ()
                Right events -> do
                    let voids = [n | OfEngine (Voided n _) <- events]
                        older =
                            [n | (n, one) <- Map.toList before.state.instructions, isJust one.about]
                        told = beside reply (listToMaybe older)
                        answer = OfQuestion (Answered asked reply TheUser (userSaid reply))
                    cover 3 "replaced" (not (null voids))
                    cover 3 "beside chief's answer" (isJust (heldProof before) && null voids)
                    case voids of
                        [] -> assert (events `elem` [[], [told], [answer], [told, answer]])
                        _ -> do
                            voids === toList (heldProof before)
                            drop (length voids) events === [told | not (null older)] <> [answer]

        it "at_most_one_line_of_the_users_words_is_in_force" . hedgehog $ do
            final <- (.ran) <$> forAll genHistory
            let inForce = wordsInForce final
            cover 10 "one" (length inForce == 1)
            assert (length inForce <= 1)

    describe "what an answer replaced" $ do
        it "is chief's answer with another reply, the last one" $
            map
                (fmap ((.reply) &&& (.line)) . replaced . after)
                [ [ChiefProves a, UserSays b]
                , [ChiefProves a, VoidProof, ChiefProves b, UserSays (Chose "C")]
                , [ChiefProves a, VoidProof, InSession b]
                ]
                `shouldBe` [Just (a, 5), Just (b, 7), Just (a, 5)]

        it "is nothing for the same reply, no replacement or no answer in force" $
            map
                (replaced . after)
                [ [ChiefProves a, UserSays a]
                , [ChiefProves a]
                , [ChiefProves a, VoidProof]
                , [ChiefProves a, RuleOnAnswer, UserSays b]
                ]
                `shouldBe` replicate 4 Nothing

        it "is no answer of the user's own that was voided" $
            replaced
                ( ran
                    start
                    ( forwardedTo TheUser
                        <> [ answeredHere asked a TheUser
                           , OfEngine (Voided 5 "a typo")
                           , answeredHere asked b TheUser
                           ]
                    )
                )
                `shouldBe` Nothing
  where
    a = Chose "A"
    b = Chose "B"
    parent = ParentRun (runId "p1")
    voidReason = "the user answered it, through chief"

-- | A run's log and where it stands.
data Ran = Ran {state :: RunState, logged :: NonEmpty Envelope}
    deriving stock (Show)

-- | What may happen to the asked question, by whoever may do it.
data Act
    = UserSays Reply
    | -- | The same reply as 'UserSays', in other words.
      UserRewords Reply
    | ChiefProves Reply
    | InSession Reply
    | Park
    | -- | A ruling on the run's other question, based on the answer: it blocks a void of it.
      RuleOnAnswer
    | -- | The same ruling, based on the user's words in force: it blocks a void of them.
      RuleOnWords
    | VoidRuling
    | VoidProof
    | StopRun
    deriving stock (Eq, Show)

-- | The events this logs in the run, or why the run refuses them.
newEvents :: Act -> Ran -> Either Refusal [Event]
newEvents act before =
    map (.event) . drop (length before.logged) . toList . (.logged)
        <$> taking act before

taking :: Act -> Ran -> Either Refusal Ran
taking act ran' = case act of
    UserSays reply -> relayed reply (userSaid reply)
    UserRewords reply -> relayed reply (reworded reply)
    ChiefProves reply -> relayed reply (chiefProof reply)
    InSession reply -> commit ran' [answeredHere asked reply TheUser]
    Park -> commit ran' [OfQuestion (QuestionParked asked (oneLine "later"))]
    RuleOnAnswer -> commit ran' (map ruledOn answers)
    RuleOnWords -> commit ran' (map ruledOn (Map.keys ran'.state.instructions))
    VoidRuling ->
        commit
            ran'
            [undone e.seq | e <- keptLines ran', OfQuestion (RuledOn _ _) <- [e.event]]
    VoidProof -> commit ran' (map undone (toList (heldProof ran')))
    StopRun -> commit ran' [stop]
  where
    relayed reply = logWith (commit ran') . toLog ran'.state ran'.logged asked reply
    ruledOn n = OfQuestion (RuledOn other (yesOn (Just (basisOn n))))
    answers = [e.seq | e <- keptLines ran', OfQuestion Answered {} <- [e.event]]
    stop = OfEngine (Stopped (Stop (Gave Blocked) "enough"))

-- | All of the events or none, each a CLI line.
commit :: Ran -> [Event] -> Either Refusal Ran
commit = foldM $ \before event -> do
    let envelope = line (fromIntegral (length before.logged)) event
    appendTo (flowGraph EngineerFlow) before.state before.logged envelope >>= \case
        Appended state -> Right (Ran state (before.logged <> pure envelope))
        AlreadyLogged -> Right before

-- | The line at this seq voided by hand.
undone :: Natural -> Event
undone n = OfEngine (Voided n "undone")

-- | The run's lines no void undid, oldest first.
keptLines :: Ran -> [Envelope]
keptLines = fst . Fold.unvoided . toList . (.logged)

-- | The decision to go by on the asked question.
newest :: Ran -> Maybe Decided
newest ran' = Map.lookup asked (newestDecided ran'.state ran'.logged)

-- | Chief's answer that the asked question's answer in force replaced.
replaced :: Ran -> Maybe Decided
replaced ran' = replacedBefore ran'.logged asked

-- | A ruling's basis on the line at this seq.
basisOn :: Natural -> Basis
basisOn n = AnsweredBy (eventId (line n (OfEngine (Voided 0 ""))))

-- | The seq of chief's own answer the run holds, if it holds one.
heldProof :: Ran -> Maybe Natural
heldProof ran' =
    listToMaybe
        [ e.seq
        | e <- keptLines ran'
        , OfQuestion (Answered _ _ _ decider) <- [e.event]
        , byChief decider
        ]

-- | The user's words on a question that the run holds as instructions.
wordsInForce :: Ran -> [Instruction]
wordsInForce = filter (isJust . (.about)) . Map.elems . (.state.instructions)

-- | Whether the run's ruling rests on the user's words in force.
ruledOnWords :: Ran -> Bool
ruledOnWords ran' =
    or
        [ basis == basisOn n
        | e <- keptLines ran'
        , OfQuestion (RuledOn _ Proposal {basis = Just basis}) <- [e.event]
        , n <- Map.keys ran'.state.instructions
        ]

-- | The question open again, its answer undone by hand, unless work rests on that answer.
reopened :: Ran -> Ran
reopened ran' =
    fromRight ran' $
        commit
            ran'
            [undone e.seq | e <- keptLines ran', OfQuestion Answered {} <- [e.event]]

byChief :: Decider -> Bool
byChief = \case
    ByProof _ -> True
    UserSaid _ -> False
    InAgentSession -> False

answeredWith :: Reply -> Ran -> Bool
answeredWith reply ran' = reply `elem` map (.given) ran'.state.answers

-- | A user's engineer run whose question went to the user, then these acts, each taken.
after :: [Act] -> Ran
after = orFail . foldM (flip taking) (ran start (forwardedTo TheUser))

ran :: Start -> [Event] -> Ran
ran from events = orFail (commit begun (fuelSet Balanced : events))
  where
    first = logOf (pure (OfEngine (Started from)))
    begun = Ran (replayedOn (flowGraph EngineerFlow) first) first

orFail :: Either Refusal a -> a
orFail = either (error . show) id

-- | What the user said that the run took, in order, and the run after it all.
data History = History {said :: [Reply], ran :: Ran}
    deriving stock (Show)

-- | Acts in any order: one the run refuses leaves it as it was.
genHistory :: Gen History
genHistory = do
    -- An answer of chief's, words of the user's beside an answer and work built on either are too rare drawn act by act.
    opening <-
        Gen.element
            [ []
            , [ChiefProves (Chose "A")]
            , [ChiefProves (Chose "A"), RuleOnAnswer, UserSays (Chose "B")]
            , [UserSays (Chose "A"), UserSays (Chose "B")]
            , [UserSays (Chose "A"), UserSays (Chose "B"), RuleOnWords]
            ]
    foldl' next (History [] (after [])) . (opening <>)
        <$> Gen.list (Range.constant 0 5) genAct
  where
    next history act = case taking act history.ran of
        Left _ -> history
        Right now -> History (history.said <> heard act history.ran now) now
    heard act before now = case act of
        UserSays reply -> [reply]
        UserRewords reply -> [reply]
        -- One that changed nothing repeats the answer held, chief's too: no word of the user's.
        InSession reply -> [reply | length now.logged > length before.logged]
        ChiefProves _ -> []
        Park -> []
        RuleOnAnswer -> []
        RuleOnWords -> []
        VoidRuling -> []
        VoidProof -> []
        StopRun -> []

genAct :: Gen Act
genAct =
    Gen.frequency
        [ (4, UserSays <$> genReply)
        , (2, UserRewords <$> genReply)
        , (6, ChiefProves <$> genReply)
        , (1, InSession <$> genReply)
        , (1, pure Park)
        , (4, pure RuleOnAnswer)
        , (2, pure RuleOnWords)
        , (2, pure VoidRuling)
        , (2, pure VoidProof)
        , (1, pure StopRun)
        ]

genReply :: Gen Reply
genReply = Gen.element [Chose "A", Chose "B"]

asked, other :: QId
asked = QId run 2
other = QId run 3

-- | Both questions asked, and the first sent up: the next line is at seq 5.
forwardedTo :: Above -> [Event]
forwardedTo above =
    [ asksWhich asked Design Itself
    , asksWhich other Pick Itself
    , OfQuestion (Forwarded asked above)
    ]

wordsFor :: Reply -> Text
wordsFor reply = "K2 " <> replyWords reply

otherWordsFor :: Reply -> Text
otherWordsFor reply = "again, " <> wordsFor reply

userSaid, reworded :: Reply -> Decider
userSaid = UserSaid . verbatim . wordsFor
reworded = UserSaid . verbatim . otherWordsFor

-- | The user's words logged beside the answer, replacing this line.
beside :: Reply -> Maybe Natural -> Event
beside reply = OfNote . Instructed (ruleAbout asked reply (wordsFor reply))

chiefProof :: Reply -> Decider
chiefProof reply = provenBy (replyWords reply) (InstructedLine 3)
