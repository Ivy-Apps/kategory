-- | What the packet prints of the user's words and of what the run found.
module App.Resume.MemorySpec (spec) where

import App.Resume qualified as Resume
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime (..), fromGregorian)
import Engine.Run.Stored.Event (EngineEvent (..))
import Engine.Run.Stored.Span (HandoverReason (..))
import Engine.Run.Stored.Weight (Weight (..))
import Facts.Notes.Api (
    Instruction (..),
    InstructionKind (..),
    Message (..),
    MessageId (..),
    NoteEvent (..),
    RankedBy (..),
    Retier (..),
 )
import Facts.Questions.Api (
    Above (..),
    Asker (..),
    Kind (..),
    Proposal (..),
    QuestionEvent (..),
 )
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Handover.Api (Handover (..))
import Run.Event
import Run.Testlib.EventGen (answeredHere, asksWhich, ruleAbout, userSaid)
import Run.Testlib.LogLines (fuelSet, logOf, start)
import Run.Testlib.RunGen (runUnder)
import Shared.Artifact (Blob (..), sha256Of, sizeOf)
import Shared.Layout (sectionText)
import Shared.Stored.Artifact (
    Artifact (..),
    FileArtifact (..),
    FileKind (..),
    FileRef (..),
 )
import Shared.Stored.Fuel (Fuel (Balanced))
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.Tier (Tier (..))
import Shared.Stored.Words (tshow)
import Shared.Testlib.Golden (golden)
import Shared.Testlib.Spelled (absolutePath, oneLine, run, titled, verbatim)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the packet of a run's memory" $ do
    it "prints a log from before messages were kept" $
        golden "resume/old-log.txt" (packetOf (Map.singleton 3 goalText) oldLog)

    it "prints unsorted words first, an answer's words under it and no words twice" $
        golden "resume/messages.txt" (packetOf Map.empty messageLog)

    describe "the user's words under an answer" $
        for_ orders $ \(what, events, under, unlinked) ->
            it what $
                (quotedUnder (packetOf Map.empty events), waitingIn (packetOf Map.empty events))
                    `shouldBe` (under, unlinked)

    it "prints every message once, whole or by a pointer at one that is whole"
        . hedgehog
        $ do
            texts <- forAll (Gen.list (Range.linear 1 6) genSaid)
            let said = zip [2 :: Natural ..] texts
                printed = Text.lines (packetOf Map.empty (map message texts))
                rowsOf n =
                    mapMaybe
                        (Text.stripPrefix ("unsorted message r7f2:" <> tshow n <> ": "))
                        printed
                targetOf = mapMaybe (Text.stripPrefix "words in message r7f2:")
            cover 20 "a pointer" (any (not . null . targetOf . rowsOf . fst) said)
            for_ said $ \(n, text) -> case (rowsOf n, targetOf (rowsOf n)) of
                ([_], [target]) -> do
                    let over = [whole | (m, whole) <- said, tshow m == target]
                    foldMap (rowsOf . fst) [one | one@(m, _) <- said, tshow m == target] === over
                    assert (any (text `Text.isInfixOf`) over)
                (rows, _) -> rows === [text]

    it
        "reads an answer and a ruling as fixed, the user's words under them as they were"
        $ decisionsIn
            ( packetOf
                Map.empty
                [ asksWhich (asked 2) Design Itself
                , OfQuestion (Forwarded (asked 2) TheUser)
                , message "Keep the cold flow as it is."
                , answeredHere (asked 2) (Other "Keep the cold flow as it is.") TheUser
                , OfNote (Retiered 5 (Fixed Core (verbatim "Keep the old flow as it is.")))
                , asksWhich (asked 7) Design Itself
                , OfQuestion (Forwarded (asked 7) TheUser)
                , answeredHere (asked 7) (Other "Short lists, as I read them on a phone.") TheUser
                , OfNote (Retiered 9 (Fixed Core (verbatim "Print lists under 45 characters.")))
                , asksWhich (asked 11) Fact Itself
                , OfQuestion (RuledOn (asked 11) cold)
                , OfNote (Retiered 12 (Fixed Core (verbatim "the cache is old")))
                ]
            )
            `shouldBe` [ "  r7f2:2 Design: Which? - Keep the old flow as it is."
                       , "    message r7f2:4: \"Keep the cold flow as it is.\""
                       , "  r7f2:7 Design: Which? - Short lists, as I read them on a phone."
                       , "    the agent wrote it as: \"Print lists under 45 characters.\""
                       , "  Ruling r7f2:11 Fact: the cache is old - a trace - a slow run"
                       ]

    it
        "keeps the user's own words whole where an equal answer is longer than its pointer"
        $ decisionsIn
            ( packetOf
                Map.empty
                (question <> [message long, answeredHere (asked 2) (Other long) TheUser])
            )
            `shouldBe` [ "  r7f2:2 Design: Which? - words in message r7f2:4"
                       , "    message r7f2:4: \"" <> long <> "\""
                       ]

    it "prints the start of a goal over 32 KB, and the command that loads it" $ do
        let printed =
                packetOf
                    Map.empty
                    [instructed GoalInstruction ("START " <> Text.replicate 33000 "x" <> " END")]
        Text.isInfixOf "START xxx" printed `shouldBe` True
        Text.isInfixOf "x END" printed `shouldBe` False
        Text.isInfixOf
            "goal, its start alone. Load it whole with `state show r7f2:2"
            printed
            `shouldBe` True

    it "prints a line for each item merged under another" $
        [ line
        | line <-
            Text.lines . packetOf Map.empty $
                [ noted "trap" "The cache is cold on the first run." Core
                , message "Mind the cache."
                , OfNote (Retiered 3 (MergedUnder 2))
                ]
        , "Mind the cache" `Text.isInfixOf` line
        ]
            `shouldBe` ["  under it: message \"Mind the cache.\" state show r7f2:3"]

{- | The orders in which a message, its question and its answer can reach the
log: what stands under the answers, by question, and what waits for the agent
to sort. Two real cases with one order of the log share a row.
-}
orders :: [(String, [Event], [Text], [Text])]
orders =
    [
        ( "asked twice, answered in turn: the later answer has the words of both"
        , two <> [message "H1", answers 2 "A", message "H2", answers 3 "B"]
        , ["6 H1", "6 H1", "8 H2"]
        , []
        )
    ,
        ( "one message for two questions stands under both"
        , two <> [message "1A 2B", answers 2 "A", answers 3 "B"]
        , ["6 1A 2B", "6 1A 2B"]
        , []
        )
    ,
        ( "words off the topic stand there too"
        , question <> [message "How long?", message "A", answers 2 "A"]
        , ["4 How long?", "5 A"]
        , []
        )
    ,
        ( "a reply before the question was logged waits, as words from before the run or its fork do"
        ,
            [ message "A"
            , asksWhich (asked 3) Design Itself
            , OfQuestion (Forwarded (asked 3) TheUser)
            , answers 3 "A"
            ]
        , []
        , ["2 A"]
        )
    ,
        ( "a correction after the answer waits, as a message typed while it was recorded does"
        , question <> [message "A", answers 2 "A", message "No, B"]
        , ["4 A"]
        , ["6 No, B"]
        )
    ,
        ( "answered again, the correction stands under the new answer"
        , question
            <> [ message "A"
               , answers 2 "A"
               , message "No, B"
               , OfEngine (Voided 5 "the user changed it")
               , answers 2 "B"
               ]
        , ["4 A", "6 No, B"]
        , []
        )
    ,
        ( "an answer the agent gave alone has none, nor one whose message was never logged"
        , question <> [answers 2 "A"]
        , []
        , []
        )
    ,
        ( "a message sent, taken back and sent anew stands in both versions"
        , question <> [message "Use A", message "Use A, not B", answers 2 "A"]
        , ["4 Use A", "5 Use A, not B"]
        , []
        )
    ,
        ( "a question open for hours takes every message since"
        , question <> map message ["H1", "H2", "H3", "H4"] <> [answers 2 "A"]
        , ["4 H1", "5 H2", "6 H3", "7 H4"]
        , []
        )
    ,
        ( "an answer chief relayed has no message of this run"
        , question <> [userSaid (asked 2) (Chose "A") "A it is"]
        , []
        , []
        )
    ]
  where
    answers n text = answeredHere (asked n) (Other text) TheUser
    two =
        [ asksWhich (asked 2) Design Itself
        , asksWhich (asked 3) Design Itself
        , OfQuestion (Forwarded (asked 2) TheUser)
        , OfQuestion (Forwarded (asked 3) TheUser)
        ]

question :: [Event]
question = [asksWhich (asked 2) Design Itself, OfQuestion (Forwarded (asked 2) TheUser)]

-- | The seq and words of each message under an answer.
quotedUnder :: Text -> [Text]
quotedUnder =
    map (Text.replace ": \"" " " . Text.dropEnd 1)
        . mapMaybe (Text.stripPrefix "    message r7f2:")
        . Text.lines

-- | The seq and words of each message nobody sorted.
waitingIn :: Text -> [Text]
waitingIn =
    map (Text.replace ": " " ")
        . mapMaybe (Text.stripPrefix "unsorted message r7f2:")
        . Text.lines

-- | The lines under the packet's decisions.
decisionsIn :: Text -> [Text]
decisionsIn =
    takeWhile ("  " `Text.isPrefixOf`)
        . drop 1
        . dropWhile (not . Text.isPrefixOf "decisions (")
        . Text.lines

long :: Text
long = "Use SQLite, and never a server of our own."

cold :: Proposal
cold =
    Proposal
        (oneLine "the cache is cold")
        (oneLine "a trace")
        (oneLine "a slow run")
        Nothing
        Routine

-- | A part of one sentence, so one message often holds another.
genSaid :: Gen Text
genSaid = do
    from <- Gen.int (Range.linear 0 3)
    size <- Gen.int (Range.constant 1 9)
    pure . Text.unwords . take size . drop from $
        Text.words "never touch the old branch before my morning review is over"

{- | The seqs: the question at 3, messages at 5 and 6, its answer at 7, then a
correction at 8, a message merged into the answer, a core one with a small fix,
one with a large edit, and a late one with the rule's words in it.
-}
messageLog :: [Event]
messageLog =
    [ instructed GoalInstruction "Ship it"
    , asksWhich (asked 3) Design Itself
    , OfQuestion (Forwarded (asked 3) TheUser)
    , message "How long does this take?"
    , message "Use SQLite, and never a server of our own."
    , answeredHere
        (asked 3)
        (Other "Use SQLite, and never a server of our own.")
        TheUser
    , message "No wait, a server is fine for the tests."
    , OfNote (Retiered 8 (MergedUnder 7))
    , message "Keep the cold flow as it is."
    , OfNote (Retiered 10 (Fixed Core (verbatim "Keep the old flow as it is.")))
    , message "The list is hard to read on my phone in the morning."
    , OfNote (Retiered 12 (Fixed Core (verbatim "Print lists under 45 characters.")))
    , instructed RuleInstruction "Ask me before you delete a branch."
    , handedOver Crash
    , message "One more. Ask me before you delete a branch. And push often."
    ]

message :: Text -> Event
message text =
    OfNote . UserMessage $
        Message
            (MessageId (titled ("id of " <> text)))
            (verbatim text)
            (UTCTime (fromGregorian 2027 1 2) 0)

{- | A log of every note event the kernel wrote before messages and facts: a
brief that is the goal, rules said twice, an answer typed here, one chief
relayed and the user's later words on it.
-}
oldLog :: [Event]
oldLog =
    [ instructed GoalInstruction goalText
    , filed Brief "/work/brief.md" goalText Core
    , instructed RuleInstruction "Never push to main, and keep the old flow."
    , instructed RuleInstruction twice
    , instructed ScopeInstruction twice
    , asksWhich (asked 7) Design Itself
    , OfQuestion (Forwarded (asked 7) TheUser)
    , answeredHere (asked 7) (Other twice) TheUser
    , asksWhich (asked 10) Design Itself
    , OfQuestion (Forwarded (asked 10) TheUser)
    , userSaid (asked 10) (Chose "A") "K52 A: ask before you add a table to it"
    , OfNote
        ( Instructed
            (ruleAbout (asked 10) (Chose "B") "K52 B after all, it needs no server")
            Nothing
        )
    , noted "core trap" "The cache is cold on the first run." Core
    , noted "useful trap" "The linter needs a warm store." Useful
    , noted "moved trap" "The old flow reads two files." Core
    , OfNote (Retiered 16 (Ranked Archive BySorting))
    , handedOver Context
    , noted "late trap" twice Core
    ]
  where
    twice = "The store is SQLite. Ask before you add a table to it."

goalText :: Text
goalText = "Ship the packet.\nNever push to main, and keep the old flow."

-- | The packet of a run that logged these after its fuel, which is at seq 1.
packetOf :: Map Natural Text -> [Event] -> Text
packetOf files events =
    foldMap sectionText . Resume.packetSections $
        Resume.Input
            { state = runUnder start logged
            , logged = logOf (OfEngine (Started start) :| logged)
            , notesDirs = Map.empty
            , bodies = Blob . encodeUtf8 <$> files
            , logBytes = 0
            }
  where
    logged = fuelSet Balanced : events

asked :: Natural -> QId
asked = QId run

instructed :: InstructionKind -> Text -> Event
instructed kind text =
    OfNote (Instructed (Instruction kind (verbatim text) Nothing) Nothing)

noted :: Text -> Text -> Tier -> Event
noted topic text = OfNote . Noted topic text mempty

filed :: FileKind -> FilePath -> Text -> Tier -> Event
filed kind path text =
    OfNote . ArtifactLogged (File (FileArtifact kind ref)) Nothing Nothing mempty
  where
    ref = FileRef (absolutePath path) (sha256Of bytes) (sizeOf bytes)
    bytes = encodeUtf8 text

handedOver :: HandoverReason -> Event
handedOver reason =
    HandedOver
        (Handover reason (verbatim "half done") (verbatim "sort the rest" :| []) mempty)
