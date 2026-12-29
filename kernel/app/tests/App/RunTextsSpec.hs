module App.RunTextsSpec (spec) where

import App.RunTexts
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Set qualified as Set
import Data.Text (Text)
import Engine.Graph.Flow (scopePath)
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Engine.Run.Stored.Principal (
    Link (..),
    Parent (..),
    Principal (..),
 )
import Engine.Store.EventRow (EventRow (..))
import Engine.Store.Upcast (shipped, versionOf)
import Facts.Notes.Api (NoteEvent (..))
import Facts.Workgraph.Api (TaskState (InCi), WorkgraphEvent (TaskMoved))
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Run.Codec (eventRow)
import Run.Event
import Run.Testlib.EventGen (
    drafted,
    genEvent,
    goalTold,
    ruleTold,
    ticketWritten,
    told,
    userAnswered,
    userSaid,
 )
import Run.Testlib.FlowGen (genScopePath)
import Run.Testlib.LogLines (line, logOf, noted, start, started)
import Shared.Stored.Artifact qualified as Artifact
import Shared.Stored.FlowName (ReviewedFlow (PrReview))
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    DraftPr (..),
    PlanCall (..),
    Repo (..),
    ReviewTarget (..),
    RunFlow (..),
    Shape (..),
    Url (..),
    urlText,
 )
import Shared.Stored.Tier (Tier (Useful))
import Shared.Testlib.Spelled (absolutePath, oneLine, run, runId, uri)
import Shared.Testlib.TaskFixtures (refTo, ticketUrl)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "App.RunTexts" $ do
    describe "runTexts" $ do
        it "takes every text out of a log, the newest goal apart from the earlier ones" $
            runTexts (toLines everyText) `shouldBe` textsOfEvery

        it "reads the same out of the lines of the text types alone" $
            runTexts (textLines (toLines everyText)) `shouldBe` textsOfEvery

        it "reads the same out of any log's lines of the text types alone" . hedgehog $ do
            events <- forAll (Gen.nonEmpty (Range.linear 1 30) genLogged)
            let logged = toLines events
                whole = runTexts logged
            cover 20 "a link of a step" $
                any (`elem` [draftUrl, urlText ticketUrl]) whole.links
            runTexts (textLines logged) === whole

        it "leaves out a voided line's text" $ do
            let texts =
                    runTexts . toLines $
                        started :| [noted "kept", noted "wrong", OfEngine (Voided 2 "a slip")]
            map (.text) texts.notes `shouldBe` ["kept"]

        it "goes back to the earlier goal when the newest is voided" $ do
            let texts =
                    runTexts . toLines $
                        started
                            :| [goalTold "first", goalTold "second", OfEngine (Voided 2 "a slip")]
            (texts.goal, texts.instructions) `shouldBe` (Just (Goal 1 "first"), [])

        it "gives the PR of a draft inside a scope" $
            (runTexts . toLines $ started :| [drafted (scopePath "round") draft]).links
                `shouldBe` [draftUrl]

        it "gives the PR a review reviews, and the PR a round goes on with" $
            map
                (\begun -> (runTexts [line 0 (OfEngine (Started begun))]).links)
                [ following (Reviews PrReview (ReviewsPr draft.url))
                , start {principal = ByUser (RoundOn draft.url)}
                ]
                `shouldBe` [[draftUrl], [draftUrl]]

        it "reads a log without its start, which then has no origin" $ do
            let texts = runTexts [line 4 (noted "kept")]
            (texts.origin, map (.text) texts.notes) `shouldBe` (Nothing, ["kept"])

    describe "sortTypes" $ do
        it "knows a step in a scope, and an old name by the name it reads as" $
            sorted [("round/draft.done", 1), ("context_warned", 1), ("gap", 1)]
                `shouldBe` ([], [("round/draft.done", 1)])

        it "sorts an unknown type and an unknown version as unknown" $
            sorted
                [ ("no_such_type", 1)
                , ("note", 0)
                , ("note", 1)
                , ("note", versionOf shipped "note" + 1)
                ]
                `shouldBe` ([("no_such_type", 1), ("note", 0), ("note", 2)], [("note", 1)])

        it "takes a retired type as neither unknown nor a text, whatever its version" $
            sorted [("focused", 1), ("focused", 9)] `shouldBe` ([], [])

        it "takes an older version that is still read as known" $
            sorted [("shard", 1), ("shard", 2)] `shouldBe` ([], [])
  where
    -- By position: a record update of @flow@ is ambiguous, as a task has one too.
    following flow =
        let Start _ notes by ops top repo end = start
         in Start flow notes by ops top repo end
    toLines = NonEmpty.toList . logOf
    sorted raw =
        let types = sortTypes shipped (Set.fromList raw)
         in (Set.toList types.unknown, Set.toList types.texts)
    -- A void of an early line and a step with a link, both seldom generated otherwise.
    genLogged =
        Gen.frequency
            [ (5, genEvent)
            ,
                ( 1
                , OfEngine <$> (Voided <$> Gen.integral (Range.linear 0 29) <*> pure "a slip")
                )
            , (1, told <$> Gen.enumBounded <*> Gen.text (Range.linear 1 9) Gen.alphaNum)
            , (1, (`drafted` draft) <$> genScopePath)
            , (1, pure (ticketWritten ticketUrl))
            ]
    everyText =
        OfEngine
            (Started start {principal = ByRole (Parent parent Direct) OwnPr ChildConfirms})
            :| [ goalTold "the first goal"
               , ruleTold "a rule"
               , goalTold "the goal"
               , userSaid (QId run 1) (Chose "a choice") "my words"
               , userAnswered (QId run 2) (Other "my own")
               , noted "a note"
               , registered (Artifact.File file)
               , registered (Artifact.Url Artifact.Doc (uri "https://example.com/doc"))
               , registered (Artifact.Url Artifact.Doc (uri "https://example.com/doc"))
               , drafted mempty draft
               , ticketWritten ticketUrl
               , OfEngine (WorktreeMoved (absolutePath "/elsewhere") (Just moved))
               , OfEngine Restarted
               , OfEngine (Titled (oneLine "the first title"))
               , OfEngine (Titled (oneLine "the title"))
               , OfWorkgraph (TaskMoved (refTo "t1") (InCi (Url taskPr)))
               ]
    registered artifact = OfNote (ArtifactLogged artifact Nothing Nothing mempty Useful)
    file =
        Artifact.FileArtifact
            Artifact.Report
            ( Artifact.FileRef
                (absolutePath "/work/report.md")
                (Artifact.sha256Of "")
                (Artifact.sizeOf "")
            )
    textsOfEvery =
        RunTexts
            { origin =
                Just Origin {flow = start.flow, repo = Just moved, parent = Just parent}
            , title = Just "the title"
            , goal = Just (Goal 3 "the goal")
            , instructions = ["the first goal", "a rule"]
            , answers = ["a choice", "my words", "my own"]
            , notes = [TopicNote "topic" "a note"]
            , links =
                ["https://example.com/doc", draftUrl, "https://github.com/o/r/issues/1", taskPr]
            , files = ["report.md"]
            }
    parent = runId "p4r3"
    moved = Repo "o" "moved"
    draft = DraftPr (Url draftUrl) (Branch "main") (Branch "work")

-- | The lines a read of the text types alone gives.
textLines :: [Envelope] -> [Envelope]
textLines logged = filter ((`Set.member` types.texts) . typeOfLine) logged
  where
    types = sortTypes shipped (Set.fromList (map typeOfLine logged))
    typeOfLine envelope = let row = eventRow envelope in (row.eventType, row.schemaVersion)

draftUrl :: Text
draftUrl = "https://github.com/o/r/pull/1"

taskPr :: Text
taskPr = "https://github.com/o/r/pull/9"
