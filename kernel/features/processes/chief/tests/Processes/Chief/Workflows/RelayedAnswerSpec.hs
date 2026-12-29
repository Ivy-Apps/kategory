-- | Which run an answer goes to when chief names its question by a code.
module Processes.Chief.Workflows.RelayedAnswerSpec (spec) where

import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Engine.Run.Stored.Event (Start (..))
import Facts.Questions.Api (QuestionEvent (Forwarded))
import Facts.Questions.Data.Stored.Asking (Asker (Itself))
import Facts.Questions.Data.Stored.Question (Above (TheUser), Kind (Design))
import Hedgehog (Gen, cover, evalMaybe, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Chief.Logic.Lineage (Member (..))
import Processes.Chief.Logic.Waiting (Typed, typedQuestion)
import Processes.Chief.Testlib.LineageGen (engineerFrom, holding)
import Processes.Chief.Workflows.RelayedAnswer (Reach (..), Relay (..), resolve)
import Run.Event (Event (OfQuestion))
import Run.Testlib.EventGen (asksWhich)
import Run.Testlib.LogLines (start)
import Shared.Console (Failure)
import Shared.Stored.Id (RunId)
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply (Chose))
import Shared.Stored.StepArtifact (Repo (..))
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "an answer to a code" $ do
    it "goes to the one question that has it, and nowhere when several do"
        . hedgehog
        $ do
            (scenes, picked) <- forAll genScenes
            code <- evalMaybe (typedQuestion (codeOf picked))
            let sharing = [scene.name | scene <- scenes, codeOf scene == codeOf picked]

            let answered = answeredIn (map rootOf scenes) code

            cover 10 "shared" (length sharing > 1)
            cover 10 "alone" (length sharing == 1)
            either (const Nothing) Just answered
                === case sharing of
                    [one] -> Just (pure (runId one))
                    _ -> Nothing

    it "goes the same way whatever runs do not read" . hedgehog $ do
        (scenes, picked) <- forAll genScenes
        code <- evalMaybe (typedQuestion (codeOf picked))
        unread <- forAll (traverse (const genUnread) scenes)
        let roots = map rootOf scenes
            among =
                concat
                    [ map unreadRun beside <> [holding (map unreadRun below) root]
                    | (root, (beside, below)) <- zip roots unread
                    ]

        let answered = answeredIn among code

        cover 20 "an unread root" (not (all (null . fst) unread))
        cover 20 "an unread child" (not (all (null . snd) unread))
        cover 10 "answered" (isRight answered)
        answered === answeredIn roots code

    it
        "goes to a question in triage only on proof, and only in the root its asker runs under"
        $ do
            let inTriage name = engineerFrom start name [asksWhich (QId (runId "r1") 2) Design Itself]
            typed <- maybe (fail "no question id") pure (typedQuestion "r1:2")

            [ either (const Nothing) Just (answeredWithin reach [root] typed)
              | root <- [inTriage "r1", inTriage "r2"]
              , reach <- [InTriageToo, SentUp]
              ]
                `shouldBe` [Just (pure (runId "r1")), Nothing, Nothing, Nothing]

-- | The roots the answer to this question goes to.
answeredIn :: [Member] -> Typed -> Either Failure (NonEmpty RunId)
answeredIn = answeredWithin SentUp

answeredWithin :: Reach -> [Member] -> Typed -> Either Failure (NonEmpty RunId)
answeredWithin reach members typed =
    fmap (.root) <$> resolve reach members (pure (typed, Chose "A"))

-- | A run that asked the user a question of this number, and the letter its repo gives the code.
data Scene = Scene {name :: Text, letter :: Text, place :: Maybe Repo, number :: Natural}
    deriving stock (Show)

codeOf :: Scene -> Text
codeOf scene = scene.letter <> tshow scene.number

rootOf :: Scene -> Member
rootOf scene =
    engineerFrom
        start {repo = scene.place}
        scene.name
        [asksWhich qid Design Itself, OfQuestion (Forwarded qid TheUser)]
  where
    qid = QId (runId scene.name) scene.number

unreadRun :: Text -> Member
unreadRun = Unread . runId

-- | Runs from few enough repos and numbers to share codes, and one of them.
genScenes :: Gen ([Scene], Scene)
genScenes = do
    names <- Gen.subsequence ["r2", "r3", "r4", "r5"]
    scenes <- traverse genScene ("r1" : names)
    (scenes,) <$> Gen.element scenes
  where
    genScene name = do
        (letter, place) <-
            Gen.element
                [ ("K", Just (Repo "acme" "kategory"))
                , ("K", Just (Repo "acme" "Kit"))
                , ("I", Just (Repo "acme" "10-ivy"))
                , ("X", Nothing)
                ]
        Scene name letter place <$> Gen.integral (Range.constant 2 3)

-- | Unread runs: those beside a root, and those below it.
genUnread :: Gen ([Text], [Text])
genUnread = (,) <$> Gen.subsequence ["u1", "u2"] <*> Gen.subsequence ["c1", "c2"]
