module Processes.Handbacks.Logic.HandbackSpec (spec) where

import Data.Foldable (for_)
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Effect (Waiting (..))
import Engine.Graph.Flow (AgentRole (..))
import Engine.Run.Codec (parseStopLine)
import Engine.Run.Stored.Child qualified as Event (
    Stop (..),
    StopCause (..),
    StopReason (..),
 )
import Engine.Run.Stored.Span qualified as Event (HandoverReason (..))
import Engine.Run.Stored.Weight (Weight (..))
import Facts.Gaps.Api (
    Gap (..),
    GapArea (..),
    GapSource (Code),
    Severity (Papercut),
 )
import Facts.Gaps.Data.Stored.Gap (GapKind (Tool))
import Facts.Gaps.Testlib.GapGen (gapText)
import Facts.Questions.Api (Kind (..), Question (..))
import Facts.Questions.Testlib.QuestionGen (genQuestion)
import Hedgehog (Gen, forAll, tripping, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handbacks.Data.Derived.Handback (
    Handback (..),
    LoggedLine (..),
    Need (..),
    Token (..),
    UnloggedLine (..),
 )
import Processes.Handbacks.Data.Stored.Refusal (Refusal (..))
import Processes.Handbacks.Logic.Handback (
    loggedLines,
    parseHandback,
    proseLines,
    renderHandback,
    unloggedLines,
 )
import Processes.Handbacks.Logic.Refusal (refusalText)
import Processes.Handbacks.Logic.TokenLine (stopLine)
import Shared.Stored.Fuel (Area (..))
import Shared.Stored.QId (QId (..))
import Shared.Stored.StepArtifact (Sha (..), nonNone)
import Shared.Stored.Text (knownVerbatim, oneLineText)
import Shared.Testlib.IdGen (genRunId)
import Shared.Testlib.Spelled (oneLine, run, runId)
import Shared.Testlib.TextGen (genOneLine)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Handbacks.Logic.Handback" $ do
    it "handback_round_trips" . hedgehog $ do
        handback <- forAll genHandback
        tripping handback renderHandback parseHandback

    it "reads each token from line 1" $
        for_ tokens $ \(first, token) ->
            (.token) <$> parseHandback first `shouldBe` Right token

    it
        "refuses an AWAIT on anything but CI or a merge, naming the run its Run: line names"
        $ map
            (fmap (.token) . parseHandback)
            ["AWAIT deploy prod", "AWAIT handover context full\nRun: c1"]
            `shouldBe` [ Left (NotAwaitable "deploy" Nothing)
                       , Left (NotAwaitable "handover" (Just (runId "c1")))
                       ]

    it "says what an AWAIT may await" $
        refusalText (NotAwaitable "deploy" Nothing)
            `shouldBe` "AWAIT deploy: only ci or merge is awaited"

    it "reads line 1 pasted with the HANDBACK delivery prefix as the bare token" $
        for_ tokens $ \(first, token) ->
            (.token) <$> parseHandback ("HANDBACK " <> first) `shouldBe` Right token

    it "reads the last of a repeated trailer, and the areas touched" $
        parseHandback
            "READY\n\nReviewed head: 1111111\nReviewed head: 9f8e7d6\nTouches: auth, data-model"
            `shouldBe` Right
                (blank (Just (Ready (oneLine ""))))
                    { reviewedHead = Just (Sha "9f8e7d6")
                    , touches = Just (Set.fromList [Auth, DataModel])
                    }

    describe "a hand-back's Gap: and Decided: lines" $ do
        let area = GapArea (oneLine "research")
            fixer = AgentRole "fixer"
            report =
                "Decided: on line 1\nGap: code tool papercut slow grep\n- Decided: kept SQLite\n  * Decided IMPORTANT: dropped the cache\nGap: odd words\nDecided:  \nRun: no:run\n"
        it
            "log below line 1, in order, by the worker that sent them, though its trailers do not parse"
            $ loggedLines area fixer report
                `shouldBe` [ LoggedGap
                                (Gap Code Tool Papercut area (gapText "slow grep") fixer [])
                           , LoggedDecision fixer Routine (knownVerbatim "kept SQLite")
                           , LoggedDecision fixer Important (knownVerbatim "dropped the cache")
                           ]

        it "log nothing when malformed or blank, and are told apart" $
            unloggedLines report
                `shouldBe` [MalformedGap (gapText "odd words"), BlankDecision]

        it "are no prose, blank ones neither" $
            proseLines ("READY\nI looked.\n" <> Text.unlines (drop 1 (Text.lines report)))
                `shouldBe` ["I looked."]

    it
        "hands a re-plan stop up as a plan found wrong, not as a question asked (law Re-plan)"
        $ stopLine (Event.Stop (Event.Gave Event.Replan) "no such table")
            `shouldBe` "NEEDS_DECISION plan wrong: no such table"

    it "never reads chief's close from a hand-back, not even from its own line"
        . hedgehog
        $ do
            why <- forAll genOneLine
            parseStopLine (stopLine (Event.Stop Event.ClosedByChief (oneLineText why)))
                === Just
                    (Event.Stop Event.Blocked ("closed by chief: " <> oneLineText why))

    it "reads the Brief: line's version, and refuses one that is no v<n>" $
        map
            (fmap (.brief) . parseHandback . ("READY done\nBrief: " <>))
            ["v2", "2", "v0"]
            `shouldBe` [ Right (Just 2)
                       , Left (Why "Brief: 2 is no brief version: v<n>, as its brief names it")
                       , Left (Why "Brief: v0 is no brief version: v<n>, as its brief names it")
                       ]

    it "reads a Touches line that says none as no area" $
        (.touches) <$> parseHandback "READY\nTouches: None."
            `shouldBe` Right (Just Set.empty)

    it "refuses a Touches line naming no area" $
        parseHandback "READY\nTouches: auth, the parser"
            `shouldBe` Left (NoArea "the parser")

tokens :: [(Text, Maybe Token)]
tokens =
    [ ("READY done in abc", Just (Ready (oneLine "done in abc")))
    , ("READY: done", Just (Ready (oneLine "done")))
    ,
        ( "NEEDS_DECISION Design r7f2:3: which store?"
        , Just
            (NeedsDecision (Asks (Question (QId run 3) Design (oneLine "which store?"))))
        )
    ,
        ( "NEEDS_DECISION stuck: same rows twice"
        , Just (NeedsDecision (StuckOn (oneLine "same rows twice")))
        )
    ,
        ( "NEEDS_DECISION plan wrong: no such table"
        , Just (NeedsDecision (PlanWrong (oneLine "no such table")))
        )
    ,
        ( "NEEDS_DECISION should I?"
        , Just (NeedsDecision (Untyped (oneLine "should I?")))
        )
    , ("AWAIT ci https://pr/1", Just (Await Ci (oneLine "https://pr/1")))
    ,
        ( "AWAIT merge https://pr/1 https://pr/2"
        , Just (Await Merge (oneLine "https://pr/1 https://pr/2"))
        )
    , ("AWAIT handover crash", Just (AwaitHandover Event.Crash))
    , ("BLOCKED no access", Just (Blocked (oneLine "no access")))
    , ("FAILED tests red", Just (Failed (oneLine "tests red")))
    , ("| # | Severity | What |", Nothing)
    ]

blank :: Maybe Token -> Handback
blank token = Handback token Nothing Nothing Nothing Nothing Nothing Nothing []

genHandback :: Gen Handback
genHandback =
    -- One with no token and a Simplified: line reads as READY.
    Gen.filter (\handback -> isJust handback.token || isNothing handback.simplified) $
        Handback
            <$> Gen.maybe genToken
            <*> Gen.maybe genRunId
            <*> Gen.maybe genSha
            <*> Gen.maybe genSha
            <*> Gen.maybe (Set.fromList <$> Gen.subsequence [minBound .. maxBound])
            <*> Gen.maybe (Gen.integral (Range.linear 1 9))
            -- A Remaining: line that says none parses as no line.
            <*> Gen.maybe (Gen.mapMaybe nonNone genWords)
            <*> Gen.list (Range.linear 0 2) genWords
  where
    genWords =
        Text.unwords
            <$> Gen.list (Range.linear 1 4) (Gen.text (Range.linear 1 8) Gen.alphaNum)

genToken :: Gen Token
genToken =
    Gen.choice
        [ Ready <$> genOneLine
        , NeedsDecision <$> genNeed
        , Await <$> Gen.enumBounded <*> genOneLine
        , AwaitHandover <$> Gen.enumBounded
        , Blocked <$> genOneLine
        , Failed <$> genOneLine
        ]

genNeed :: Gen Need
genNeed =
    Gen.choice
        [ Asks <$> genQuestion
        , StuckOn <$> genOneLine
        , PlanWrong <$> genOneLine
        , -- Words no kind and no label start, as a reader's free question reads.
          Untyped . oneLine . ("which " <>) <$> Gen.text (Range.linear 0 20) Gen.alphaNum
        ]

genSha :: Gen Sha
genSha = Sha <$> Gen.text (Range.linear 7 40) Gen.hexit
