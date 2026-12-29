{- | A worker's hand-back on the wire (#360): a token on line 1, then the
trailer lines the kernel reads anywhere below it, or on a line 1 with no
token; other lines are prose.
'parseHandback' and 'renderHandback' are the two directions of the one
format. "Processes.Handbacks.Logic.Typing" turns a parsed hand-back into what
the run records.
-}
module Processes.Handbacks.Logic.Handback (
    parseHandback,
    proseLines,
    tokenPayload,
    lineOneWord,
    messageGaps,
    messageGapLines,
    parseTouches,
    touchesText,
    renderHandback,
    handoverHandback,

    -- * For task owners: import these from their home, then drop them here
    Handback (..),
    Token (..),
    Need (..),
    Waiting (..),
    tokenWords,
    Refusal (..),
    refusalText,
    areaNames,
    tokenLine,
    stopLine,
    Typed (..),
    typeHandback,
    stepArea,
    handbackEnding,
    handbackWord,
    typeDirectHandback,
    childGone,
    childOver,
    stepHere,
    awaitedStep,
) where

import Control.Applicative ((<|>))
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Effect (Waiting (..))
import Engine.Graph.Flow (AgentRole)
import Engine.Run.Codec (handoverReasonText, tokenWordText, waitingText)
import Engine.Run.Stored.Span (TokenWord (..))
import Engine.Run.Stored.Span qualified as Event (HandoverReason)
import Engine.Run.Stored.Weight (Weight (..), rulingPrefix)
import Facts.Gaps.Api (GapArea, GapLine, gapLineText, parseGapLine)
import Facts.Questions.Api (Question (..), parseKind)
import Facts.Workgraph.Api qualified as Slice
import Numeric.Natural (Natural)
import Processes.Handbacks.Data.Derived.Handback (
    Handback (..),
    Need (..),
    Token (..),
    Typed (..),
 )
import Processes.Handbacks.Data.Stored.Refusal (Refusal (..))
import Processes.Handbacks.Logic.Child (
    childGone,
    childOver,
    typeDirectHandback,
 )
import Processes.Handbacks.Logic.Refusal (areaNames, refusalText, tokenWords)
import Processes.Handbacks.Logic.Step (
    awaitedStep,
    gapEvents,
    stepArea,
    stepHere,
 )
import Processes.Handbacks.Logic.TokenLine (
    asOneLine,
    handbackEnding,
    handbackWord,
    handoverWord,
    stopLine,
    tokenLine,
 )
import Processes.Handbacks.Logic.Typing (typeHandback)
import Run.Event (Event)
import Shared.List (lastMaybe)
import Shared.Stored.Fuel (Area, parseByName)
import Shared.Stored.Id (RunId, parseRunId, runIdText)
import Shared.Stored.QId (parseQId)
import Shared.Stored.StepArtifact (
    Sha (..),
    areaText,
    nonNone,
    parseNamesOrNone,
    shaText,
 )
import Shared.Stored.Text (parseOneLine)

parseHandback :: Text -> Either Refusal Handback
parseHandback message = do
    run <- traverse runNamed (trailer RunLine)
    written <- parseToken run first
    reviewedHead <- traverse (sha "Reviewed head:") (trailer ReviewedHeadLine)
    simplified <- traverse (sha "Simplified:") (trailer SimplifiedLine)
    -- A pr-simplifier's sha is its done: one that wrote no token handed back READY.
    token <- case (written, simplified) of
        (Nothing, Just _) -> Just . Ready <$> asOneLine first
        _ -> Right written
    touches <- traverse parseTouches (trailer TouchesLine)
    brief <- traverse parseBrief (trailer BriefLine)
    let remaining = nonNone . Text.strip =<< trailer RemainingLine
        gaps = gapLines rest
        important = values (rulingPrefix Important)
    Right
        Handback
            { token
            , run
            , reviewedHead
            , simplified
            , touches
            , brief
            , remaining
            , gaps
            , important
            }
  where
    (first, rest) = lineOne message
    {- Unlike git, which never reads a trailer in the title: a line 1 with no
    token is no title, and workers put a trailer there.
    -}
    values prefix = mapMaybe (Text.stripPrefix prefix) (pastToken message)
    -- The last such line wins, as a re-review's report repeats its head.
    trailer = lastMaybe . values . trailerLabel
    runNamed raw = maybe (Left . Why $ "Run: " <> raw <> " is no run id") Right (parseRunId raw)
    sha label raw = case Text.strip raw of
        "" -> Left (Why (label <> " names no sha"))
        named -> Right (Sha named)

-- | A line below line 1 that 'parseHandback' reads once, the last one with its label.
data Trailer
    = RunLine
    | ReviewedHeadLine
    | SimplifiedLine
    | TouchesLine
    | BriefLine
    | RemainingLine
    deriving stock (Eq, Show, Enum, Bounded)

trailerLabel :: Trailer -> Text
trailerLabel = \case
    RunLine -> "Run: "
    ReviewedHeadLine -> "Reviewed head:"
    SimplifiedLine -> "Simplified:"
    TouchesLine -> "Touches:"
    BriefLine -> "Brief:"
    RemainingLine -> "Remaining:"

-- | Line 1, less the @HANDBACK @ an agent may paste as @state next@ delivered it, and the lines below.
lineOne :: Text -> (Text, [Text])
lineOne message = case Text.lines message of
    [] -> ("", [])
    top : below -> (fromMaybe top (Text.stripPrefix "HANDBACK " top), below)

{- | The lines 'parseHandback' does not read: the worker's prose, its block
among them. Line 1 is prose too when it opens with no token word.
-}
proseLines :: Text -> [Text]
proseLines = filter (not . readsLine) . pastToken

-- | The lines past line 1's token: line 1 too when it opens with none.
pastToken :: Text -> [Text]
pastToken message = case tokenWordOf first of
    Just _ -> rest
    Nothing -> first : rest
  where
    (first, rest) = lineOne message

-- | Line 1's text after its token word, when it opens with one: prose 'proseLines' leaves out.
tokenPayload :: Text -> Maybe Text
tokenPayload message = snd (tokenSplit first) <$ tokenWordOf first
  where
    first = fst (lineOne message)

-- | Whether 'parseHandback' reads this line, below line 1: a trailer, a @Gap:@ line or a ruling.
readsLine :: Text -> Bool
readsLine line =
    any
        (`Text.isPrefixOf` line)
        (rulingPrefix Important : map trailerLabel [minBound .. maxBound])
        || not (null (gapLines [line]))

gapLines :: [Text] -> [GapLine]
gapLines = mapMaybe parseGapLine

{- | The token word line 1 opens with, as 'parseHandback' reads it, also
when the rest of the hand-back does not parse.
-}
lineOneWord :: Text -> Maybe TokenWord
lineOneWord = tokenWordOf . fst . lineOne

-- | The gaps a hand-back's @Gap:@ lines log, as 'typeHandback' logs them, also when the rest of it does not parse.
messageGaps :: GapArea -> AgentRole -> Text -> [Event]
messageGaps here agent = gapEvents here agent . messageGapLines

-- | A hand-back's @Gap:@ lines below line 1, also when the rest of it does not parse.
messageGapLines :: Text -> [GapLine]
messageGapLines = gapLines . snd . lineOne

-- | A @Brief:@ line's version: @v@ and a number from 1, as the brief names it.
parseBrief :: Text -> Either Refusal Natural
parseBrief raw = maybe (Left refused) Right (Slice.parseVersion raw)
  where
    refused =
        Why $
            "Brief: "
                <> Text.strip raw
                <> " is no brief version: v<n>, as its brief names it"

-- | Line 1's token, of the hand-back whose @Run:@ line names this run, if any.
parseToken :: Maybe RunId -> Text -> Either Refusal (Maybe Token)
parseToken run line = case tokenWordOf line of
    Just ReadyWord -> Just . Ready <$> asOneLine payload
    Just NeedsDecisionWord -> Just . NeedsDecision <$> parseNeed payload
    Just AwaitWord -> Just <$> parseAwait run payload
    Just BlockedWord -> Just . Blocked <$> asOneLine payload
    Just FailedWord -> Just . Failed <$> asOneLine payload
    Nothing -> Right Nothing
  where
    payload = snd (tokenSplit line)

-- | What an @AWAIT@ waits on, of the hand-back whose @Run:@ line names this run, if any.
parseAwait :: Maybe RunId -> Text -> Either Refusal Token
parseAwait run payload = case (parseByName waitingText what, handover) of
    (Just waiting, _) -> Await waiting <$> asOneLine refs
    (Nothing, Just reason) -> Right (AwaitHandover reason)
    (Nothing, Nothing) -> Left (NotAwaitable what run)
  where
    (what, refs) = tokenSplit payload
    handover
        | what == handoverWord = parseByName handoverReasonText refs
        | otherwise = Nothing

-- | The token word a line 1 opens with, if any.
tokenWordOf :: Text -> Maybe TokenWord
tokenWordOf line = parseByName tokenWordText (fromMaybe written (Text.stripSuffix ":" written))
  where
    -- "READY: done" reads as "READY done": agents often colon the token.
    written = fst (tokenSplit line)

-- | Line 1's first word, and the payload after the space past it.
tokenSplit :: Text -> (Text, Text)
tokenSplit = fmap (Text.drop 1) . Text.breakOn " "

parseNeed :: Text -> Either Refusal Need
parseNeed payload =
    fromMaybe (Untyped <$> asOneLine payload) $
        (fmap StuckOn . asOneLine <$> labelled "stuck:")
            <|> (fmap PlanWrong . asOneLine <$> labelled "plan wrong:")
            <|> (Right . Asks <$> parseAsked payload)
  where
    labelled label = lessSpace <$> Text.stripPrefix label payload
    lessSpace after = fromMaybe after (Text.stripPrefix " " after)

-- | A question in 'Facts.Questions.View.Lines.questionLine''s shape: @<Kind> <qid>: <question>@.
parseAsked :: Text -> Maybe Question
parseAsked payload = do
    let (kindWord, afterKind) = tokenSplit payload
        (qidWord, afterQId) = Text.breakOn ": " afterKind
    kind <- parseKind kindWord
    qid <- parseQId qidWord
    text <- parseOneLine =<< Text.stripPrefix ": " afterQId
    Just (Question qid kind text)

parseTouches :: Text -> Either Refusal (Set Area)
parseTouches = parseNamesOrNone area
  where
    area name = maybe (Left (NoArea name)) Right (parseByName areaText name)

touchesText :: Set Area -> Text
touchesText areas = case Set.toList areas of
    [] -> "none"
    named -> Text.intercalate ", " (map areaText named)

renderHandback :: Handback -> Text
renderHandback handback =
    Text.unlines $
        maybe "" tokenLine handback.token
            : catMaybes
                [ ("Run: " <>) . runIdText <$> handback.run
                , ("Reviewed head: " <>) . shaText <$> handback.reviewedHead
                , ("Simplified: " <>) . shaText <$> handback.simplified
                , ("Touches: " <>) . touchesText <$> handback.touches
                , Slice.briefLine <$> handback.brief
                , ("Remaining: " <>) <$> handback.remaining
                ]
                <> map (("Gap: " <>) . gapLineText) handback.gaps
                <> map (rulingPrefix Important <>) handback.important

-- | A tasked child's hand-back once it handed its run over ('AwaitHandover').
handoverHandback :: RunId -> Event.HandoverReason -> Text
handoverHandback child reason =
    renderHandback
        Handback
            { token = Just (AwaitHandover reason)
            , run = Just child
            , reviewedHead = Nothing
            , simplified = Nothing
            , touches = Nothing
            , brief = Nothing
            , remaining = Nothing
            , gaps = []
            , important = []
            }
