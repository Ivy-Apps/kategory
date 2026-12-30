module Processes.Relay.View.HostSpec (spec) where

import Data.Aeson (Object, Value (..), decodeStrict, encode, object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (for_)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Hedgehog (Gen, assert, cover, failure, footnoteShow, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Relay.Data.Derived.Answer
import Processes.Relay.Data.Derived.Host (PaneId (..))
import Processes.Relay.Data.Derived.Process (Pid)
import Processes.Relay.View.Herdr (herdr)
import Processes.Relay.View.Host
import Processes.Relay.View.Messages (reportText)
import Shared.Stored.StepArtifact (knownNonBlank)
import Shared.Testlib.JsonGen (genJson, genObject)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "what a host answers" $ do
    it "is unclear for any bytes that are no JSON object, with their size and why"
        . hedgehog
        $ do
            (bytes, oddity) <-
                forAll $
                    Gen.choice
                        [ (,NotJson) <$> Gen.filter (not . isJson) (Gen.bytes (Range.linear 0 64))
                        , (,NotAnObject) . line <$> Gen.filter (not . isObject) genJson
                        ]

            answered bytes
                === Unclear
                    Report
                        { method = "pane.process_info"
                        , cause = Odd (ByteString.length bytes) oddity
                        }

    it "is clear or an error only with our id and exactly one of the two" . hedgehog $ do
        id' <- forAll genId
        (result, refusal) <- forAll genOutcome

        let answer = answered (line (Object (envelope id' result refusal)))

        cover 5 "clear" (isClear answer)
        cover 5 "refused" (isRefused answer)
        cover 20 "unclear" (not (isClear answer || isRefused answer))
        case answer of
            Clear _ -> (id', result, refusal) === (Just ours, Just good, Nothing)
            Refused _ -> (id', result) === (Just ours, Nothing)
            Gone -> failure
            Unclear _ -> assert (not (id' == Just ours && plain result refusal))

    it "is read the same with keys we do not know" . hedgehog $ do
        extra <- forAll genObject
        (result, refusal) <-
            forAll (Gen.element [(Just good, Nothing), (Nothing, Just notFound)])
        let known = envelope (Just ours) result refusal

        answered (line (Object (known <> withoutOurs extra)))
            === answered (line (Object known))

    it "is never quoted in the log, wherever it echoes a token" . hedgehog $ do
        token <- forAll (("tok-" <>) <$> Gen.text (Range.singleton 12) Gen.alphaNum)
        answer <- forAll (Gen.element (echoing token))

        case answered answer of
            Unclear report -> assert (not (encodeUtf8 token `ByteString.isInfixOf` logged report))
            Refused code -> code === OtherCode
            other -> footnoteShow other *> failure

    it "is unclear with an id that is not ours, and names the error" $
        for_ [Just "", Just Null, Just (Number 1), Nothing] $ \id' ->
            answered (line (Object (envelope id' Nothing (Just notFound))))
                `isUnclearAs` ErrorWithOtherId (Just PaneNotFound)

    it "is unclear with a result and an error" $
        answered (line (Object (envelope (Just ours) (Just good) (Just notFound))))
            `isUnclearAs` ResultAndError (Just PaneNotFound)

    it "is unclear when the error has no code" $
        answered (line (Object (envelope (Just ours) Nothing (Just Null))))
            `isUnclearAs` ErrorWithoutCode

    it "is that no host runs when nobody listens" $
        readReply herdr request NobodyListens `shouldBe` Gone

    it "is unclear when none came, with the reason" $
        for_ [minBound ..] $ \silence ->
            readReply herdr request (NoReply silence)
                `shouldBe` Unclear Report {method = "pane.process_info", cause = Silent silence}
  where
    isUnclearAs answer oddity =
        [found | Unclear Report {cause = Odd _ found} <- [answer]] `shouldBe` [oddity]
    logged = encodeUtf8 . reportText

request :: Request Pid
request = herdr.rootPid (PaneId (knownNonBlank "w1:p1"))

answered :: ByteString -> Answer Pid
answered = readReply herdr request . Line

ours, good, notFound :: Value
ours = "pane.process_info"
good = object ["process_info" .= object ["shell_pid" .= (7 :: Int)]]
notFound =
    object ["code" .= String "pane_not_found", "message" .= String "pane not found"]

envelope :: Maybe Value -> Maybe Value -> Maybe Value -> Object
envelope id' result refusal =
    KeyMap.mapMaybe id (KeyMap.fromList parts)
  where
    parts = [("id", id'), ("result", result), ("error", refusal)]

genId :: Gen (Maybe Value)
genId =
    Gen.frequency
        [(4, pure (Just ours)), (1, pure (Just "")), (1, Gen.maybe genJson)]

-- | A result and an error: often one real one alone, else any mix.
genOutcome :: Gen (Maybe Value, Maybe Value)
genOutcome =
    Gen.frequency
        [ (1, pure (Just good, Nothing))
        , (1, pure (Nothing, Just notFound))
        , (2, (,) <$> genPart good <*> genPart notFound)
        ]
  where
    genPart real = Gen.maybe (Gen.choice [pure real, genJson])

-- | Each place an answer can put what it was sent.
echoing :: Text -> [ByteString]
echoing token =
    encodeUtf8 token
        : map
            (line . Object)
            [ envelope (Just (String token)) (Just good) Nothing
            , envelope (Just ours) (Just (String token)) Nothing
            , envelope (Just ours) Nothing (Just (String token))
            , envelope (Just ours) Nothing (Just coded)
            , envelope (Just "") Nothing (Just coded)
            , envelope (Just ours) (Just good) (Just coded)
            , KeyMap.fromList ["id" .= ours, "echo" .= token]
            ]
  where
    coded = object ["code" .= token, "message" .= token]

plain :: Maybe Value -> Maybe Value -> Bool
plain result refusal =
    (result, refusal) `elem` [(Just good, Nothing), (Nothing, Just notFound)]

-- | The envelope's own keys are not unknown ones.
withoutOurs :: Object -> Object
withoutOurs = KeyMap.filterWithKey (\key _ -> key `notElem` ["id", "result", "error"])

isJson :: ByteString -> Bool
isJson = isJust . decodeStrict @Value

isObject :: Value -> Bool
isObject = \case
    Object _ -> True
    _ -> False

isClear, isRefused :: Answer a -> Bool
isClear = \case
    Clear _ -> True
    Refused _ -> False
    Gone -> False
    Unclear _ -> False
isRefused = \case
    Refused _ -> True
    Clear _ -> False
    Gone -> False
    Unclear _ -> False

line :: Value -> ByteString
line = Lazy.toStrict . encode
