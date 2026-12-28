module AgentContext.RecordSpec (spec) where

import AgentContext.Client qualified as Client
import AgentContext.Delivery (
    Owner (..),
    Part (..),
    Request (..),
    Sender (..),
    ToolBlocks (..),
 )
import AgentContext.Gen (genRequest)
import AgentContext.Lock (Flavor (..), Key (..), Lock, Row (..))
import AgentContext.Lock qualified as Lock
import AgentContext.Record
import AgentContext.Section (SectionName (..))
import AgentContext.Testlib (clean, name)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Hedgehog (Gen, cover, evalEither, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "build" $ do
    it "makes a lock that parses back" $ hedgehog $ do
        record <- evalEither . recordOf =<< forAll genRequests
        Lock.parse (Lock.write record) === Right record

    it "does not depend on the order of the captures" $ hedgehog $ do
        requests <- forAll genRequests
        shuffled <- forAll . Gen.shuffle $ NonEmpty.toList requests
        fmap recordOf (NonEmpty.nonEmpty shuffled) === Just (recordOf requests)

    it "does not move when only texts of ours change" $ hedgehog $ do
        requests <- forAll genRequests
        text <-
            forAll (Gen.element ["# New\nprose", "Today's date is 2026-12-28.", "```"])
        let edited = fmap (fmap (map (reworded text))) <$> requests
        cover 40 "changed" (edited /= requests)
        recordOf edited === recordOf requests

    it "keeps each shape and tool once, under the first name that has it" $ do
        let request about = said [client about] `with` [tool "Read" "Reads."]
            result =
                recordOf
                    ( ("role/c", request "Hi.")
                        :| [("role/b", request "Hi."), ("lead/plain", request "Lead.")]
                    )
        fmap (.contexts) result
            `shouldBe` Right
                ( Map.fromList
                    [ (name "lead/plain", [Key "lead/plain", Key "lead/plain tool Read"])
                    , (name "role/b", [Key "role/b", Key "lead/plain tool Read"])
                    , (name "role/c", [Key "role/b", Key "lead/plain tool Read"])
                    ]
                )
        fmap (Map.keys . (.texts)) result
            `shouldBe` Right (map Key ["lead/plain", "lead/plain tool Read", "role/b"])
        fmap (.flavors) result
            `shouldBe` Right
                ( Map.singleton
                    (Flavor "claude")
                    Lock.Provides
                        { contexts = Set.fromList (map name ["lead/plain", "role/b", "role/c"])
                        , everyAgent = Set.empty
                        , files = Set.empty
                        }
                )

    it "keeps a tool apart for each text it has" $
        fmap
            (Map.keys . (.texts))
            ( recordOf
                ( ("role/a", said [] `with` [tool "Read" "Reads."])
                    :| [("role/b", said [] `with` [tool "Read" "Reads more."])]
                )
            )
            `shouldBe` Right (map Key ["role/a", "role/a tool Read", "role/b tool Read"])

    it "names each row after its block and heading" $
        rowNames
            ( Request
                { texts =
                    [ ("system", [client "Hi.\n# Tone\nBe kind."])
                    , ("user message", [client "Go."])
                    ]
                , tools = [tool "Bash" "Runs.\n# Git\nAsk."]
                }
            )
            `shouldBe` Right
                [ "system: (start)"
                , "system: Tone"
                , "user message: (start)"
                , "tool description: (start)"
                , "tool description: Git"
                , "tool schema: (start)"
                ]

    for_
        [
            ( "one more text of ours in a run"
            , [ours "a", client "\n\n", ours "b"]
            , [ours "a"]
            )
        ,
            ( "one more kernel line in a run"
            , [sent Kernel "a", client "\n", sent Kernel "b"]
            , [sent Kernel "a"]
            )
        ,
            ( "the date"
            , [client "Today's date is 2026-12-28."]
            , [client "Today's date is 2027-03-01."]
            )
        ]
        $ \(what, one, other) ->
            it ("does not move for " <> what) $
                ofOne (said one) `shouldBe` ofOne (said other)

    for_
        [
            ( "a word in a tool's description"
            , said [] `with` [tool "Read" "Reads."]
            , said [] `with` [tool "Read" "Reads more."]
            )
        ,
            ( "a word in a tool's schema"
            , said [] `with` [(tool "Read" "Reads.") {schema = [client "{}"]}]
            , said [] `with` [tool "Read" "Reads."]
            )
        ,
            ( "two tools in another order"
            , said [] `with` [tool "Read" "", tool "Bash" ""]
            , said [] `with` [tool "Bash" "", tool "Read" ""]
            )
        ,
            ( "a message of another role"
            , Request {texts = [("user message", [ours "a"])], tools = []}
            , Request {texts = [("system message", [ours "a"])], tools = []}
            )
        ]
        $ \(what, one, other) ->
            it ("moves for " <> what) $ ofOne one `shouldNotBe` ofOne other

    for_
        [ ("a word of the client", [client "Hi.", ours "a"], [client "Ho.", ours "a"])
        ,
            ( "words between two texts of ours"
            , [ours "a", client "\nand\n", ours "b"]
            , [ours "a"]
            )
        , ("a brief where our text was", [sent Brief "a"], [ours "a"])
        , ("a brief after our text", [ours "a", client "\n", sent Brief "b"], [ours "a"])
        , ("our text gone", [client "Hi. "], [client "Hi. ", ours "a"])
        ]
        $ \(what, one, other) ->
            it ("moves for " <> what) $
                ofOne (said one) `shouldNotBe` ofOne (said other)

    it "masks the year in a tool's description" $
        let search year =
                said [] `with` [tool "websearch" ("The current year is " <> year <> yearEnd)]
            yearEnd =
                ". Use this year when searching for recent information or current events."
            record year =
                build
                    ((Flavor "oc", name "role/a", clean Client.OpenCode (search year)) :| [])
         in record "2026" `shouldBe` record "2027"

    for_
        [
            ( "captures of two flavors"
            , build
                ( (Flavor "claude", name "role/a", clean Client.ClaudeCode (said []))
                    :| [(Flavor "oc", name "role/a", clean Client.OpenCode (said []))]
                )
            , TwoFlavors (Flavor "claude") (Flavor "oc")
            )
        ,
            ( "two captures of one name"
            , recordOf (("role/a", said []) :| [("role/a", said [client "Hi."])])
            , NameTwice (name "role/a")
            )
        ,
            ( "a tool sent twice"
            , ofOne (said [] `with` [tool "Read" "Reads.", tool "Read" "Reads more."])
            , NotALock (Lock.KeyTwice (name "role/a") (Key "role/a tool Read"))
            )
        ]
        $ \(what, result, why) ->
            it ("refuses " <> what) $ result `shouldBe` Left why
  where
    ofOne request = recordOf (("role/a", request) :| [])
    rowNames = fmap (foldMap (map nameOf) . (.texts)) . ofOne
    nameOf Row {section = SectionName section} = section
    reworded text part = case part.owner of
        Ours _ -> Part part.owner text
        SentBy _ -> part
        Client -> part

recordOf :: NonEmpty (Text, Request [Part]) -> Either Refusal Lock
recordOf = build . fmap ofClaude
  where
    ofClaude (who, request) =
        (Flavor "claude", name who, clean Client.ClaudeCode request)

-- | A few names, some with an equal request.
genRequests :: Gen (NonEmpty (Text, Request [Part]))
genRequests = do
    names <- Gen.subsequence ["lead/plain", "role/b", "skill/c"]
    shared <- genRequest
    others <-
        traverse (\who -> (who,) <$> Gen.choice [pure shared, genRequest]) names
    pure (("role/a", shared) :| others)

-- | One system text of these parts, and no tool.
said :: [Part] -> Request [Part]
said parts = Request {texts = [("system", parts)], tools = []}

with :: Request block -> [ToolBlocks block] -> Request block
with request tools = Request {texts = request.texts, tools}

tool :: Text -> Text -> ToolBlocks [Part]
tool who about =
    ToolBlocks
        { name = Client.ToolName who
        , description = [client about]
        , schema = [client "{\"a\":1}"]
        }

client, ours :: Text -> Part
client = Part Client
ours = Part (Ours (Key "a.md"))

sent :: Sender -> Text -> Part
sent = Part . SentBy
