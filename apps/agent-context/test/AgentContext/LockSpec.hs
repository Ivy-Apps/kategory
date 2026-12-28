module AgentContext.LockSpec (spec) where

import AgentContext.Lock
import AgentContext.LockGen (genLock, lockOf, provides)
import AgentContext.Testlib (name, replaced)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Hedgehog (cover, forAll, (===))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "write" $ do
        it "reads back as the same lock" $ hedgehog $ do
            lock <- forAll genLock
            cover
                20
                "has a flavor with a name"
                (any (not . null . (.contexts)) lock.flavors)
            parse (write lock) === Right lock

        it "gives each row, key and name a line, keys sorted" $
            write sample `shouldBe` encodeUtf8 sampleFile

        it "changes one line for one changed word" $ do
            let before = lockOf [("a.md", "# A\nx\n# B\ny\n")] [] []
                after = lockOf [("a.md", "# A\nword\n# B\ny\n")] [] []

            linesApart (write before) (write after) `shouldBe` 1

    describe "parse" $ do
        for_
            [ ("a doubled key", "\"b.md\": []", "\"b.md\": [],\n    \"b.md\": []")
            , ("another spacing", "\"Coding style\", ", "\"Coding style\",")
            , ("an escape the program does not write", "Coding", "\\u0043oding")
            , ("a key it does not know", "{\n  \"con", "{\n  \"a\": 1,\n  \"con")
            , ("text after the lock", "}\n}\n", "}\n}\n\n")
            ]
            $ \(what, from, to) ->
                it ("refuses " <> what) $
                    parseWith from to `shouldBe` Left NotAsWritten

        it "refuses a name of no known kind" $
            parseWith "role/skeptic" "team/skeptic" `shouldSatisfy` notALock

        it "refuses a file with conflict markers" $
            parse ("<<<<<<< HEAD\n" <> encodeUtf8 sampleFile) `shouldSatisfy` notALock

        it "refuses a context key with no text" $
            parseWith "\"b.md\": []" "\"c.md\": []"
                `shouldBe` Left (KeyWithoutText (name "role/skeptic") (Key "b.md"))

        it "refuses a context that lists a text twice" $
            parseWith "\"b.md\",\n      \"a.md\"" "\"b.md\",\n      \"b.md\""
                `shouldBe` Left (KeyTwice (name "role/skeptic") (Key "b.md"))

        it "refuses a flavor name with no context" $
            parseWith "\"lead/plain\",\n" "\"lead/x\",\n"
                `shouldBe` Left (NameWithoutContext (Flavor "opencode") (name "lead/x"))

        for_ [("for every agent", "everyAgent", "b.md"), ("in a file", "files", "a.md")] $
            \(what, field, key) ->
                it ("refuses a flavor's text " <> what <> " that is not there") $ do
                    let listing = (("\"" <> field <> "\": [\n        \"") <>)

                    parseWith (listing key) (listing "c.md")
                        `shouldBe` Left (FlavorKeyWithoutText (Flavor "opencode") (Key "c.md"))

    describe "parseName" $
        it "refuses what is no name, or could be two" $
            map
                parseName
                ["lead", "role/", "skill/", "role/a/b", "role/plain", "lead/headless/plain"]
                `shouldBe` replicate 6 Nothing
  where
    parseWith from to = parse (encodeUtf8 (replaced from to sampleFile))
    notALock = \case
        Left (NotALock _) -> True
        _ -> False

sample :: Lock
sample =
    lockOf
        [("b.md", ""), ("a.md", "## Coding style\n\233\n\n# C\n")]
        [("role/skeptic", ["b.md", "a.md"]), ("lead/plain", [])]
        [ ("opencode", provides ["role/skeptic", "lead/plain"] ["b.md"] ["b.md", "a.md"])
        ]

sampleFile :: Text
sampleFile =
    Text.unlines
        [ "{"
        , "  \"contexts\": {"
        , "    \"lead/plain\": [],"
        , "    \"role/skeptic\": ["
        , "      \"b.md\","
        , "      \"a.md\""
        , "    ]"
        , "  },"
        , "  \"flavors\": {"
        , "    \"opencode\": {"
        , "      \"contexts\": ["
        , "        \"lead/plain\","
        , "        \"role/skeptic\""
        , "      ],"
        , "      \"everyAgent\": ["
        , "        \"b.md\""
        , "      ],"
        , "      \"files\": ["
        , "        \"a.md\","
        , "        \"b.md\""
        , "      ]"
        , "    }"
        , "  },"
        , "  \"texts\": {"
        , "    \"a.md\": ["
        , "      [\"Coding style\", 20, \"879f43c99dc9\"],"
        , "      [\"C\", 4, \"555fc820ecdc\"]"
        , "    ],"
        , "    \"b.md\": []"
        , "  }"
        , "}"
        ]

linesApart :: ByteString -> ByteString -> Int
linesApart a b =
    length . filter id $ zipWith (/=) (Char8.lines a) (Char8.lines b)
