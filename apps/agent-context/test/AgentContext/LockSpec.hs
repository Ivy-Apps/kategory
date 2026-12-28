module AgentContext.LockSpec (spec) where

import AgentContext.Lock
import AgentContext.LockGen (genLock, lockOf, name)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Hedgehog (cover, forAll, (===))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "write" $ do
        it "reads back as the same lock" $ hedgehog $ do
            lock <- forAll genLock
            cover 20 "has a flavor with a name" (any (not . null) lock.flavors)
            parse (write lock) === Right lock

        it "gives each row, key and name a line, keys sorted" $
            write sample `shouldBe` sampleFile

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
                    parse (replaced from to sampleFile) `shouldBe` Left NotAsWritten

        it "refuses a name of no known kind" $
            parse (replaced "role/skeptic" "team/skeptic" sampleFile)
                `shouldSatisfy` notALock

        it "refuses a file with conflict markers" $
            parse ("<<<<<<< HEAD\n" <> sampleFile) `shouldSatisfy` notALock

        it "refuses a context key with no text" $
            parse (replaced "\"b.md\": []" "\"c.md\": []" sampleFile)
                `shouldBe` Left (KeyWithoutText (name "role/skeptic") (Key "b.md"))

        it "refuses a flavor name with no context" $
            parse
                ( replaced
                    "[\n      \"b.md\",\n      \"lead/plain\""
                    "[\n      \"b.md\",\n      \"lead/x\""
                    sampleFile
                )
                `shouldBe` Left (NameWithoutContext (Flavor "opencode") (name "lead/x"))

        it "refuses a flavor's text that is not there" $
            parse
                ( replaced
                    "[\n      \"b.md\",\n      \"lead"
                    "[\n      \"c.md\",\n      \"lead"
                    sampleFile
                )
                `shouldBe` Left (EveryAgentWithoutText (Flavor "opencode") (Key "c.md"))

    describe "parseName" $
        it "refuses what is no name, or could be two" $
            map
                parseName
                ["lead", "role/", "skill/", "role/a/b", "role/plain", "lead/headless/plain"]
                `shouldBe` replicate 6 Nothing
  where
    notALock = \case
        Left (NotALock _) -> True
        _ -> False

sample :: Lock
sample =
    lockOf
        [("b.md", ""), ("a.md", "## Coding style\n\233\n\n# C\n")]
        [("role/skeptic", ["b.md", "a.md"]), ("lead/plain", [])]
        [("opencode", ["role/skeptic", "lead/plain", "b.md"])]

sampleFile :: ByteString
sampleFile =
    Char8.unlines
        [ "{"
        , "  \"contexts\": {"
        , "    \"lead/plain\": [],"
        , "    \"role/skeptic\": ["
        , "      \"b.md\","
        , "      \"a.md\""
        , "    ]"
        , "  },"
        , "  \"flavors\": {"
        , "    \"opencode\": ["
        , "      \"b.md\","
        , "      \"lead/plain\","
        , "      \"role/skeptic\""
        , "    ]"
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

-- | With the first match of a part swapped, which must be there.
replaced :: ByteString -> ByteString -> ByteString -> ByteString
replaced from to file = case Char8.breakSubstring from file of
    (_, "") -> error ("not in the file: " <> show from)
    (before, rest) -> before <> to <> Char8.drop (Char8.length from) rest

linesApart :: ByteString -> ByteString -> Int
linesApart a b =
    length . filter id $ zipWith (/=) (Char8.lines a) (Char8.lines b)
