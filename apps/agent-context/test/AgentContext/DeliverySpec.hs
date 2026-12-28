module AgentContext.DeliverySpec (spec) where

import AgentContext.Canonical (canonical, sourceDir)
import AgentContext.Client (Client (..), DescriptionRefusal (..))
import AgentContext.Delivery hiding (Owner (Client))
import AgentContext.Delivery qualified as Delivery (Owner (..))
import AgentContext.Lock (Flavor (..), Key (..))
import AgentContext.Manifest hiding (Refusal (..), held, parse, refusalText)
import AgentContext.Testlib (config, dirAt, name, skill)
import Data.Aeson (Value (..), encode, object, toJSON, (.=))
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Data.Text.Lazy.Encoding (decodeUtf8)
import Hedgehog (Gen, annotateShow, assert, cover, evalEither, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "split" $ do
        for_ ["claude", "oc"] $ \flavor ->
            it ("loses no byte of a request to " <> Text.unpack flavor) $ hedgehog $ do
                system <- forAll genBlocks
                messages <- forAll genBlocks
                schema <- forAll genSchema
                let tools = [Tool "Runs" schema]
                    capture = (request flavor "role/r" system) {messages, tools}
                    dir = if flavor == "oc" then dirAt config else sourceDir
                result <- evalEither (split manifest capture)
                annotateShow result
                cover 20 "holds a text of ours" $
                    any (any ((/= Delivery.Client) . (.owner))) result.blocks
                map (foldMap (.text)) result.blocks
                    === map (canonical dir Nothing) (system <> messages <> ["Runs", json schema])

        it "finds a foreign and a doubled text at any place, whatever is around it" $
            hedgehog $ do
                (text, problem) <-
                    forAll . Gen.element $
                        [("# Other\no", ForeignText other), ("# Role\nr", ArrivedTimes 2 1 role)]
                before <- forAll clientText
                after <- forAll clientText
                let block = before <> text <> after
                    whole = request "claude" "role/r" held
                capture <-
                    forAll . Gen.element $
                        [ whole {system = held <> [block]}
                        , whole {messages = [block]}
                        , whole {tools = [Tool block (object [])]}
                        , whole {tools = [Tool "Runs" (object ["a" .= [block]])]}
                        ]
                problems <- evalEither (problemsOf capture)
                annotateShow problems
                assert (problem `elem` problems)

        it "gives each part its owner, in order" $
            blocksOf
                ( request
                    "claude"
                    "role/r"
                    ["Hi\n# Role\nr\n\n# Agent\na\nstate: go", "- r: Does r"]
                )
                    { messages = ["do it"]
                    , sent = [Sent Kernel "state: go", Sent Brief "do it"]
                    }
                `shouldBe` Right
                    [
                        [ Part Delivery.Client "Hi\n"
                        , Part (Ours (Key "role.md")) "# Role\nr"
                        , Part Delivery.Client "\n\n"
                        , Part (Ours (Key "agent.md")) "# Agent\na"
                        , Part Delivery.Client "\n"
                        , Part (SentBy Kernel) "state: go"
                        ]
                    , [Part (Ours (Key "roles.nix")) "- r: Does r"]
                    , [Part (SentBy Brief) "do it"]
                    ]

        it "reads a tool's description, and its schema with sorted keys and no spaces" $
            blocksOf
                (request "claude" "role/r" [])
                    { tools = [Tool "Runs" (object ["b" .= True, "a" .= [1 :: Int, 2]])]
                    }
                `shouldBe` Right
                    [ [Part Delivery.Client "Runs"]
                    , [Part Delivery.Client "{\"a\":[1,2],\"b\":true}"]
                    ]

        it "gives a text in a schema its owner, as the schema spells it" $
            blocksOf
                (request "claude" "role/r" [])
                    { tools = [Tool "Runs" (object ["a" .= ("\"Hi\"\n# Role\nr" :: Text)])]
                    }
                `shouldBe` Right
                    [ [Part Delivery.Client "Runs"]
                    ,
                        [ Part Delivery.Client "{\"a\":\"\\\"Hi\\\"\\n"
                        , Part (Ours (Key "role.md")) "# Role\\nr"
                        , Part Delivery.Client "\"}"
                        ]
                    ]

        for_
            [ ("passes each text once", held, [])
            , ("finds a lost text", ["# Agent\na"], [Lost role])
            , ("finds a doubled text", held <> ["# Role\nr"], [ArrivedTimes 2 1 role])
            ,
                ( "finds a text the name does not hold"
                , held <> ["# Other\no"]
                , [ForeignText other]
                )
            ,
                ( "finds one line of such a text"
                , held <> ["see\n# Other"]
                , [ForeignLines other "# Other" 0]
                )
            ,
                ( "finds a one-line text behind words of the client"
                , held <> ["hook context: Does s now"]
                , [ForeignText (Entry (Key "roles.nix") "s")]
                )
            , ("finds half a held text again", held <> ["r"], [ForeignLines role "r" 0])
            , ("leaves a line with no letter or digit", held <> ["---"], [])
            , ("passes a description once", held <> ["- r: Does r"], [])
            ,
                ( "finds a role's description twice"
                , held <> ["- r: Does r\n- r: Does r"]
                , [ArrivedTimes 2 1 (Entry (Key "roles.nix") "r")]
                )
            ,
                ( "finds a skill's description twice"
                , held <> ["- qa: Runs QA", "- qa: Runs QA"]
                , [ArrivedTimes 2 1 (DescriptionIn (Key "qa/SKILL.md"))]
                )
            ,
                ( "finds a table's text outside its list"
                , held <> ["Does r"]
                , [ForeignText (Entry (Key "roles.nix") "r")]
                )
            ]
            $ \(what, blocks, expected) ->
                it what $
                    problemsOf (request "claude" "role/r" blocks) `shouldBe` Right expected

        it "finds one line of a foreign text in a schema" $
            problemsOf
                (request "claude" "role/r" held)
                    { tools = [Tool "Runs" (object ["a" .= ("see\n# Other" :: Text)])]
                    }
                `shouldBe` Right [ForeignLines other "# Other" 0]

        it "takes a text that holds another first" $
            problemsOf
                (request "claude" "lead/plain" ["# Agent\na", "# Lead\nl\n# Agent\na"])
                `shouldBe` Right []

        it "wants each entry of a table the name holds" $
            problemsOf (request "claude" "lead/r" (held <> ["Does r", "Does s", "Does s"]))
                `shouldBe` Right [ArrivedTimes 2 1 (Entry (Key "roles.nix") "s")]

        for_ ["claude", "oc"] $ \flavor ->
            it ("finds a sent text lost, and one twice, on " <> Text.unpack flavor) $
                problemsOf
                    (request flavor "role/r" (held <> ["go go"]))
                        { sent = [Sent Kernel "state: x", Sent Brief "go"]
                        }
                    `shouldBe` Right
                        [Lost (SentText Kernel "state: x"), ArrivedTimes 2 1 (SentText Brief "go")]

        for_
            [ ("passes a text sent twice that arrives twice", ["go", "go"], [])
            ,
                ( "finds a text sent twice that arrives once"
                , ["go"]
                , [ArrivedTimes 1 2 (SentText Brief "go")]
                )
            ,
                ( "finds a text sent twice that arrives three times"
                , ["go", "go", "go"]
                , [ArrivedTimes 3 2 (SentText Brief "go")]
                )
            ]
            $ \(what, messages, expected) ->
                it what $
                    problemsOf
                        (request "claude" "role/r" held)
                            { messages
                            , sent = [Sent Brief "go", Sent Brief "go"]
                            }
                        `shouldBe` Right expected

        it "counts a brief apart from the longer sent line that holds it" $
            problemsOf
                (request "claude" "role/r" held)
                    { messages = ["CAPTURE-BRIEF-r", "ARGUMENTS: CAPTURE-BRIEF-r"]
                    , sent =
                        [ Sent Brief "CAPTURE-BRIEF-r"
                        , Sent Brief "ARGUMENTS: CAPTURE-BRIEF-r"
                        ]
                    }
                `shouldBe` Right []

        it "gives an altered text one problem, its shared lines too" $
            problemsOf (request "claude" "role/r" (held <> ["# Lead\nx\nl\n# Agent"]))
                `shouldBe` Right [ForeignLines (Whole (Key "lead.md")) "# Lead" 2]

        for_
            [("its brief", "Test `the app` in "), ("no brief", "Test `` in ")]
            $ \(what, start) ->
                it ("knows a skill filled with its dir and " <> what) $
                    let dir = "/h/.claude/skills/qa"
                     in problemsOf
                            ( request
                                "claude"
                                "skill/qa"
                                [ "# Agent\na"
                                , "# Lead\nl\n# Agent\na"
                                , "Base directory for this skill: /h/.claude/skills/other\n"
                                , "Base directory for this skill: " <> dir <> "\n\n" <> start <> dir <> "/x\n"
                                , "ask: the app"
                                ]
                            )
                                { sent = [Sent Brief "the app"]
                                }
                            `shouldBe` Right []

        it "knows a skill in OpenCode's config dir" $
            problemsOf
                (request "oc" "skill/qa" ["Test `$ARGUMENTS` in " <> config <> "/skills/qa/x"])
                `shouldBe` Right []

        for_
            [ ("a flavor", request "gone" "role/r" held, NoSuchFlavor (Flavor "gone"))
            , ("a name", request "claude" "role/gone" held, NoSuchName (name "role/gone"))
            , ("a held text", request "claude" "role/lost" held, NoText (Key "gone.md"))
            ]
            $ \(what, capture, why) ->
                it ("refuses " <> what <> " the manifest lacks") $
                    problemsOf capture `shouldBe` Left why

        for_
            [ ("a lead", "oc", "lead/plain")
            , ("a role as root, in a mode of no lead", "oc", "lead/r")
            ]
            $ \(what, flavor, who) ->
                it ("refuses " <> what <> ", that the flavor does not install") $
                    problemsOf (request flavor who [])
                        `shouldBe` Left (NotInstalled (Flavor flavor) (name who))

        it "refuses a skill whose description it cannot read" $
            let quoted = Map.insert (Key "qa/SKILL.md") (skillText "'Runs QA'") manifest.texts
             in fmap
                    (.problems)
                    (split manifest {texts = quoted} (request "claude" "role/r" held))
                    `shouldBe` Left (BadDescription (Key "qa/SKILL.md") NotOnePlainLine)

    describe "parse" $ do
        it "reads a capture" $
            parse
                "{\"flavor\": \"claude\", \"name\": \"role/r\", \"system\": [\"a\"],\
                \ \"messages\": [{\"role\": \"user\", \"text\": \"b\"}],\
                \ \"tools\": [{\"name\": \"t\", \"description\": \"c\", \"schema\": {}}],\
                \ \"sent\": [{\"owner\": \"kernel\", \"text\": \"d\"}]}"
                `shouldBe` Right
                    (request "claude" "role/r" ["a"])
                        { messages = ["b"]
                        , tools = [Tool "c" (object [])]
                        , sent = [Sent Kernel "d"]
                        }

        it "refuses a sent text of no known owner" $
            parse
                "{\"flavor\": \"claude\", \"name\": \"role/r\", \"system\": [],\
                \ \"messages\": [], \"tools\": [], \"sent\": [{\"owner\": \"me\", \"text\": \"d\"}]}"
                `shouldSatisfy` isLeft
  where
    blocksOf = fmap (.blocks) . split manifest
    problemsOf = fmap (.problems) . split manifest
    role = Whole (Key "role.md")
    other = Whole (Key "other.md")

-- | What @role/r@ holds.
held :: [Text]
held = ["# Agent\na", "# Role\nr\n"]

request :: Text -> Text -> [Text] -> Capture
request flavor who system =
    Capture
        { flavor = Flavor flavor
        , name = name who
        , system
        , messages = []
        , tools = []
        , sent = []
        }

-- | Blocks of whole texts, bits of them and what an install rewrites.
genBlocks :: Gen [Text]
genBlocks = Gen.list (Range.linear 0 4) genBlock

genBlock :: Gen Text
genBlock = Text.concat <$> Gen.list (Range.linear 0 6) piece
  where
    piece =
        Gen.choice
            [ Gen.element (["# Lead\nl\n# Agent\na", "- r: Does r", "- qa: Runs QA"] <> held)
            , Gen.element ["\n", " ", "# ", "a", "r", "- ", "~/.claude/x", config <> "/x"]
            , clientText
            ]

clientText :: Gen Text
clientText = Gen.text (Range.linear 0 5) Gen.unicode

-- | Any JSON, with blocks as its strings and its keys.
genSchema :: Gen Value
genSchema =
    Gen.recursive
        Gen.choice
        [String <$> genBlock, toJSON <$> Gen.int (Range.linear 0 9), pure Null]
        [ toJSON <$> Gen.list (Range.linear 0 3) genSchema
        , toJSON <$> Gen.map (Range.linear 0 3) ((,) <$> genBlock <*> genSchema)
        ]

json :: Value -> Text
json = Lazy.toStrict . decodeUtf8 . encode

manifest :: Manifest Text
manifest =
    Manifest
        { texts =
            Map.fromList
                [ (Key "agent.md", SourceText (Markdown Nothing) "# Agent\na\n")
                , (Key "lead.md", SourceText (Markdown Nothing) "# Lead\nl\n# Agent\na\n")
                , (Key "other.md", SourceText (Markdown Nothing) "# Other\no\n")
                , (Key "role.md", SourceText (Markdown Nothing) "# Role\nr\n")
                ,
                    ( Key "roles.nix"
                    , SourceText Table "{\"r\": \"Does r\", \"s\": \"Does s\"}"
                    )
                , (Key "qa/SKILL.md", skillText "Runs QA")
                ]
        , contexts =
            Map.fromList
                [ (name "role/r", [Key "agent.md", Key "role.md"])
                , (name "role/lost", [Key "gone.md"])
                , (name "lead/r", [Key "roles.nix"])
                , (name "lead/plain", [Key "agent.md", Key "lead.md"])
                , (name "skill/qa", [Key "qa/SKILL.md"])
                ]
        , installed =
            Map.fromList
                [
                    ( Flavor "claude"
                    , install sourceDir ClaudeCode ["lead/plain", "role/r", "role/lost", "skill/qa"]
                    )
                , (Flavor "oc", install (dirAt config) OpenCode ["role/r", "skill/qa"])
                ]
        }
  where
    install dir client names =
        Install {configDir = dir, everyAgent = [], client, files = map installed names}
    installed who =
        Installed {path = Text.unpack who, holds = InContext (name who), file = ""}

skillText :: Text -> SourceText Text
skillText about =
    SourceText (SkillFile (skill "qa")) $
        "---\nname: qa\ndescription: "
            <> about
            <> "\n---\n\nTest `$ARGUMENTS` in ${CLAUDE_SKILL_DIR}/x\n"
