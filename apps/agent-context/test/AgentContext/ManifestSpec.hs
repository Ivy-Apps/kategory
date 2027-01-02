module AgentContext.ManifestSpec (spec) where

import AgentContext.Canonical (StorePath (..))
import AgentContext.Lock hiding (Refusal, parse)
import AgentContext.LockGen (provides)
import AgentContext.Manifest
import AgentContext.Section (SectionName (..))
import AgentContext.Testlib (config, name, replaced, role, skill)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "parse" $ do
        for_
            [ ("kind", "\"table\"", "\"picture\"")
            , ("client", "\"client\": \"claude\"", "\"client\": \"gone\"")
            , ("config dir", "\"~/.claude\"", "\"claude\"")
            , ("name", "\"skill/qa\": [", "\"tool/qa\": [")
            ]
            $ \(what, from, to) ->
                it ("refuses a " <> what <> " it does not know") $
                    parsed (replaced from to manifestJson) `shouldSatisfy` notAManifest

        for_
            [
                ( "an installed file of both a context and a text"
                , "\"claude/role.md\": {"
                , "\"claude/role.md\": {\"text\": \"role.md\", "
                )
            , ("a skill's file in no folder", "\"skills/qa/SKILL.md\"", "\"SKILL.md\"")
            ]
            $ \(what, from, to) ->
                it ("refuses " <> what) $
                    parsed (replaced from to manifestJson) `shouldSatisfy` notAManifest

        for_
            [
                ( "a context of a text that is not there"
                , "\"lead/plain\": [\"agent.md\""
                , "\"lead/plain\": [\"gone.md\""
                , LockRefused (KeyWithoutText (name "lead/plain") (Key "gone.md"))
                )
            ,
                ( "a context that lists a text twice"
                , "\"role/r\": ["
                , "\"role/r\": [\"role.md\", "
                , LockRefused (KeyTwice (name "role/r") (Key "role.md"))
                )
            ,
                ( "a role run as root with no context of its own"
                , "\"lead/headless/r\""
                , "\"lead/headless/gone\""
                , RootWithoutRole Headless (role "gone")
                )
            ,
                ( "a skill that holds another's file"
                , "\"skill/qa\""
                , "\"skill/t\""
                , HoldsOtherSkill (skill "t") (Key "skills/qa/SKILL.md")
                )
            ,
                ( "a file of a text that is not there"
                , "\"claude/qa/ref.md\": {\"text\": \"skills/qa/ref.md\"}"
                , "\"claude/qa/ref.md\": {\"text\": \"gone.md\"}"
                , LockRefused (FlavorKeyWithoutText (Flavor "claude") (Key "gone.md"))
                )
            ,
                ( "a text for every agent that no file installs"
                , "{\"text\": \"glossary.nix\"}"
                , "{\"text\": \"agent.md\"}"
                , EveryAgentNotInstalled (Flavor "oc") (Key "glossary.nix")
                )
            ,
                ( "a skill in a flavor with no lead"
                , "\"claude/lead.md\": {\"context\": \"lead/plain\"}"
                , "\"claude/lead.md\": {\"context\": \"role/r\"}"
                , SkillNeedsOneLead (Flavor "claude") (skill "qa")
                )
            ]
            $ \(what, from, to, why) ->
                it ("refuses " <> what) $
                    parsed (replaced from to manifestJson) `shouldBe` Left why

    describe "build" $ do
        for_
            [ ("passes a skill in parts, and the texts of every agent in its file", id, [])
            ,
                ( "finds a cut part"
                , Map.insert "s/references/FULL-02.md" ""
                , ["s/references/FULL-01.md", "s/references/FULL-02.md"]
                )
            ,
                ( "finds a lead without them"
                , Map.insert "lead.md" "---\n---\n\n# Lead\n"
                , ["lead.md"]
                )
            ]
            $ \(what, change, wrong) ->
                it (what <> ", on Antigravity") $
                    fmap (\(_, found) -> [path | NotItsTexts _ path _ <- found]) (inParts change)
                        `shouldBe` Right wrong

        it "finds nothing wrong with what each client installs" $
            findings files `shouldBe` Right []

        for_
            [ ("a lost text", "oc/role.md", "# Agent\na\n\n", "")
            , ("a text of nobody", "oc/role.md", "# Role\n", "stray\n\n# Role\n")
            , ("texts run together", "claude/role.md", "a\n\n# Role", "a\n# Role")
            ,
                ( "a lost preloaded skill"
                , "oc/role.md"
                , "\n\n# QA\nrun " <> config <> "/skills/qa/run.sh"
                , ""
                )
            ,
                ( "a preloaded skill of a client that sends it"
                , "claude/role.md"
                , "r\n"
                , "r\n\n# QA\nrun ${CLAUDE_SKILL_DIR}/run.sh\n"
                )
            , ("a changed description", "claude/qa/SKILL.md", "Runs QA", "Runs")
            , ("a changed reference", "oc/skills/qa/ref.md", "see", "look")
            ]
            $ \(what, path, from, to) ->
                it ("finds " <> what) $
                    fmap (map fileOf) (findings (Map.adjust (replaced from to) path files))
                        `shouldBe` Right [Just path]

        for_
            [ ("passes a role's skills in their order", ["qa", "log"], [])
            , ("finds a lost skill", ["qa"], [notItsSkills])
            , ("finds an extra skill", ["qa", "log", "tour"], [notItsSkills])
            , ("finds reordered skills", ["log", "qa"], [notItsSkills])
            ]
            $ \(what, listed, found) ->
                it (what <> " in a role's frontmatter on Claude Code") $ do
                    let json =
                            replaced
                                "\"role.md\", \"skills/qa/SKILL.md\"]"
                                "\"role.md\", \"skills/qa/SKILL.md\", \"skills/log/SKILL.md\"]"
                                . replaced
                                    "\"texts\": {"
                                    "\"texts\": {\"skills/log/SKILL.md\": {\"file\": \"qa.md\", \"kind\": \"skill\"},"
                                $ manifestJson
                        items = foldMap (\id' -> "  - " <> id' <> "\n") listed
                        contents =
                            Map.adjust (replaced "  - qa\n" items) "claude/role.md"
                                . Map.adjust
                                    (<> "\n# QA\nrun " <> config <> "/skills/log/run.sh\n")
                                    "oc/role.md"
                                $ files

                    snd <$> builtFrom json contents Map.empty
                        `shouldBe` Right found

        it "takes a lead's texts in their order only" $ hedgehog $ do
            let ours = ["# Agent\na", "# Lead\nl"]
            order <- forAll (Gen.shuffle ours)
            cover 20 "in order" (order == ours)
            cover 20 "swapped" (order /= ours)
            findings (Map.insert "claude/lead.md" (Text.intercalate "\n\n" order) files)
                === Right
                    [ NotItsTexts (Flavor "claude") "claude/lead.md" (InContext (Lead Plain))
                    | order /= ours
                    ]

        it "gives a table a row per entry, by name" $
            fmap (map (\row -> (row.section, row.bytes)))
                . Map.lookup (Key "steps.nix")
                . (.texts)
                . fst
                <$> built files Map.empty
                `shouldBe` Right (Just [(SectionName "a.lead", 2), (SectionName "b.task", 3)])

        it "refuses a table that is not flat" $
            findings (Map.insert "steps.json" "{\"a\": {}}" files)
                `shouldSatisfy` \case
                    Left (NotATable (Key "steps.nix") _) -> True
                    _ -> False

        it "gives the same lock when only the hash of a store path differs" $ do
            let lockWith path =
                    fst <$> built (Map.union (naming path) files) Map.empty
                naming path =
                    Map.fromList
                        [ ("glossary.md", "Read " <> path <> ".\n")
                        , ("steps.json", "{\"a\": \"read " <> path <> ".\"}")
                        ]

            ((==) <$> lockWith secrets <*> lockWith rebuilt) `shouldBe` Right True

        for_
            [ ("passes a skill's file of two texts", (<> "\n# Agent\na\n"), [])
            ,
                ( "finds such a file that lost its SKILL.md"
                , const "# Agent\na\n"
                , [Just "claude/qa/SKILL.md"]
                )
            ]
            $ \(what, onClaude, expected) ->
                it what $ do
                    let json =
                            replaced
                                "\"skill/qa\": [\"skills/qa/SKILL.md\"]"
                                "\"skill/qa\": [\"skills/qa/SKILL.md\", \"agent.md\"]"
                                manifestJson
                        contents =
                            Map.adjust onClaude "claude/qa/SKILL.md"
                                . Map.adjust (<> "\n# Agent\na\n") "oc/skills/qa/SKILL.md"
                                $ files

                    fmap (map fileOf . snd) (builtFrom json contents Map.empty)
                        `shouldBe` Right expected

        it "lists a flavor's names, what all its agents get and its text files" $
            Map.lookup (Flavor "oc") . (.flavors) . fst
                <$> built files Map.empty
                `shouldBe` Right
                    ( Just $
                        provides
                            ["lead/headless", "role/r", "skill/qa"]
                            ["glossary.nix"]
                            ["glossary.nix", "skills/qa/ref.md"]
                    )

        it "gives another lock when one flavor of two stops installing a text" $ do
            let refOnClaude =
                    ",\n    \"claude/qa/ref.md\": {\"text\": \"skills/qa/ref.md\"}"
                lockFrom json = fst <$> builtFrom json files Map.empty

            ( (/=)
                    <$> lockFrom manifestJson
                    <*> lockFrom (replaced refOnClaude "" manifestJson)
                )
                `shouldBe` Right True

    describe "a store path a text names" $ do
        let naming = Map.insert "steps.json" ("{\"a\": \"read " <> secrets <> ".\"}") files
            withContent content =
                snd <$> built naming (Map.singleton (StorePath secrets) content)
            place = InSource (Key "steps.nix")
            ref = ("ref.md", "see ${CLAUDE_SKILL_DIR}/x\n")
            picture = ("x.png", "\x89PNG")

        it "is asked for, with the text that names it" $
            storePathsNamed . fmap (contentOf naming)
                <$> parsed manifestJson
                `shouldBe` Right (Map.singleton (StorePath secrets) place)

        it "passes with the bytes of a text of any name" $
            withContent (Right (File "see ${CLAUDE_SKILL_DIR}/x\n")) `shouldBe` Right []

        it "is found when its bytes are none of the texts" $
            withContent (Right (File "other\n"))
                `shouldBe` Right [NoSuchText (StorePath secrets) place]

        for_
            [ ("passes as a folder of a text and a picture", [ref, picture], [])
            ,
                ( "is found by the file when a folder's other text is none of them"
                , [ref, ("new.md", "other\n")]
                , ["/new.md"]
                )
            , ("is found as a folder with no text", [picture], [""])
            ]
            $ \(what, inFolder, found) ->
                it what $
                    withContent (Right (Folder (Map.fromList inFolder)))
                        `shouldBe` Right
                            [NoSuchText (StorePath (secrets <> file)) place | file <- found]

        it "is found when it cannot be read" $
            withContent (Left "gone")
                `shouldBe` Right [Unreadable (StorePath secrets) place "gone"]

        it "is found when only an installed file names it" $ do
            let reading path = "see " <> path <> "\n"
                contents =
                    Map.insert "claude/qa/ref.md" (reading rebuilt)
                        . Map.insert "oc/skills/qa/ref.md" (reading secrets)
                        . Map.insert "ref.md" (reading secrets)
                        $ files

            fmap
                snd
                (built contents (Map.singleton (StorePath rebuilt) (Right (File "other\n"))))
                `shouldBe` Right
                    [ NoSuchText
                        (StorePath rebuilt)
                        (InInstalled (Flavor "claude") "claude/qa/ref.md")
                    ]

    describe "held"
        $ for_
            [ ("claude", "role/r", ["agent.md", "role.md", "skills/qa/SKILL.md"])
            , ("claude", "skill/qa", ["agent.md", "lead.md", "skills/qa/SKILL.md"])
            , ("oc", "skill/qa", ["glossary.nix", "lead.md", "skills/qa/SKILL.md"])
            , ("oc", "lead/headless", ["glossary.nix", "lead.md"])
            ,
                ( "oc"
                , "lead/headless/r"
                , ["glossary.nix", "agent.md", "role.md", "skills/qa/SKILL.md", "lead.md"]
                )
            ]
        $ \(flavor, who, keys) ->
            it ("gives " <> Text.unpack who <> " its texts in " <> Text.unpack flavor) $
                (heldBy flavor who <$> parsed manifestJson)
                    `shouldBe` Right (Just (map Key keys))
  where
    notItsSkills =
        NotItsSkills
            (Flavor "claude")
            "claude/role.md"
            (role "r")
            [skill "qa", skill "log"]
    heldBy flavor who manifest = do
        install <- Map.lookup (Flavor flavor) manifest.installed
        held manifest.contexts install (name who)
    notAManifest = \case
        Left (NotAManifest _) -> True
        _ -> False
    fileOf = \case
        NotItsTexts _ path _ -> Just path
        NotItsSkills _ path _ _ -> Just path
        NoSuchText _ _ -> Nothing
        Unreadable {} -> Nothing

findings :: Map FilePath Text -> Either Refusal [Finding]
findings contents = snd <$> built contents Map.empty

built ::
    Map FilePath Text ->
    Map StorePath (Either Text Stored) ->
    Either Refusal (Lock, [Finding])
built = builtFrom manifestJson

builtFrom ::
    Text ->
    Map FilePath Text ->
    Map StorePath (Either Text Stored) ->
    Either Refusal (Lock, [Finding])
builtFrom json contents stores = do
    manifest <- fmap (contentOf contents) <$> parsed json
    build manifest (Map.intersectionWith (,) (storePathsNamed manifest) stores)

parsed :: Text -> Either Refusal (Manifest FilePath)
parsed = parse . encodeUtf8

contentOf :: Map FilePath Text -> FilePath -> Text
contentOf contents path =
    fromMaybe (error ("no file " <> path)) (Map.lookup path contents)

secrets :: Text
secrets = "/nix/store/" <> Text.replicate 32 "b" <> "-secrets.md"

-- | The same file name under another hash.
rebuilt :: Text
rebuilt = "/nix/store/" <> Text.replicate 32 "c" <> "-secrets.md"

-- | Two flavors: Claude Code under the home, and OpenCode, headless, in the store.
manifestJson :: Text
manifestJson =
    Text.unlines
        [ "{\"texts\": {"
        , "  \"agent.md\": {\"file\": \"agent.md\", \"kind\": \"markdown\"},"
        , "  \"lead.md\": {\"file\": \"lead.md\", \"kind\": \"markdown\"},"
        , "  \"role.md\": {\"file\": \"role.md\", \"kind\": \"markdown\"},"
        , "  \"glossary.nix\": {\"file\": \"glossary.md\", \"kind\": \"markdown\"},"
        , "  \"steps.nix\": {\"file\": \"steps.json\", \"kind\": \"table\"},"
        , "  \"skills/qa/SKILL.md\": {\"file\": \"qa.md\", \"kind\": \"skill\"},"
        , "  \"skills/qa/ref.md\": {\"file\": \"ref.md\", \"kind\": \"markdown\"}"
        , "}, \"contexts\": {"
        , "  \"lead/plain\": [\"agent.md\", \"lead.md\"],"
        , "  \"lead/headless\": [\"lead.md\"],"
        , "  \"lead/headless/r\": [\"lead.md\"],"
        , "  \"role/r\": [\"agent.md\", \"role.md\", \"skills/qa/SKILL.md\"],"
        , "  \"skill/qa\": [\"skills/qa/SKILL.md\"]"
        , "}, \"installed\": {"
        , "  \"claude\": {\"configDir\": \"~/.claude\", \"everyAgent\": [], \"client\": \"claude\", \"files\": {"
        , "    \"claude/lead.md\": {\"context\": \"lead/plain\"},"
        , "    \"claude/role.md\": {\"context\": \"role/r\"},"
        , "    \"claude/qa/SKILL.md\": {\"context\": \"skill/qa\"},"
        , "    \"claude/qa/ref.md\": {\"text\": \"skills/qa/ref.md\"}}},"
        , "  \"oc\": {\"configDir\": \""
            <> config
            <> "\", \"everyAgent\": [\"glossary.nix\"], \"client\": \"opencode\", \"files\": {"
        , "    \"oc/glossary.md\": {\"text\": \"glossary.nix\"},"
        , "    \"oc/lead.md\": {\"context\": \"lead/headless\"},"
        , "    \"oc/role.md\": {\"context\": \"role/r\"},"
        , "    \"oc/skills/qa/SKILL.md\": {\"context\": \"skill/qa\"},"
        , "    \"oc/skills/qa/ref.md\": {\"text\": \"skills/qa/ref.md\"}}}"
        , "}}"
        ]

files :: Map FilePath Text
files =
    Map.fromList
        [ ("agent.md", "# Agent\na\n")
        , ("lead.md", "# Lead\nl\n")
        , ("role.md", "# Role\nread ~/.claude/x\nr\n")
        , ("glossary.md", "Bash is bash.\n")
        , ("steps.json", "{\"b.task\": \"two\", \"a.lead\": \"go\"}")
        , ("qa.md", skillIn "${CLAUDE_SKILL_DIR}")
        , ("ref.md", "see ${CLAUDE_SKILL_DIR}/x\n")
        , ("claude/lead.md", "# Agent\na\n\n# Lead\nl\n")
        ,
            ( "claude/role.md"
            , "---\nname: r\nskills:\n  - qa\n---\n\n# Agent\na\n\n# Role\nread ~/.claude/x\nr\n"
            )
        , ("claude/qa/SKILL.md", skillIn "${CLAUDE_SKILL_DIR}")
        , ("claude/qa/ref.md", "see ${CLAUDE_SKILL_DIR}/x\n")
        , ("oc/glossary.md", "Bash is bash.\n")
        , ("oc/lead.md", "# Lead\nl\n")
        ,
            ( "oc/role.md"
            , "---\nmode: all\n---\n# Agent\na\n\n# Role\nread "
                <> config
                <> "/x\nr\n\n# QA\nrun "
                <> config
                <> "/skills/qa/run.sh\n"
            )
        , ("oc/skills/qa/SKILL.md", skillIn (config <> "/skills/qa"))
        , ("oc/skills/qa/ref.md", "see " <> config <> "/skills/qa/x\n")
        ]
  where
    -- A skill's file, with its dir as it is spelled there.
    skillIn dir =
        "---\nname: qa\ndescription: Runs QA\n---\n\n# QA\nrun " <> dir <> "/run.sh\n"

-- | What is found in an Antigravity flavor with a skill in two parts.
inParts ::
    (Map FilePath Text -> Map FilePath Text) -> Either Refusal (Lock, [Finding])
inParts change = do
    paths <-
        parse
            "{\"texts\": {\"all.md\": {\"kind\": \"markdown\", \"file\": \"all\"},\
            \ \"lead\": {\"kind\": \"markdown\", \"file\": \"lead\"},\
            \ \"s/SKILL.md\": {\"kind\": \"skill\", \"file\": \"skill\"}},\
            \ \"contexts\": {\"lead/plain\": [\"lead\"], \"skill/s\": [\"s/SKILL.md\"]},\
            \ \"installed\": {\"agy\": {\"configDir\": \"/kit\", \"everyAgent\": [\"all.md\"],\
            \ \"client\": \"antigravity\", \"files\": {\"lead.md\": {\"context\": \"lead/plain\"},\
            \ \"s/references/FULL-01.md\": {\"context\": \"skill/s\"},\
            \ \"s/references/FULL-02.md\": {\"context\": \"skill/s\"}}}}}"
    build ((contents Map.!) <$> paths) mempty
  where
    contents =
        change . Map.fromList $
            [ ("all", "All\n")
            , ("lead", "# Lead\n")
            , ("skill", "---\nname: s\n---\n\nOne\nTwo\n")
            , ("lead.md", "---\n---\n\nAll\n\n# Lead\n")
            , ("s/references/FULL-01.md", "\nOne\n")
            , ("s/references/FULL-02.md", "Two\n")
            ]
