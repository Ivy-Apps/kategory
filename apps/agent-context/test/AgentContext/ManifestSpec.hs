module AgentContext.ManifestSpec (spec) where

import AgentContext.Canonical (StorePath (..))
import AgentContext.Lock hiding (Refusal, parse)
import AgentContext.LockGen (name)
import AgentContext.Manifest
import AgentContext.Section (SectionName (..))
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "parse"
        $ for_
            [ ("kind", "\"table\"", "\"picture\"")
            , ("way to preload", "\"message\"", "\"mail\"")
            , ("config dir", "\"~/.claude\"", "\"claude\"")
            , ("name", "\"skill/qa\": [", "\"tool/qa\": [")
            ]
        $ \(what, from, to) ->
            it ("refuses a " <> what <> " it does not know") $
                parse (encodeUtf8 (replaced from to manifestJson))
                    `shouldSatisfy` notAManifest

    describe "build" $ do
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

        it "refuses a file of a text that is not there" $
            ( parse
                ( encodeUtf8
                    ( replaced
                        "{\"text\": \"skills/qa/ref.md\"}"
                        "{\"text\": \"gone.md\"}"
                        manifestJson
                    )
                )
                >>= \manifest -> build (contentOf files <$> manifest) Map.empty
            )
                `shouldBe` Left (HoldsNoText (Flavor "claude") "claude/qa/ref.md")

        it "lists a flavor's names and what all its agents get" $
            Map.lookup (Flavor "oc") . (.flavors) . fst
                <$> built files Map.empty
                `shouldBe` Right
                    ( Just . Set.fromList $
                        EveryAgent (Key "glossary.nix")
                            : map (Reads . name) ["lead/headless", "role/r", "skill/qa"]
                    )

    describe "a store path a text names" $ do
        let naming = Map.insert "steps.json" ("{\"a\": \"read " <> secrets <> ".\"}") files
            withContent content =
                snd <$> built naming (Map.singleton (StorePath secrets) content)
            place = InSource (Key "steps.nix")

        it "is asked for, with the text that names it" $
            storePathsNamed . fmap (contentOf naming)
                <$> parse (encodeUtf8 manifestJson)
                `shouldBe` Right (Map.singleton (StorePath secrets) place)

        it "passes with the bytes of a text of any name" $
            withContent (Right "see ${CLAUDE_SKILL_DIR}/x\n") `shouldBe` Right []

        it "is found when its bytes are none of the texts" $
            withContent (Right "other\n")
                `shouldBe` Right [NoSuchText (StorePath secrets) place]

        it "is found when it cannot be read" $
            withContent (Left "gone")
                `shouldBe` Right [Unreadable (StorePath secrets) place "gone"]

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
                ( parse (encodeUtf8 manifestJson)
                    >>= \manifest ->
                        pure $
                            Map.lookup (Flavor flavor) manifest.installed
                                >>= \install -> held manifest.contexts install (name who)
                )
                    `shouldBe` Right (Just (map Key keys))
  where
    notAManifest = \case
        Left (NotAManifest _) -> True
        _ -> False
    fileOf = \case
        NotItsTexts _ path _ -> Just path
        NoSuchText _ _ -> Nothing
        Unreadable {} -> Nothing

findings :: Map FilePath Text -> Either Refusal [Finding]
findings contents = snd <$> built contents Map.empty

built ::
    Map FilePath Text ->
    Map StorePath (Either Text ByteString) ->
    Either Refusal (Lock, [Finding])
built contents stores = do
    manifest <- fmap (contentOf contents) <$> parse (encodeUtf8 manifestJson)
    build manifest (Map.intersectionWith (,) (storePathsNamed manifest) stores)

contentOf :: Map FilePath Text -> FilePath -> Text
contentOf contents path =
    fromMaybe (error ("no file " <> path)) (Map.lookup path contents)

config, secrets :: Text
config = "/nix/store/" <> Text.replicate 32 "a" <> "-config"
secrets = "/nix/store/" <> Text.replicate 32 "b" <> "-secrets.md"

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
        , "  \"claude\": {\"configDir\": \"~/.claude\", \"everyAgent\": [], \"preloads\": \"message\", \"files\": {"
        , "    \"claude/lead.md\": {\"context\": \"lead/plain\"},"
        , "    \"claude/role.md\": {\"context\": \"role/r\"},"
        , "    \"claude/qa/SKILL.md\": {\"context\": \"skill/qa\"},"
        , "    \"claude/qa/ref.md\": {\"text\": \"skills/qa/ref.md\"}}},"
        , "  \"oc\": {\"configDir\": \""
            <> config
            <> "\", \"everyAgent\": [\"glossary.nix\"], \"preloads\": \"file\", \"files\": {"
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
        ,
            ( "qa.md"
            , "---\nname: qa\ndescription: Runs QA\n---\n\n# QA\nrun ${CLAUDE_SKILL_DIR}/run.sh\n"
            )
        , ("ref.md", "see ${CLAUDE_SKILL_DIR}/x\n")
        , ("claude/lead.md", "# Agent\na\n\n# Lead\nl\n")
        ,
            ( "claude/role.md"
            , "---\nname: r\n---\n\n# Agent\na\n\n# Role\nread ~/.claude/x\nr\n"
            )
        ,
            ( "claude/qa/SKILL.md"
            , "---\nname: qa\ndescription: Runs QA\n---\n\n# QA\nrun ${CLAUDE_SKILL_DIR}/run.sh\n"
            )
        , ("claude/qa/ref.md", "see ${CLAUDE_SKILL_DIR}/x\n")
        , ("oc/lead.md", "# Lead\nl\n")
        ,
            ( "oc/role.md"
            , "---\nmode: all\n---\n# Agent\na\n\n# Role\nread "
                <> config
                <> "/x\nr\n\n# QA\nrun "
                <> config
                <> "/skills/qa/run.sh\n"
            )
        ,
            ( "oc/skills/qa/SKILL.md"
            , "---\nname: qa\ndescription: Runs QA\n---\n\n# QA\nrun "
                <> config
                <> "/skills/qa/run.sh\n"
            )
        , ("oc/skills/qa/ref.md", "see " <> config <> "/skills/qa/x\n")
        ]

-- | With each match of a part swapped, which must be there.
replaced :: Text -> Text -> Text -> Text
replaced from to text
    | from `Text.isInfixOf` text = Text.replace from to text
    | otherwise = error ("not in the text: " <> show from)
