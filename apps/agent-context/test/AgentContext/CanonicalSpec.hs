module AgentContext.CanonicalSpec (spec) where

import AgentContext.Canonical
import Data.Foldable (for_)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "configDir" $
        it "refuses what is no folder to install in" $
            for_ ["", "~/", "/", "~/.claude/", "/etc/", "etc", "~/.claude/x"] $
                \path -> configDir path `shouldSatisfy` isNothing

    for_ installs $ \install ->
        describe ("canonical of a text installed in " <> show install.dir) $
            it "equals canonical of its source" $
                hedgehog $ do
                    source <- forAll (genText sourcePieces)
                    let installed = relocate install source
                    cover 20 "is rewritten" (installed /= source)
                    canonical install.dir (Just "a") installed
                        === canonical sourceDir (Just "a") source

    for_ (sourceDir : map (.dir) installs) $ \dir ->
        describe ("canonical for " <> show dir) $ do
            it "twice equals once" $ hedgehog $ do
                text <- forAll (genText anyPieces)
                skill <- forAll (Gen.element [Nothing, Just "a"])
                let once = canonical dir skill text
                cover 20 "changes the text" (once /= text)
                canonical dir skill once === once

            it "leaves no hash that storePaths finds" $ hedgehog $ do
                text <- forAll (genText anyPieces)
                cover 20 "names a store path" $
                    not (null (storePaths sourceDir text))
                storePaths sourceDir (canonical dir (Just "a") text) === []

    describe "canonical" $ do
        it "masks a store path's hash and keeps its name" $
            canonical sourceDir Nothing ("see " <> store <> "tests.md.")
                `shouldBe` "see /nix/store/<hash>-tests.md."

        it "leaves a store path without a hash alone" $
            canonical sourceDir Nothing noHash `shouldBe` noHash

        it "keeps the skill dir variable where no skill is named" $
            canonical sourceDir Nothing "${CLAUDE_SKILL_DIR}/x"
                `shouldBe` "${CLAUDE_SKILL_DIR}/x"

        it "leaves another folder of the home directory alone" $
            canonical sourceDir Nothing "~/.claude-other/x"
                `shouldBe` "~/.claude-other/x"

    describe "storePaths" $ do
        it "finds each path in prose, without the sentence's marks" $
            storePaths
                sourceDir
                ("Read `" <> store <> "a.md`, " <> store <> "b/c.md. Or " <> store <> "d?")
                `shouldBe` map (StorePath . (store <>)) ["a.md", "b/c.md", "d"]

        it "leaves out the config dir, not a path that starts like it" $
            storePaths
                (dirAt (store <> "config"))
                (Text.unwords (map (store <>) ["config", "config/a.md", "config-b"]))
                `shouldBe` [StorePath (store <> "config-b")]

        it "finds none without a hash" $
            storePaths sourceDir noHash `shouldBe` []

-- | A place to install in, and what stands there for each source spelling.
data Install = Install
    { dir :: ConfigDir
    , tilde :: Text
    , home :: Text
    , python :: Text
    , skillDir :: Text
    }

{- | A small model of the installs: the two @relocate.sh@ under @backends/@,
written by hand from their @sed@ lines. A rewrite added there needs its line
here. The scripts have their own tests, in the @relocate.bats@ beside each.
-}
relocate :: Install -> Text -> Text
relocate install =
    Text.replace "${CLAUDE_SKILL_DIR}" install.skillDir
        . Text.replace "Path.home() / \".claude\"" install.python
        . Text.replace "$HOME/.claude/" install.home
        . Text.replace "~/.claude/" install.tilde

-- | In another folder of the home directory, and in the store.
installs :: [Install]
installs =
    [ Install
        { dir = dirAt "~/.claude-kategory"
        , tilde = "~/.claude-kategory/"
        , home = "$HOME/.claude-kategory/"
        , python = "Path.home() / \".claude-kategory\""
        , skillDir = "${CLAUDE_SKILL_DIR}"
        }
    , Install
        { dir = dirAt (store <> "opencode")
        , tilde = store <> "opencode/"
        , home = store <> "opencode/"
        , python = "Path(\"" <> store <> "opencode\")"
        , skillDir = store <> "opencode/skills/a"
        }
    ]

-- | Loud on a dir 'configDir' refuses: no example may vanish with it.
dirAt :: Text -> ConfigDir
dirAt path = fromMaybe (error ("no config dir: " <> show path)) (configDir path)

genText :: [Text] -> Gen Text
genText = fmap Text.concat . Gen.list (Range.linear 0 12) . Gen.element

-- | What our texts hold. None names an installed config dir.
sourcePieces :: [Text]
sourcePieces =
    [ "~/.claude/"
    , "$HOME/.claude/"
    , "Path.home() / \".claude\""
    , "${CLAUDE_SKILL_DIR}"
    , store
    , "/nix/store/"
    , "skills/a/x.md"
    , "\n"
    , " \233 "
    ]

-- | Every spelling, whole and in halves that can join into a new one.
anyPieces :: [Text]
anyPieces =
    sourcePieces
        <> foldMap (\i -> [i.tilde, i.home, i.python, i.skillDir]) installs
        <> ["~", "$HOME", "/", ".claude", "-kategory", "Path(\"", "\")"]
        <> ["<hash>", hash, hash <> "-", "-", store <> hash <> "-"]

-- | No hash holds an @e@, and none is shorter than 32 characters.
noHash :: Text
noHash =
    Text.unwords
        [ "/nix/store/"
        , "/nix/store/abc-x.md"
        , "/nix/store/" <> Text.replicate 32 "e" <> "-x.md"
        ]

store :: Text
store = "/nix/store/" <> hash <> "-"

hash :: Text
hash = "0123456789abcdfghijklmnpqrsvwxyz"
