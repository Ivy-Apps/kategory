module Processes.Relay.Logic.CarriedSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Relay.Data.Derived.Environment (
    Name,
    RawEnvironment,
    knownName,
    nameBytes,
 )
import Processes.Relay.Logic.Carried (Carried (..), carried, forAgent)
import Processes.Relay.Logic.Inside (placeOf)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "what the old agent's environment sends on" $ do
        it "passes an unnamed UTF-8 variable unchanged" . hedgehog $ do
            others <- forAll genEnvironment
            name <- forAll genUnnamed
            value <- forAll genValue

            let sent =
                    carried
                        sessionNames
                        (Map.toList (Map.insert (nameBytes name) (encodeUtf8 value) others))

            Map.lookup name sent.kept === Just value

        it "gives twice what it gives once" . hedgehog $ do
            environment <- forAll (Map.toList <$> genEnvironment)

            let once = carried sessionNames environment

            carried sessionNames (raw once.kept) === once {leftOut = []}

        it "keeps what picks a model provider and what guards the user" $
            unchanged
                [ "ANTHROPIC_VERTEX_PROJECT_ID"
                , "AWS_PROFILE"
                , "CLAUDE_CODE_CLIENT_CERT"
                , "CLAUDE_CODE_SKIP_BEDROCK_AUTH"
                , "CLAUDE_CODE_SUBPROCESS_ENV_SCRUB"
                , "CLAUDE_CODE_USE_BEDROCK"
                , "CLAUDE_CODE_USE_FOUNDRY"
                , "CLAUDE_CODE_USE_VERTEX"
                ]

        it "keeps the user's names that look like a terminal's" $
            unchanged
                [ "HERDR_CONFIG_PATH"
                , "HERDR_SESSION"
                , "TERMINFO_DIRS"
                , "TMUX_TMPDIR"
                , "ZELLIJ_CONFIG_DIR"
                ]

        it "drops the backend's names and the old terminal's" $
            carried sessionNames (map (,"old") (sessionBytes <> tabBytes <> terminalBytes))
                `shouldBe` Carried {kept = Map.empty, leftOut = []}

        it "drops each temp folder of nix develop" $
            carried mempty (map (,"/tmp/nix-shell.5IY8Zu") tempBytes)
                `shouldBe` Carried {kept = Map.empty, leftOut = []}

        it "drops a temp folder below that of nix-shell" $
            carried mempty (map (,"/run/user/1000/nix-shell-4711-0/deep") tempBytes)
                `shouldBe` Carried {kept = Map.empty, leftOut = []}

        it "keeps a temp folder of the user's own" $
            sentFrom [("TMPDIR", "/tmp/my-nix-shell")]
                `shouldBe` [("TMPDIR", "/tmp/my-nix-shell")]

        it "keeps a nix-shell path that is no temp folder's" $
            sentFrom [("PROJECT", "/src/nix-shell-tools")]
                `shouldBe` [("PROJECT", "/src/nix-shell-tools")]

        it "leaves out what is not UTF-8, and names it on one line" $
            carried mempty [("ODD", "\xff"), ("B\xff\n", "x"), ("GOOD", "\xc3\xa9")]
                `shouldBe` Carried
                    { kept = Map.singleton (knownName "GOOD") "\233"
                    , leftOut = ["\"ODD\"", "\"B\xfffd\\n\""]
                    }

        it "does not report a dropped name for its value" $
            (carried sessionNames [("CLAUDE_PID", "\xff")]).leftOut `shouldBe` []

    describe "what the tab gives its agent" $ do
        it "never holds what the desktop app's server has of another tab" $
            relayed
                (Map.fromList (map (,"server's") ["HC_RUNTIME", "HC_SOCKET", "OSC7577_TOKEN"]))
                []
                `shouldBe` ownTab

        it "names the new tab to the relay, relay after relay" $
            for_ [minBound ..] $ \app -> do
                let first = relayed mempty (map (,"of the first tab") tabBytes)
                    second = relayed mempty first
                    place = placeOf app ownTab

                (placeOf app first, placeOf app second) `shouldBe` (place, place)
                place `shouldSatisfy` isJust

        it "is the names sent and HERDR's own for the tab" $
            forAgent
                (Set.singleton (knownName "EDITOR"))
                (("EDITOR", "vi") : ("ANTHROPIC_API_KEY", "unset since") : ("PWD", "/") : ownTab)
                `shouldBe` (("EDITOR", "vi") : ownTab)

        it "is no more and no less, whatever the server has, relay after relay"
            . hedgehog
            $ do
                server <- forAll genEnvironment
                old <- forAll (Map.toList <$> genEnvironment)

                let expected = Map.toList (Map.fromList (sentFrom old <> ownTab))

                cover 20 "the server has a name the old agent had not" $
                    not (Map.keysSet server `Set.isSubsetOf` Set.fromList (map fst old))
                relayed server old === expected
                relayed server expected === expected

-- | The next agent's environment: a tab's is its server's, under HERDR's own, under what was sent.
relayed :: Map ByteString ByteString -> RawEnvironment -> RawEnvironment
relayed server old = forAgent (Map.keysSet sent) (Map.toList inTab)
  where
    inTab = Map.unions [Map.fromList (raw sent), Map.fromList ownTab, server]
    sent = (carried sessionNames old).kept

unchanged :: [ByteString] -> IO ()
unchanged names = sentFrom environment `shouldBe` environment
  where
    environment = map (,"mine") names

sentFrom :: RawEnvironment -> RawEnvironment
sentFrom environment = raw (carried sessionNames environment).kept

raw :: Map Name Text -> RawEnvironment
raw kept = [(nameBytes name, encodeUtf8 value) | (name, value) <- Map.toList kept]

ownTab :: RawEnvironment
ownTab = map (,"of the new tab") tabBytes

-- | Some of what a backend may name.
sessionNames :: Set Name
sessionNames =
    Set.fromList
        (map knownName ["CLAUDE_CODE_SESSION_ID", "CLAUDE_PID", "STATE_SESSION"])

sessionBytes, tabBytes, terminalBytes, tempBytes :: [ByteString]
sessionBytes = map nameBytes (Set.toList sessionNames)
tabBytes =
    Char8.words
        "COLORTERM HC_SCOPE HC_SESSION HC_TERMINAL_ID HC_TERMINAL_SOCKET \
        \HERDR_BIN_PATH HERDR_ENV HERDR_PANE_ID HERDR_SOCKET_PATH HERDR_TAB_ID \
        \HERDR_WORKSPACE_ID TERM TERM_PROGRAM TERM_PROGRAM_VERSION"
terminalBytes =
    Char8.words
        "COLUMNS HC_RUNTIME HC_SOCKET HERDR_AGENT ITERM_SESSION_ID KITTY_WINDOW_ID LC_TERMINAL LC_TERMINAL_VERSION \
        \LINES OLDPWD OSC7577_TOKEN PWD SHLVL STY TMUX TMUX_PANE WEZTERM_PANE WT_SESSION ZELLIJ \
        \ZELLIJ_PANE_ID ZELLIJ_SESSION_NAME _"
tempBytes = Char8.words "NIX_BUILD_TOP TEMP TEMPDIR TMP TMPDIR"

-- | Names to drop, names to keep, and any bytes, each with a value of any kind.
genEnvironment :: Gen (Map ByteString ByteString)
genEnvironment = Gen.map (Range.linear 0 12) ((,) <$> name <*> value)
  where
    name =
        Gen.choice
            [ Gen.element (sessionBytes <> tabBytes <> terminalBytes <> tempBytes)
            , nameBytes <$> genUnnamed
            , Gen.bytes (Range.linear 0 6)
            ]
    value =
        Gen.choice
            [ encodeUtf8 <$> genValue
            , Gen.element ["/tmp/nix-shell.a1B2c3", "/tmp/nix-shell-7-0"]
            , Gen.bytes (Range.linear 0 8)
            ]

-- | A name on no list, some close to one that is.
genUnnamed :: Gen Name
genUnnamed =
    knownName
        <$> Gen.choice
            [ ("X" <>)
                <$> Gen.text (Range.linear 0 8) (Gen.filter (`notElem` ['=', '\0']) Gen.unicode)
            , Gen.element
                ["TERMINFO_DIRS", "HERDR_SESSION", "TMUX_TMPDIR", "PATH", "CLAUDE_PID_"]
            ]

genValue :: Gen Text
genValue = Text.filter (/= '\0') <$> Gen.text (Range.linear 0 20) Gen.unicode
