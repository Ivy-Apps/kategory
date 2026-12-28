module AgentContext.ClientSpec (spec) where

import AgentContext.Canonical (canonical, sourceDir)
import AgentContext.Client
import AgentContext.Testlib qualified as Testlib
import Data.Foldable (for_, toList)
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "expand" $ do
        it "fills a skill on Claude Code, with no arguments or a brief" $
            toList
                (expand ClaudeCode called (skill "In ${CLAUDE_SKILL_DIR}: `$ARGUMENTS`."))
                `shouldBe` ["In /home/a/skills/x: ``.", "In /home/a/skills/x: `go`."]

        it "gives one form of a skill that takes no arguments" $
            toList (expand ClaudeCode called (skill "Body.")) `shouldBe` ["Body."]

        it "keeps the skill dir variable when the request names no dir" $
            toList
                (expand ClaudeCode (SkillFile Nothing []) (skill "${CLAUDE_SKILL_DIR}/a"))
                `shouldBe` ["${CLAUDE_SKILL_DIR}/a"]

        it "leaves a brief as it is" $
            toList
                ( expand
                    ClaudeCode
                    (SkillFile (Just "/d") ["${CLAUDE_SKILL_DIR}"])
                    (skill "a $ARGUMENTS")
                )
                `shouldBe` ["a", "a ${CLAUDE_SKILL_DIR}"]

        it "leaves $0 and $1, which Claude Code fills by accident" $
            toList (expand ClaudeCode called (skill "{s=$0} $1")) `shouldBe` ["{s=$0} $1"]

        it "fills nothing in a skill on OpenCode" $
            toList (expand OpenCode called (skill variables)) `shouldBe` [variables]

        for_ clients $ \client -> do
            it ("fills nothing in another text on " <> show client) $
                toList (expand client OtherText ("\n" <> variables <> "\n"))
                    `shouldBe` [variables]

            it ("gives trimmed forms with no repeats on " <> show client) $
                hedgehog $ do
                    let piece = Gen.element [" ", "\n", "a", "$ARGUMENTS", "${CLAUDE_SKILL_DIR}"]
                        text = Text.concat <$> Gen.list (Range.linear 0 8) piece
                    source <- forAll text
                    briefs <- forAll (Gen.list (Range.linear 0 3) text)
                    let forms = toList (expand client (SkillFile (Just "/d") briefs) source)
                    cover 20 "has blank edges" (Text.strip source /= source)
                    forms === nub (map Text.strip forms)

    describe "listing" $ do
        for_ clients $ \client ->
            it ("gives a role's description as it is on " <> show client) $
                listing
                    client
                    (ListedRole (Testlib.role "qa") (map ToolName ["Read", "Bash"]))
                    "a <b> & c"
                    `shouldBe` case client of
                        ClaudeCode -> "- qa: a <b> & c (Tools: Read, Bash)"
                        OpenCode -> "- qa: a <b> & c"

        it "escapes a skill's angle brackets, and no more, on Claude Code" $
            listing ClaudeCode (ListedSkill (Testlib.skill "x")) "D <b> & \"q\" > x"
                `shouldBe` "- x: D &lt;b&gt; & \"q\" &gt; x"

        it "tags a skill's description on OpenCode" $
            listing OpenCode (ListedSkill (Testlib.skill "x")) "Idea > Plan"
                `shouldBe` "<description>Idea > Plan</description>"

    describe "description" $ do
        it "reads one plain line" $
            description (described ["description: Plans - \"a\" > b, c#d.", "license: MIT"])
                `shouldBe` Right "Plans - \"a\" > b, c#d."

        for_
            [ ["description: \"quoted\""]
            , ["description: 'quoted'"]
            , ["description: >-", "  folded"]
            , ["description: |", "  kept"]
            , ["description: goes", "  on"]
            , ["description: goes", "", "  on"]
            , ["description:", "  below"]
            , ["description:"]
            , ["description: a: b"]
            , ["description: a # comment"]
            , ["description: a", "description: b"]
            ]
            $ \front ->
                it ("refuses " <> show front) $
                    description (described front) `shouldBe` Left NotOnePlainLine

        it "finds none outside the frontmatter" $
            for_ [skill "description: a", "description: a", "---\ndescription: a\n"] $
                \text -> description text `shouldBe` Left NoDescription

    describe "isManualOnly"
        $ for_
            [ (described ["disable-model-invocation: true"], True)
            , (described ["disable-model-invocation: false"], False)
            , (described [], False)
            , (skill "disable-model-invocation: true", False)
            ]
        $ \(text, expected) ->
            it ("is " <> show expected <> " for " <> show text) $
                isManualOnly text `shouldBe` expected

    describe "grantedTools" $ do
        it "reads the tools of a Claude Code role, in order" $ hedgehog $ do
            tools <-
                forAll . Gen.list (Range.linear 1 5) $ Gen.element ["Read", "Bash", "mcp__a__b"]
            grantedTools ClaudeCode (described ["tools: " <> Text.intercalate ", " tools])
                === Just (map ToolName tools)

        it "reads what an OpenCode role is not denied, and write with edit" $
            grantedTools
                OpenCode
                ( described
                    [ "permission: {\"*\":\"deny\",\"edit\":\"allow\",\"external_directory\":{\"/a\":\"allow\"},\
                      \\"glob\":\"deny\",\"read\":{\"*\":\"allow\",\"*.env\":\"ask\"},\"shell\":\"ask\"}"
                    ]
                )
                `shouldBe` Just (map ToolName ["edit", "write", "read", "shell"])

        for_
            [ (ClaudeCode, [])
            , (ClaudeCode, ["tools:", "  - Read"])
            , (ClaudeCode, ["tools: Read", "tools: Bash"])
            , (OpenCode, [])
            , (OpenCode, ["permission: allow"])
            , (OpenCode, ["permission:", "  read: allow"])
            ]
            $ \(client, front) ->
                it ("reads none on " <> show client <> " from " <> show front) $
                    grantedTools client (described front) `shouldBe` Nothing

    describe "preloadsExactly" $ do
        it "takes the same skills in the same order only" $ hedgehog $ do
            let skills = Gen.list (Range.linear 0 2) (Gen.element ["a", "b"])
            wanted <- forAll skills
            listed <- forAll skills
            cover 10 "the same" (wanted == listed)
            cover 20 "others" (wanted /= listed)
            let front = ["skills:" | listed /= []] <> map ("  - " <>) listed
            preloadsExactly
                (map Testlib.skill wanted)
                (described (front <> ["model: opus"]))
                === (wanted == listed)

        for_
            [ (["a"], ["skills: [a]"])
            , (["a"], ["skills:", "  - \"a\""])
            , (["a"], ["skills:", "  - a", "skills:", "  - b"])
            , (["a"], ["skills:", "  - a", "# more", "  - b"])
            , (["a"], ["skills:", "  - a", "", "- b"])
            , ([], ["skills:"])
            , ([], ["skills : [a]"])
            , ([], ["\"skills\":", "  - a"])
            ]
            $ \(wanted, front) ->
                it ("refuses " <> show front <> " for " <> show wanted) $
                    preloadsExactly (map Testlib.skill wanted) (described front)
                        `shouldBe` False

        it "reads no list outside the frontmatter" $
            preloadsExactly [] (skill "skills:\n  - a") `shouldBe` True

    describe "clientMasks" $ do
        for_ varying $ \(client, line, expected) ->
            it ("masks on " <> show client <> ": " <> Text.unpack line) $ do
                clientMasks client line `shouldBe` expected
                clientMasks client (canonical sourceDir Nothing line) `shouldBe` expected

        for_ fixed $ \(client, line) ->
            it ("leaves on " <> show client <> ": " <> Text.unpack line) $
                clientMasks client line `shouldBe` line

        for_ clients $ \client ->
            it ("masks line by line, and twice equals once, on " <> show client) $
                hedgehog $ do
                    let known = [line | (_, line, _) <- varying] <> map snd fixed
                    lines' <- forAll (Gen.list (Range.linear 0 8) (Gen.element ("" : known)))
                    let text = Text.intercalate "\n" lines'
                        once = clientMasks client text
                    cover 20 "changes the text" (once /= text)
                    once === Text.intercalate "\n" (map (clientMasks client) lines')
                    clientMasks client once === once

clients :: [Client]
clients = [minBound .. maxBound]

called :: Source
called = SkillFile {dir = Just "/home/a/skills/x", briefs = ["go"]}

variables :: Text
variables = "$ARGUMENTS ${CLAUDE_SKILL_DIR} $0"

skill :: Text -> Text
skill body = "---\nname: x\n---\n\n" <> body <> "\n"

described :: [Text] -> Text
described front = Text.unlines (["---", "name: x"] <> front <> ["---", "Body."])

-- | Lines of captured requests, each with its masked form.
varying :: [(Client, Text, Text)]
varying =
    [
        ( ClaudeCode
        , "x-anthropic-billing-header: cc_version=2.1.357.569; cc_entrypoint=sdk-cli;"
        , "x-anthropic-billing-header: cc_version=2.1.357.<build>; cc_entrypoint=sdk-cli;"
        )
    ,
        ( ClaudeCode
        , "x-anthropic-billing-header: cc_version=2.1.357.da8; cc_entrypoint=sdk-cli; cc_is_subagent=true;"
        , "x-anthropic-billing-header: cc_version=2.1.357.<build>; cc_entrypoint=sdk-cli; cc_is_subagent=true;"
        )
    ,
        ( ClaudeCode
        , "<system-reminder id=\"bffc020df3bfd02c\">"
        , "<system-reminder id=\"<id>\">"
        )
    ,
        ( ClaudeCode
        , "</system-reminder id=\"bffc020df3bfd02c\">"
        , "</system-reminder id=\"<id>\">"
        )
    ,
        ( ClaudeCode
        , " - Primary working directory: /build/plain/project"
        , " - Primary working directory: <dir>"
        )
    , (ClaudeCode, " - OS Version: Linux 6.18.65", " - OS Version: Linux <release>")
    , (ClaudeCode, "Today's date is 2026-12-28.", "Today's date is <date>.")
    ,
        ( ClaudeCode
        , "Contents of /build/plain/home/.claude-kategory/CLAUDE.md (user's private global instructions for all projects):"
        , "Contents of <dir>/.claude-kategory/CLAUDE.md (user's private global instructions for all projects):"
        )
    ,
        ( ClaudeCode
        , "Base directory for this skill: /build/plain/home/.claude-kategory/skills/engineer"
        , "Base directory for this skill: <dir>/.claude-kategory/skills/engineer"
        )
    , (OpenCode, "Today's date: Mon Dec 28 2026", "Today's date: <date>")
    ,
        ( OpenCode
        , "  Working directory: /tmp/run/plain/project"
        , "  Working directory: <dir>"
        )
    ,
        ( OpenCode
        , "  Workspace root folder: /tmp/run/plain/project"
        , "  Workspace root folder: <dir>"
        )
    ,
        ( OpenCode
        , "Prefer /tmp/run/opencode over generic system temporary directories such as /tmp; it is pre-created and approved for external access."
        , "Prefer <tmp>/opencode over generic system temporary directories such as /tmp; it is pre-created and approved for external access."
        )
    ,
        ( OpenCode
        , "The current year is 2026. Use this year when searching for recent information or current events."
        , "The current year is <year>. Use this year when searching for recent information or current events."
        )
    ]

-- | Lines that must show a change, or are no line of the client.
fixed :: [(Client, Text)]
fixed =
    [
        ( ClaudeCode
        , "x-anthropic-billing-header: cc_version=2.1.357; cc_entrypoint=sdk-cli;"
        )
    ,
        ( ClaudeCode
        , "The exact model ID is claude-opus-5-6. Assistant knowledge cutoff is October 2026."
        )
    , (ClaudeCode, " - Platform: linux")
    ,
        ( ClaudeCode
        , "Contents of /project/CLAUDE.md (project instructions, checked into the codebase):"
        )
    , (ClaudeCode, "It prints as `2024-12-30`.")
    , (ClaudeCode, "Today's date is 2026-12-28. Use it.")
    , (ClaudeCode, "Say: Today's date is 2026-12-28.")
    , (ClaudeCode, "Today's date is unknown.")
    , (ClaudeCode, " - OS Version: Darwin 25.1.0")
    , (ClaudeCode, " - OS Version: Linux 6.18.65 on a VM")
    , (OpenCode, "Today's date: see `Mon Dec 28 2026`")
    , (OpenCode, "Prefer /tmp/run/opencode over other tools.")
    , (OpenCode, "The current year is 2026. Use it.")
    ]
